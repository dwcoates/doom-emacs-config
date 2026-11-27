;;; webhost.el --- the one web view that holds every workspace's page -*- lexical-binding: t; -*-

;;; Commentary:

;; ONE WEB VIEW, EVERY PAGE.  Emacs keeps exactly one WKWebView, the HOST, at
;; the webapp's host page (`?host=1', webapp/src/host/host.ts), and the host
;; holds every open workspace's page as an iframe at the workspace's own
;; origin.  The host is on screen whenever any workspace's page is, so WebKit
;; never suspends it, and an iframe of a page on screen is never suspended
;; either: every workspace page is live and current before the user switches
;; to it.  A switch only tells the host which iframe to show.  The one
;; exception is a page a reload of the host deferred: it boots when it is
;; next shown (`agent-repl--webhost-replay').
;;
;; WHY.  With a WKWebView per workspace, WebKit froze each hidden page about
;; half a second after it loaded; on the switch to it the page woke (up to
;; ~350ms) and replayed every push it had missed before it could paint, 0.7 to
;; 2.6s in all (measured 2026-10-12), and 36 web views held 36 WebKit content
;; processes and 11GB.  The host keeps one process.
;;
;; THE BUFFERS STAY WHAT THEY WERE.  Every workspace still has its own webview
;; buffer (`*agent-frontend-WS*', frontend.el), with its name, its owner stamp
;; and its place in the workspace's window layout.  It is a SLOT: it holds no
;; web view of its own, only a display of the host's one xwidget, so showing
;; any workspace's slot in a window shows the host there.  The host's own
;; buffer is hidden (its name starts with a space), belongs to no workspace,
;; and refuses to be killed by anything but this module.
;;
;; EMACS OWNS THE DESIRED STATE, THE HOST APPLIES IT.  Which pages exist (and
;; at which URL), which one is shown, and each page's input background and gate
;; slot are recorded here, and every call to the host states an end state, so
;; the whole of it is replayed whenever the host (re)loads.  A call made before
;; the host's script has started is queued ON THE PAGE and run when it starts
;; (`startHost', webapp/src/host/main.ts), so no call is lost to timing.
;;
;; EVERY CALL IS ANSWERED, AND THE ANSWER IS LOGGED.  The host has no daemon
;; connection, so its answers (and the notes it attaches to them, such as a
;; page message it could not read) are its only way into the logs.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'json)
(require 'url-parse)

(declare-function agent-repl-persistent-wifi-quiet-p "persistent-wifi" ())
(declare-function agent-repl-sidebar-view-set-quiet "sidebar-view" (quiet))
(defvar agent-repl-persistent-wifi-quiet-functions)
(declare-function agent-repl-host-report-page-unloading "host" (ws on-reported on-not-reported))
(declare-function agent-repl-page-report-restate "page-report" (ws))
(declare-function agent-repl--now-unix-ms "agent-repl-core" ())
(declare-function agent-repl-host-ref "host" (ws))
(declare-function agent-repl-link-live "daemon-link" ())
(declare-function agent-repl-link-successor "daemon-link" ())
(declare-function agent-repl-connect-connection-address "connect" (conn))
(declare-function agent-repl--frontend-make-webview-buffer "frontend" (url))
(declare-function agent-repl-dividers-fix-fringes "dividers" (buf width))
(declare-function agent-repl--frontend-webview-live-widget "frontend" (buf))
(declare-function agent-repl--frontend-webview-execute-script-value "frontend" (xw script callback))
(declare-function agent-repl--frontend-webview-navigate-widget "frontend" (xwidget uri))
(declare-function agent-repl--frontend-kill-webview "frontend" (buf))
(declare-function agent-repl-frontend-webview-url "frontend" (ws))
(declare-function agent-repl--ws-by-ref-id "workspace" (id))
(declare-function agent-repl-page-unload-wanted-p "page-unload" (ws))
(declare-function agent-repl-page-unload-note-shown "page-unload" (ws))
(declare-function agent-repl-roster-drawn-tab-order "roster" ())
(declare-function agent-repl--ws-current-name "workspace" ())
(declare-function agent-repl-sidebar-view-mark-shown "sidebar-view" (id))
(declare-function agent-repl-sidebar-view-follow-daemon "sidebar-view" (origin))
(declare-function agent-repl-sidebar-view-set-log-level "sidebar-view" (level until-ms))
(declare-function agent-repl-sidebar-view-focus-moved "sidebar-view" (cause))
(declare-function agent-repl-sidebar-view-navigate "sidebar-view" (conn))
(declare-function agent-repl-sidebar-view-kill "sidebar-view" ())
(declare-function xwidget-get "xwidget" (xwidget propname))
(declare-function xwidget-put "xwidget" (xwidget propname value))

;; The reasons a held page may carry are page-report.el's, which loads after
;; this file; they are read only when a page's reason is asked for.
(defvar agent-repl-page-report-held-reasons)

(defvar xwidget-webkit-buffer-name-format)

(defconst agent-repl-webhost-buffer-name " *agent-webview-host*"
  "The host's buffer.  The leading space hides it from buffer lists, and it
matches no workspace buffer pattern, so no panel machinery mistakes it for a
workspace's own.")

(defconst agent-repl--webhost-central
  '(:agent-repl-central "the web view host spans every workspace")
  "The log scope of a host record that names no workspace.")

;;;; ---- Desired state ---------------------------------------------------------

(defvar agent-repl-webhost-page-removed-functions nil
  "Functions called with WS each time the host drops a page it held for WS.
Every drop of a page comes through `agent-repl-webhost-remove', so a
caller that relied on the page drawing hears here that it never will.")

(defvar agent-repl--webhost-pages (make-hash-table :test #'equal)
  "Workspace id -> its held page, (:url URL :why WHY), deferred or not.
What the host should hold.  URL is where the page is held; WHY is the
reason it was loaded for \(`agent-repl-page-report-load-reasons').  A
DEFERRED page is held but was not handed to the host since its last reload:
it is handed over when it is shown (`agent-repl--webhost-replay').
THE REASON LIVES WITH THE PAGE, so no page is held without one: a
restatement reads it here
\(`agent-repl-page-report-restate'), whatever connection asks.")

(defun agent-repl--webhost-page-url (id)
  "The URL page ID is held at, or nil when no page is held for ID."
  (plist-get (gethash id agent-repl--webhost-pages) :url))

(defvar agent-repl--webhost-held-back (make-hash-table :test #'equal)
  "Workspace id -> its dir, for each page held back until the user asks.
A cold-gated workspace\='s page is not loaded when it is shown
\(`agent-repl-page-unload-note-shown'): the host draws a load button in
its place (webapp/src/host/load-button.ts), whose click reaches Emacs as
the host stream\='s `load_page_requested'.  The dir completes the
workspace ref the button\='s call names.  Holding the page drops the
entry, as does removing it.")

(defvar agent-repl--webhost-shown nil
  "The workspace id whose page the host should show, or nil.")

(defvar agent-repl--webhost-gate-docks (make-hash-table :test #'equal)
  "Workspace id -> PIXELS, the height of the slot its gate takes.
Kept while the workspace\='s page is unloaded: the host draws the gate
itself (webapp/src/host/gate.ts), and every slot is replayed to a host
that loads.")

(defvar agent-repl--webhost-daemon-origin nil
  "The daemon origin the host's own calls were last pointed at, or nil.
Nil until a handover first moves them; a host load starts on the daemon
that served it.")

(defvar agent-repl--webhost-reloaded-for-call nil
  "The host URL a reload for an unknown call last loaded, or nil.
A host loaded from that URL that still lacks a call is not stale: the
daemon serves a webapp older than this elisp, which no reload fixes.")

(defvar agent-repl--webhost-predates-reload-pending nil
  "Non-nil from a reload for an unknown call until the reloaded host loads.
Answers that arrive meanwhile come from the document being left, which was
already found stale, so they ask for nothing more.")

(defvar agent-repl--webhost-reload-started-ms nil
  "When the host reload now loading began, in epoch ms, or nil.
Set when a reload navigates the host (`agent-repl--webhost-reload-now') and
handed with every page the next replay loads, then cleared: each page
measures how long it stood blank from it (`reload_blank').  Nil for the
host's first load, which is the editor starting, not a reload.")

(defvar agent-repl--webhost-sidebar-offset 0
  "How far below the host's window top the sidebar's window content starts,
in pixels, as last measured (`agent-repl-sidebar-view-tell-offset').
Replayed to a host that loads.")

(defvar agent-repl--webhost-held-ingress (make-hash-table :test #'equal)
  "Workspace id -> the vector of its held-prompt ingress entries the page draws
while it cannot reach the daemon (`agent-repl-webhost-set-held-ingress').")

(defvar agent-repl--webhost-log-level nil
  "The log level window the host and every page record at, or nil: a cons
\(LEVEL . UNTIL-MS), LEVEL a symbol and UNTIL-MS the window's end in epoch
milliseconds.  Replayed to a host that loads before the window ends.")

(defvar agent-repl--webhost-reload-timer nil
  "The pending host reload of a rollout burst, or nil.")

(defvar agent-repl--webhost-build nil
  "The webapp build a deploy last reloaded the host onto, or nil.
Nil too after any other reload, whose build nobody named
\(`agent-repl-webhost-reload-onto').")

(defvar agent-repl--webhost-url nil
  "The URL the host was last loaded at, which names the daemon it talks to.
A handover moves the host's calls off it without a reload
\(`agent-repl-webhost-follow-daemon').")

(defvar agent-repl--webhost-killing nil
  "Non-nil only while this module itself kills the host buffer.")

;;;; ---- The host web view -----------------------------------------------------

(defvar agent-repl--webhost-buffer nil
  "The host's buffer, held by identity: the one this module created.
A buffer that merely carries the host's name is not the host.")

(defun agent-repl-webhost-buffer ()
  "Return the live host buffer, or nil."
  (and (buffer-live-p agent-repl--webhost-buffer) agent-repl--webhost-buffer))

(defun agent-repl-webhost-xwidget ()
  "Return the host's live xwidget, or nil when there is no host."
  (when-let ((buf (agent-repl-webhost-buffer)))
    (agent-repl--frontend-webview-live-widget buf)))

(defun agent-repl-webhost-origin (conn)
  "Return the host page's origin on CONN's daemon.
  http://host.localhost:<daemon port>
The host page is the webapp's own bundle, served by the daemon like a
workspace's page, at a host name of its own so its loads share no
connection budget with any workspace's page (frontend.el's page origin)."
  (let* ((address (and conn (agent-repl-connect-connection-address conn)))
         (port (and address (string-match ":\\([0-9]+\\)\\'" address)
                    (match-string 1 address))))
    (unless port
      (error "agent-repl: the web view host has no daemon address to load from (address=%S)" address))
    (format "http://host.localhost:%s" port)))

(defun agent-repl-webhost-url (conn)
  "Return the host page's URL on CONN's daemon.
  http://host.localhost:<daemon port>/?host=1"
  (concat (agent-repl-webhost-origin conn) "/?host=1"))

(defvar agent-repl--webhost-reload-generation 0
  "How many times this Emacs has reloaded the host since it created it.
THE HOST'S RELOAD GENERATION (agentrepl.v1.WebhostPage.reload_generation):
0 at the host\='s creation, raised by every load of the host after it
\=(`agent-repl--webhost-load').  The sidebar reloads with the host and loads
at the same generation.  Each document reads it off its URL
\=(`agent-repl-webhost-document-url') and states it on its page stream, so
the daemon can tell a host that has not reloaded yet from one that reloaded
and still runs another webapp.")

(defun agent-repl-webhost-document-url (url)
  "Return URL, a host or sidebar page URL, at the host\='s reload generation.
Every load of either document goes through here, so each document states
the generation it was loaded at."
  (format "%s&reload=%d" url agent-repl--webhost-reload-generation))

(defun agent-repl--webhost-load (xw)
  "Load the host XW at its URL again, one reload generation later."
  (setq agent-repl--webhost-reload-generation (1+ agent-repl--webhost-reload-generation))
  (agent-repl--info agent-repl--webhost-central "elisp.webhost.load generation={generation}"
                    :generation agent-repl--webhost-reload-generation)
  (agent-repl--frontend-webview-navigate-widget xw (agent-repl-webhost-document-url agent-repl--webhost-url)))

(defun agent-repl-webhost-daemon-conn ()
  "Return the connection to the daemon the host and the sidebar belong on, or nil.
THE NEWEST DAEMON THE LINK KNOWS: the accepted successor during a
handover, else the live primary (`agent-repl-link-live').  The host and
the sidebar are daemon-wide, like the roster (roster.el), so they follow
the link and never a workspace\='s own connection.  Mid-handover the
workspaces are split across the daemon being left and its successor, and
the host used to follow whichever one\='s page reloaded last: on
2026-11-03 22:43:05 a page reloaded on the daemon being left pointed the
sidebar at a daemon that had exited 240ms before, and every stream it
held failed for four seconds.  Every load and move of the host and the
sidebar is decided here.  Nil only when no link stands."
  (or (agent-repl-link-successor) (agent-repl-link-live)))

(defun agent-repl--webhost-refuse-kill ()
  "Keep the host buffer alive against every kill but this module's own.
On `kill-buffer-query-functions' in the host buffer only: a perspective that
kills its buffers would otherwise take every workspace's page with it.
The refusal is by design, so it is recorded at info, never warn."
  (or agent-repl--webhost-killing
      (progn
        (agent-repl--info agent-repl--webhost-central
                          "elisp.webhost.kill-refused command={command}" :command (prin1-to-string this-command))
        nil)))

(defun agent-repl--webhost-on-load (event-type)
  "Replay the desired state when the host's EVENT-TYPE is `load-changed'.
At the load's finish the host's boot is read (`agent-repl--webview-on-finish').
ONE REPLAY PER DOCUMENT, when it is committed.  A navigation reports
`load-started', `load-committed' and `load-finished' (and a redirect),
and a replay at each ran it three times per load (2026-10-17).  A call
before commit reaches the document being left; from commit on it reaches
the new one, which queues it until the host starts (main.ts).  So the
replay at commit is the earliest that lands, and the only one needed.

The stage rides only the event itself, as `xwidget-webkit-callback'
reads it, so it is read here off `last-input-event' rather than passed."
  (when (eq event-type 'load-changed)
    (let ((status (nth 3 last-input-event)))
      (agent-repl--info agent-repl--webhost-central "elisp.webhost.load-changed status={status} pages={pages} shown={shown}"
                        :status status :pages (hash-table-count agent-repl--webhost-pages) :shown agent-repl--webhost-shown)
      (agent-repl--webview-on-commit
       status agent-repl--webhost-url (agent-repl--webhost-current-uri)
       #'agent-repl--webhost-take-back
       (lambda ()
         ;; From here on every answer is the new document's.
         (setq agent-repl--webhost-predates-reload-pending nil)
         (agent-repl--webhost-replay)))
      (agent-repl--webview-on-finish
       status agent-repl--webhost-url (agent-repl--webhost-current-uri) (agent-repl-webhost-xwidget)
       "agentReplHost" 'agent-repl--webhost-on-boot))))

(defun agent-repl--webview-on-commit (status own-url uri take-back replay)
  "Act on one load stage STATUS of a web view loaded at OWN-URL, now showing URI.
ONE REPLAY PER DOCUMENT, at `load-committed' (`agent-repl--webhost-on-load'),
and never into the blank document WebKit commits ahead of the first load
\(`agent-repl--webhost-blank-uri-p').  A committed URI off OWN-URL's origin
is an outward link that navigated the whole view, handed to TAKE-BACK;
anything else is the view's own page, which REPLAY hands its state.  Every
other stage does nothing."
  (when (and (equal status "load-committed") (not (agent-repl--webhost-blank-uri-p uri)))
    (if-let ((strayed (agent-repl--webview-strayed-uri own-url uri)))
        (funcall take-back strayed)
      (funcall replay))))

(defun agent-repl--webview-boot-script (global)
  "The script answering whether the page defining GLOBAL started, and its errors.
The errors are the page\='s earliest ones.
GLOBAL names the object the page hands Emacs once it has started
\(`agentReplHost', `agentReplSidebar').  `hooked' is false for a page from
a build before the error hook (webapp/index.html), which has kept none."
  (format (concat "JSON.stringify({started:!!window.%s,"
                  "hooked:Array.isArray(window.__agentReplPageErrors),"
                  "errors:Array.isArray(window.__agentReplPageErrors)?window.__agentReplPageErrors:[]})")
          global))

(defun agent-repl--webview-on-finish (status own-url uri xw global callback)
  "Read the boot of the page XW finished loading at URI, when it is its own.
At STATUS `load-finished' of the view's own page (not WebKit's blank
document, not a site off OWN-URL's origin) the page is asked whether it
started, as GLOBAL says, and what it threw (`agent-repl--webview-boot-script');
the answer goes to CALLBACK, a symbol (the read channel's crash invariant).
Every other stage does nothing.

THE BOOT IS READ AT THE LOAD, from Emacs's side.  Each document records its
own boot through its logger (webapp/src/host/boot.ts), but a page whose
entry never ran (a chunk that failed to load, or threw while it was
evaluated) has no logger: on 2026-11-01 every host page threw before its
first line with nothing recorded anywhere.  Its earliest errors are kept on
the page (webapp/index.html) and read here."
  (when (and xw
             (equal status "load-finished")
             (not (agent-repl--webhost-blank-uri-p uri))
             (not (agent-repl--webview-strayed-uri own-url uri)))
    (agent-repl--frontend-webview-execute-script-value xw (agent-repl--webview-boot-script global) callback)))

(defun agent-repl--webview-record-boot (scope view raw)
  "Record VIEW's RAW answer to `agent-repl--webview-boot-script' under SCOPE.
An error the page kept is an ERROR, naming every one: a page that threw
while booting is a defect.  Otherwise whether the page has started is
recorded at INFO: its code arrives by a dynamic import, which can settle
after the load, and its own records say how it went from there.  VIEW
names the web view in the record (`host', `sidebar')."
  (condition-case err
      (let* ((state (agent-repl-webhost-parse-answer raw))
             (errors (plist-get state :errors)))
        (if errors
            (agent-repl--error scope "elisp.webview.boot-errors view={view} started={started} errors={errors}"
                               :view view :started (plist-get state :started) :errors (prin1-to-string errors))
          (agent-repl--info scope "elisp.webview.boot-state view={view} started={started} hooked={hooked}"
                            :view view :started (plist-get state :started) :hooked (plist-get state :hooked))))
    (error
     (agent-repl--error scope "elisp.webview.boot-unreadable view={view} raw={raw} error={error}" :view view :raw (prin1-to-string raw) :error (prin1-to-string err)))))

(defun agent-repl--webhost-on-boot (raw)
  "Record the host's RAW boot answer (`agent-repl--webview-record-boot').
Called BY SYMBOL from the read channel
\(`agent-repl--frontend-webview-read-script')."
  (agent-repl--webview-record-boot agent-repl--webhost-central "host" raw))

(defun agent-repl--webhost-blank-uri-p (uri)
  "Return non-nil when URI is the blank document a web view holds before a load.
WebKit commits `about:blank' ahead of the host's first navigation (and the
host's page is not that document), so the commit is neither an outward link
to take the host back from -- the take-back's own navigation replaced the
page load still in flight, and the host's page never attached (2026-10-29,
`TestEmacsTabsRehydrateFromTheRosterOnConnect') -- nor a document to replay
into.  The host's own page commits after it."
  (equal uri "about:blank"))

(defun agent-repl--webhost-current-uri ()
  "Return the URI the host's main frame shows, or nil when there is no host."
  (when-let ((xw (agent-repl-webhost-xwidget)))
    (xwidget-webkit-uri xw)))

(defun agent-repl--webview-strayed-uri (own-url uri)
  "Return URI when a web view loaded at OWN-URL committed it outside its origin.
Each of Emacs's web views (the host, and the sidebar, sidebar-view.el) only
ever loads its own page; any other origin is an outward link that navigated
the whole web view.  Nil when OWN-URL is nil, URI is empty, or URI is on
OWN-URL's origin."
  (when (and own-url (stringp uri) (not (string-empty-p uri))
             (string-match "\\`https?://[^/]+" own-url))
    (let ((origin (match-string 0 own-url)))
      (unless (or (string= uri origin) (string-prefix-p (concat origin "/") uri))
        uri))))

(defun agent-repl--webhost-strayed-uri (uri)
  "Return URI when the host committed it outside its own origin, else nil.
The host only ever loads its own page (`agent-repl--webhost-url')."
  (agent-repl--webview-strayed-uri agent-repl--webhost-url uri))

(defun agent-repl--webhost-take-back (uri)
  "Navigate the host, which strayed to URI, back to its own page.
AN OUTWARD LINK NEVER OPENS IN THE WEBVIEW (owner ruling, 2026-10-26 -- an
intentional feature, do not change): every http(s) link opens in the Chrome
profile the workspace's login signs in as, through the daemon's OpenExternal
(webapp/src/link.ts).  A navigation that still reaches the host replaced
every workspace's page with the site (2026-10-26, 17:06), so it is taken back
at once and recorded at ERROR: the page that let the link through has a
defect to fix, and the link itself was not opened."
  (agent-repl--error agent-repl--webhost-central
                     "elisp.webhost.navigated-away uri={uri}: an outward link escaped the page's routing; the host is taken back and the link was not opened"
                     :uri uri)
  (agent-repl--webhost-load (agent-repl-webhost-xwidget)))

(defun agent-repl--webhost-callback (xwidget event-type)
  "The host XWIDGET's `callback': its prior handler, then the load handler.
INSTALLED BY NAME, never as a closure.  The xwidget keeps its callback for
the session, so a closure installed on it is code a hot reload cannot
reach: a closure calling `agent-repl--webhost-on-load' with one argument
broke when that function took two, and one calling it with two broke when
it went back to one, every load signalling \"Wrong number of arguments\"
and replaying nothing (2026-10-17).  By name, the host runs whatever this
module's current definitions are, and the prior handler rides the xwidget's
`agent-repl-prior-callback' property."
  (agent-repl--webview-call-prior xwidget event-type)
  (agent-repl--webhost-on-load event-type))

(defun agent-repl--webview-call-prior (xwidget event-type)
  "Hand EVENT-TYPE to the handler XWIDGET had before Emacs's own wrapped it.
Every one of Emacs's web views wraps its xwidget's `callback' by name
\(`agent-repl--webview-watch-load'), keeping the prior handler on the
xwidget's `agent-repl-prior-callback' property; the webkit machinery still
gets every event through it."
  (let ((prior (xwidget-get xwidget 'agent-repl-prior-callback)))
    (when (functionp prior) (funcall prior xwidget event-type))))

(defun agent-repl--webview-watch-load (xw callback)
  "Make XW's events reach CALLBACK, a symbol, keeping its own handler.
The xwidget event handler calls the widget's `callback' property, so the
existing one is WRAPPED rather than replaced: it is kept on
`agent-repl-prior-callback' for CALLBACK to hand on
\(`agent-repl--webview-call-prior').  CALLBACK is installed BY NAME, never as
a closure, so a hot reload reaches it (`agent-repl--webhost-callback')."
  (xwidget-put xw 'agent-repl-prior-callback (xwidget-get xw 'callback))
  (xwidget-put xw 'callback callback))

(defun agent-repl--webhost-watch-load (xw)
  "Make XW replay the desired state on every load, keeping its own handler.
The xwidget event handler calls the widget's `callback' property, so the
existing one is WRAPPED rather than replaced: the webkit machinery still gets
every event it needs.  The wrapper is `agent-repl--webhost-callback', by
name (see that function)."
  (agent-repl--webview-watch-load xw 'agent-repl--webhost-callback))

(defun agent-repl--webhost-rewatch ()
  "Put the live host's callback back on `agent-repl--webhost-callback'.
Run each time this file loads, so a hot reload heals a host that an
earlier build wrapped in a closure (see `agent-repl--webhost-callback').  That
closure held the creator's handler, `xwidget-webkit-callback' (the host is
created with no handler of its own, `agent-repl-webhost-ensure'), so that
handler is the prior one again."
  (when-let ((xw (agent-repl-webhost-xwidget)))
    (let ((installed (xwidget-get xw 'callback)))
      (unless (eq installed 'agent-repl--webhost-callback)
        (xwidget-put xw 'agent-repl-prior-callback 'xwidget-webkit-callback)
        (xwidget-put xw 'callback 'agent-repl--webhost-callback)
        (agent-repl--info agent-repl--webhost-central "elisp.webhost.rewatched replaced={replaced}"
                          :replaced (if (symbolp installed) installed (type-of installed)))))))

(defun agent-repl-webhost-ensure ()
  "Return the host's live xwidget, creating the host if needed.
The host is created on the daemon it belongs on
\(`agent-repl-webhost-daemon-conn'), once, and lives for the session.  No
window is touched: the host buffer is never displayed itself; workspace
slots display it."
  (or (agent-repl-webhost-xwidget)
      (let* ((url (agent-repl-webhost-url (agent-repl-webhost-daemon-conn)))
             (buf (progn
                    ;; A NEW HOST STARTS AT GENERATION 0.
                    (setq agent-repl--webhost-reload-generation 0)
                    (agent-repl--webview-make-hidden
                     (agent-repl-webhost-document-url url)
                     agent-repl-webhost-buffer-name #'agent-repl--webhost-refuse-kill
                     (lambda (buf)
                       (let ((agent-repl--webhost-killing t))
                         (agent-repl--frontend-kill-webview buf)))
                     "the web view host")))
             (xw (agent-repl--frontend-webview-live-widget buf)))
        (setq agent-repl--webhost-buffer buf
              agent-repl--webhost-url url)
        (agent-repl--webhost-watch-load xw)
        (agent-repl--info agent-repl--webhost-central "elisp.webhost.created url={url}" :url url)
        xw)))

(defun agent-repl--webview-make-hidden (url name refuse-kill kill what)
  "Create a hidden web view buffer NAME at URL, guarded by REFUSE-KILL.
The shape every one of Emacs's own web views shares (the host, and the
sidebar, sidebar-view.el): no window is touched, the buffer has no header or
mode line and no fringes (dividers.el), and REFUSE-KILL stands on its
`kill-buffer-query-functions'.
A buffer created without a live xwidget is killed through KILL, a function
of the buffer, and signals an error naming WHAT.  Returns the buffer."
  (let ((buf (save-window-excursion (agent-repl--frontend-make-webview-buffer url))))
    (with-current-buffer buf
      (setq-local xwidget-webkit-buffer-name-format name)
      (setq-local header-line-format nil)
      (setq-local mode-line-format nil)
      (rename-buffer name t)
      (add-hook 'kill-buffer-query-functions refuse-kill nil t))
    (agent-repl-dividers-fix-fringes buf 0)
    (unless (agent-repl--frontend-webview-live-widget buf)
      (funcall kill buf)
      (error "agent-repl: %s was created without a live xwidget" what))
    buf))

(defun agent-repl-webhost-kill ()
  "Kill the host and forget its desired state.  Every page goes with it."
  (when-let ((buf (agent-repl-webhost-buffer)))
    (let ((agent-repl--webhost-killing t))
      (agent-repl--frontend-kill-webview buf))
    (setq agent-repl--webhost-buffer nil
          agent-repl--webhost-url nil)
    (agent-repl-sidebar-view-kill)
    (agent-repl--info agent-repl--webhost-central "elisp.webhost.killed")))

;;;; ---- Calls -----------------------------------------------------------------

(defun agent-repl--webview-script (global pending method args)
  "The script calling METHOD with ARGS on the page object at window.GLOBAL.
Each of Emacs's own web views hands Emacs one such object (the host's
`agentReplHost', the sidebar's `agentReplSidebar').  A call made before the
page has started is queued on window.PENDING and run when it starts.
Each of ARGS is JSON-encoded, so nothing is spliced into the script unquoted.
A queued call answers `queued', naming the workspace id when the first of
ARGS is one, so the caller can ask again.  A page that has no METHOD (one
loaded from a build older than this elisp) answers `unknown-call' rather
than throwing, so the gap between the two is seen.
The answer is always a string: a null answer is dropped without a callback."
  (let ((call (format "h.%s(%s)" method (mapconcat #'json-encode args ",")))
        (op (json-encode method))
        (id (if (stringp (car args)) (json-encode (car args)) "null")))
    (format (concat "(function(){var c=function(h){return typeof h[%s]===\"function\"?%s:"
                    "JSON.stringify({op:%s,id:%s,outcome:\"unknown-call\",notes:[]});};"
                    "var h=window.%s;"
                    "if(h){return c(h);}"
                    "(window.%s=window.%s||[]).push(c);"
                    "return JSON.stringify({op:%s,id:%s,outcome:\"queued\",notes:[]});})()")
            op call op id global pending pending op id)))

(defun agent-repl--webhost-script (method &rest args)
  "The script calling the host's METHOD with ARGS, queued until the host starts.
See `agent-repl--webview-script'; an unknown call is handled by
`agent-repl--webhost-answered'."
  (agent-repl--webview-script "agentReplHost" "__agentReplHostPending" method args))

(defun agent-repl--webhost-predates-call (op)
  "The host has no OP: it was loaded from a build older than this elisp.
EMACS AND THE HOST SPEAK ONE PROTOCOL.  A host that predates a call Emacs
makes is reloaded on the daemon it belongs on
\(`agent-repl-webhost-daemon-conn'), never on the daemon a handover is
leaving.  One that still lacks the call after that reload is a daemon
serving an older webapp than this elisp, an ERROR no reload heals."
  (let* ((conn (agent-repl-webhost-daemon-conn))
         (url (and conn (agent-repl-webhost-url conn))))
    (cond
     (agent-repl--webhost-predates-reload-pending
      (agent-repl--info agent-repl--webhost-central
                        "elisp.webhost.predates-call op={op} action=none reason=reload-pending" :op op))
     ((null conn)
      (agent-repl--warn agent-repl--webhost-central
                        "elisp.webhost.predates-call op={op} action=none reason=no-link" :op op))
     ((equal url agent-repl--webhost-reloaded-for-call)
      (agent-repl--error agent-repl--webhost-central
                         "elisp.webhost.predates-call op={op} action=none reason=served-webapp-predates-elisp url={url}"
                         :op op :url url))
     (t
      (setq agent-repl--webhost-reloaded-for-call url
            agent-repl--webhost-predates-reload-pending t)
      (agent-repl--info agent-repl--webhost-central
                        "elisp.webhost.predates-call op={op} action=reload url={url}" :op op :url url)
      (agent-repl-webhost-reload)))))

(defun agent-repl--webhost-answer-ws (answer)
  "The log scope for ANSWER: the workspace it names, or the central scope."
  (let ((id (plist-get answer :id)))
    (or (and (stringp id) (fboundp 'agent-repl--ws-by-ref-id)
             (agent-repl--ws-by-ref-id id))
        agent-repl--webhost-central)))

(defun agent-repl--webhost-record-note (scope op note)
  "Record NOTE, which the host attached to its answer to OP, under SCOPE.
NOTE is (:level LEVEL :text TEXT): LEVEL \"info\" for what a working host
does (a page cooling, a page from another build mid-rollout) and \"warn\"
for what it should never see.  A bare string is a host from a build before
notes carried a level, recorded at WARN as that build recorded them all; a
level this build does not know is an ERROR naming it, never dropped."
  (let ((level (cond ((stringp note) 'warn)
                     ((equal (plist-get note :level) "info") 'info)
                     ((equal (plist-get note :level) "warn") 'warn))))
    (if level
        ;; One site for every note: its level tells a host's notes apart.
        (agent-repl--log-at level scope "elisp.webhost.note op={op} note={note}"
                            :op op :note (if (stringp note) note (plist-get note :text)))
      (agent-repl--error scope "elisp.webhost.note-unknown-level op={op} note={note}"
                         :op op :note (prin1-to-string note)))))

(defun agent-repl-webhost-parse-answer (raw)
  "The host\='s RAW answer to a call or a read, as a plist.
JSON null and false read as nil, arrays as lists.  Signals when RAW is not
JSON; every reader of a host answer parses it here."
  (json-parse-string raw :object-type 'plist :array-type 'list
                     :null-object nil :false-object nil))

(defun agent-repl--webview-answered (raw prefix scope-of central predates)
  "Record RAW, one of Emacs's web views' answers to a call, and its notes.
The one shape every view's answer takes (webapp/src/host/answers.ts): the
call, its outcome and its notes are recorded under the scope SCOPE-OF answers
for the parsed answer, as PREFIX.answer; a view that lacks the call
\(`unknown-call') is handed to PREDATES with the call's name; an answer that
cannot be read is recorded at ERROR under CENTRAL as PREFIX.answer-unreadable."
  (condition-case err
      (let* ((answer (agent-repl-webhost-parse-answer raw))
             (scope (funcall scope-of answer))
             (op (plist-get answer :op)))
        (agent-repl--log scope "{prefix}.answer op={op} id={id} outcome={outcome}"
                         :prefix prefix :op op :id (plist-get answer :id) :outcome (plist-get answer :outcome))
        (when (equal (plist-get answer :outcome) "unknown-call")
          (funcall predates op))
        (dolist (note (plist-get answer :notes))
          (agent-repl--webhost-record-note scope op note)))
    (error
     (agent-repl--error central "{prefix}.answer-unreadable raw={raw} error={error}" :prefix prefix :raw (prin1-to-string raw) :error (prin1-to-string err)))))

(defun agent-repl--webhost-answered (raw)
  "Record the host's RAW answer to a call, and every note it carries.
The xwidget `javascript-callback' handler calls this BY SYMBOL: see
`agent-repl--frontend-webview-read-script' for why a closure would crash."
  (agent-repl--webview-answered raw "elisp.webhost" #'agent-repl--webhost-answer-ws
                                agent-repl--webhost-central #'agent-repl--webhost-predates-call))

(defun agent-repl--webhost-call (method &rest args)
  "Call the host's METHOD with ARGS; non-nil when the call was sent.
A call with no host to send it to sends nothing: the desired state it served
is recorded by the caller and replayed when the host loads."
  (if-let ((xw (agent-repl-webhost-xwidget)))
      (progn
        (agent-repl--frontend-webview-execute-script-value
         xw (apply #'agent-repl--webhost-script method args) 'agent-repl--webhost-answered)
        t)
    (agent-repl--log agent-repl--webhost-central "elisp.webhost.call-skipped method={method} reason=no-host" :method method)
    nil))

(defun agent-repl-webhost-read (method args callback)
  "Ask the host's METHOD with ARGS, handing its answer string to CALLBACK.
CALLBACK must be a symbol naming a function (the read channel's crash
invariant).  Non-nil when the question was sent; nil when there is no host."
  (if-let ((xw (agent-repl-webhost-xwidget)))
      (progn
        (agent-repl--frontend-webview-execute-script-value
         xw (apply #'agent-repl--webhost-script method args) callback)
        t)
    nil))

;;;; ---- Pages ----------------------------------------------------------------

(defun agent-repl--webhost-id (ws)
  "WS's workspace id, the key the host holds its page under; nil without a ref."
  (plist-get (and (fboundp 'agent-repl-host-ref) (agent-repl-host-ref ws)) :id))

(defun agent-repl-webhost-ensure-page (ws why)
  "Hold WS's page in the host at WS's URL, loaded for WHY, creating the host
if needed.  WHY, a load reason (`agent-repl-page-report-load-reasons'), is
kept with the page (`agent-repl-webhost-page-reason').  Answers WS's id.
Signals when WS has no ref or no connection: its URL cannot be built
\(`agent-repl-frontend-webview-url')."
  (let* ((url (agent-repl-frontend-webview-url ws))
         (id (agent-repl--webhost-id ws))
         (was (gethash id agent-repl--webhost-pages)))
    (agent-repl-webhost-ensure)
    ;; AN ENSURE HANDS THE PAGE TO THE HOST, so it is no longer deferred.
    (unless (and (equal (plist-get was :url) url) (eq (plist-get was :why) why)
                 (not (plist-get was :deferred)))
      (puthash id (agent-repl--webhost-page-entry url why) agent-repl--webhost-pages)
      (agent-repl--info ws "elisp.webhost.page-ensured ws={ws} id={id} why={why}" :ws ws :id id :why why))
    ;; A HELD PAGE IS NO LONGER HELD BACK: the host drops its load button.
    (remhash id agent-repl--webhost-held-back)
    (agent-repl--webhost-call "ensure" id url)
    id))

(defun agent-repl-webhost-hold-back (ws)
  "Hold WS\='s page back until the user asks for it.
The host draws a load button in its place while WS is shown.  Signals
when WS has no ref: a workspace Emacs shows is always registered."
  (let* ((ref (agent-repl-host-ref ws))
         (id (plist-get ref :id))
         (dir (plist-get ref :dir)))
    (unless (and id dir)
      (agent-repl--error ws "elisp.webhost.hold-back-unregistered ws={ws} ref={ref}" :ws ws :ref (prin1-to-string ref))
      (error "webhost: %s has no workspace ref to hold its page back under" ws))
    (unless (equal (gethash id agent-repl--webhost-held-back) dir)
      (puthash id dir agent-repl--webhost-held-back)
      (agent-repl--info ws "elisp.webhost.page-held-back ws={ws} id={id}" :ws ws :id id))
    (agent-repl--webhost-call "holdBack" id dir)
    id))

(defun agent-repl-webhost-held-back-p (ws)
  "Non-nil when the host is meant to hold WS\='s page back."
  (let ((id (agent-repl--webhost-id ws)))
    (and id (gethash id agent-repl--webhost-held-back) t)))

(defvar agent-repl--webhost-switch-started nil
  "The user\='s latest switch not yet handed to a show: (WS . UNIX-MS), or nil.
Set by `agent-repl-webhost-note-switch\=' at the switch keystroke, taken by
the next `agent-repl-webhost-show\=' whatever workspace it shows, so an
instant can never be charged to a later show it did not cause.")

(defun agent-repl-webhost-note-switch (ws)
  "Note that the user\='s switch to WS began now, for the page to measure.
The page times the switch from this instant to its first shown frame, or to
its conversation drawn on a first show (webapp/src/switch-latency.ts), and
reports it to the daemon\='s metrics.  The instant is the host\='s wall
clock in Unix milliseconds, the clock the page reads too.  Answers the
instant, which the switch\='s select carries to the sidebar."
  (let ((started (agent-repl--now-unix-ms)))
    (setq agent-repl--webhost-switch-started (cons ws started))
    started))

(defun agent-repl--webhost-take-switch-start (ws)
  "The noted switch start for WS in Unix milliseconds, or nil; always cleared."
  (let ((noted agent-repl--webhost-switch-started))
    (setq agent-repl--webhost-switch-started nil)
    (and noted (equal (car noted) ws) (cdr noted))))

(defun agent-repl-webhost-downtime-start (ws)
  "The instant a daemon change took WS\='s daemon, in epoch ms, or nil.
Answered only when the user is viewing WS: nobody feels the outage of a
workspace not shown.  The reattach walk that found the outage carries the
instant (`agent-repl-host--begin-walk'), so it cannot outlive that walk:
the page measures from it to its conversation drawn
\(webapp/src/viewed-downtime.ts) when a load takes it
\(`agent-repl--webhost-take-downtime'), and Emacs measures it when the walk
lands with no load having taken it (`agent-repl-host--measure-downtime')."
  (when (agent-repl-webhost-shown-p ws)
    (let ((started (agent-repl--now-unix-ms)))
      (agent-repl--info ws "elisp.webhost.downtime-noted ws={ws} id={id}"
                        :ws ws :id (agent-repl--webhost-id ws))
      started)))

(defun agent-repl--webhost-take-downtime (id)
  "The downtime start the walk of page ID\='s workspace carries, or nil.
The walk gives it up once (`agent-repl-host-take-downtime')."
  (let ((ws (and (fboundp 'agent-repl--ws-by-ref-id) (agent-repl--ws-by-ref-id id))))
    (and ws (fboundp 'agent-repl-host-take-downtime)
         (agent-repl-host-take-downtime ws))))

(defun agent-repl--webhost-downtime-args (id)
  "The trailing call arguments handing page ID its downtime start: (MS), or nil.
Takes the instant (`agent-repl--webhost-take-downtime'), so a load that
asks for no downtime sends the call as it always was."
  (when-let ((started (agent-repl--webhost-take-downtime id)))
    (list started)))

(defun agent-repl-webhost-show (ws)
  "Show WS's page in the host.  Nothing is sent when it is already the one shown.
A switch the user began to WS (`agent-repl-webhost-note-switch\=') rides the
show, so the page can measure it."
  (let ((id (agent-repl--webhost-id ws))
        (switch-started (agent-repl--webhost-take-switch-start ws)))
    (when (fboundp 'agent-repl-page-unload-note-shown)
      (agent-repl-page-unload-note-shown ws))
    (when (and id (not (equal id agent-repl--webhost-shown)))
      (setq agent-repl--webhost-shown id)
      (agent-repl--info ws "elisp.webhost.show ws={ws} id={id}" :ws ws :id id)
      ;; A PAGE A RELOAD DEFERRED BOOTS NOW, the one page the show asks for.
      (agent-repl--webhost-hand-over-deferred id)
      (agent-repl--webhost-call "show" id switch-started)
      ;; THE SIDEBAR'S HIGHLIGHT MOVES WITH THE PAGE, in the same command:
      ;; the sidebar is a web view of its own (sidebar-view.el).
      (agent-repl-sidebar-view-mark-shown id))))

(defun agent-repl-webhost-remove (ws &optional unloading)
  "Drop WS's page from the host, and everything held for it.
UNLOADING keeps WS's gate slot: the webhost draws the gate itself, so an
unloaded page's workspace still shows its gate at the composer's height
\(webapp/src/host/gate.ts).  Answers non-nil when a page was held and is
now dropped, so the caller reports the unload
\(`agent-repl-page-report-unloaded'), and runs
`agent-repl-webhost-page-removed-functions' with WS.

A REMOVAL WITH NOTHING HELD SENDS NOTHING.  Every teardown of a workspace
calls this, held page or not, so a workspace whose tab is torn down and
revived over and over (a slot made with no page each time) wrote a
`page-removed' record and a host call per teardown for a page already gone
\(2026-11-23: 1,870 records in 90 minutes, 829 of them for one workspace
that ensured a page 40 times).  The skip is recorded at DEBUG with its
cause, so the teardown that asked stays visible."
  (when-let ((id (agent-repl--webhost-id ws)))
    (let ((page (gethash id agent-repl--webhost-pages))
          (held-back (gethash id agent-repl--webhost-held-back))
          (dock (and (not unloading)
                     (gethash id agent-repl--webhost-gate-docks)))
          (ingress (gethash id agent-repl--webhost-held-ingress))
          (shown (equal id agent-repl--webhost-shown)))
      (if (not (or page held-back dock ingress shown))
          (progn
            (agent-repl--log ws "elisp.webhost.page-remove-skipped ws={ws} id={id} cause=nothing-held" :ws ws :id id)
            nil)
        (remhash id agent-repl--webhost-pages)
        (remhash id agent-repl--webhost-held-back)
        (unless unloading (remhash id agent-repl--webhost-gate-docks))
        (remhash id agent-repl--webhost-held-ingress)
        (when shown
          (setq agent-repl--webhost-shown nil))
        (agent-repl--info ws "elisp.webhost.page-removed ws={ws} id={id}" :ws ws :id id)
        (agent-repl--webhost-call "remove" id)
        (when page
          (run-hook-with-args 'agent-repl-webhost-page-removed-functions ws))
        (and page t)))))

(defun agent-repl-webhost-shown-p (ws)
  "Non-nil when WS\='s page is the one the host shows."
  (let ((id (agent-repl--webhost-id ws)))
    (and id (equal id agent-repl--webhost-shown))))

(defun agent-repl-webhost-has-page-p (ws)
  "Non-nil when the host is meant to hold WS's page."
  (let ((id (agent-repl--webhost-id ws)))
    (and id (gethash id agent-repl--webhost-pages) t)))

(defun agent-repl-webhost-page-reason (ws)
  "The reason WS's held page was loaded for, or nil when no page is held.
A STORED REASON THE RUNNING BUILD NO LONGER NAMES is a page held before the
current reasons existed: a running Emacs hot-loads new code over the pages
it holds, and a landing that renames a reason leaves each page with the old
name (2026-11-25 12:33, a restatement of a page held as `awake' after the
rename to `allocated' breached the page-state contract).  Such a page is
rewritten to `held-before-reasons', once, and recorded at INFO.  The reasons
the build names are page-report.el's (`agent-repl-page-report-held-reasons');
they are read here, when the reason is asked for, so the order the two files
load in during a reload does not matter."
  (let* ((id (agent-repl--webhost-id ws))
         (page (and id (gethash id agent-repl--webhost-pages)))
         (why (plist-get page :why)))
    (when (and why (not (memq why agent-repl-page-report-held-reasons)))
      (puthash id (plist-put (copy-sequence page) :why 'held-before-reasons)
               agent-repl--webhost-pages)
      (agent-repl--info ws "elisp.webhost.page-reason-retired ws={ws} id={id} why={why}"
                        :ws ws :id id :why why)
      (setq why 'held-before-reasons))
    why))

(defun agent-repl-webhost-reload-page (ws)
  "Load WS's page again, at its URL now: re-point it when the URL moved
\(a daemon handover), reload it in place otherwise.  The page keeps the
reason it was loaded for.  WS's page is held: a page not held is a defect,
recorded at ERROR and signalled.

A HANDOVER NEVER RELOADS THE HOST.  Reloading it replaced every page at
once, and the page on screen stood blank for seconds (4.8s on the
2026-10-23 14:38 deploy).  WS's page alone is re-pointed at the daemon
WS moved to: the host keeps a shown page on screen until its replacement
has drawn (host.ts), so nobody sees it blank.  THE HOST\='S OWN CALLS DO
NOT MOVE WITH A PAGE: they follow the link (`agent-repl-webhost-follow-daemon')."
  (let* ((url (agent-repl-frontend-webview-url ws))
         (id (agent-repl--webhost-id ws))
         (started (agent-repl--now-unix-ms)))
    ;; ONLY A HELD PAGE IS RELOADED: an unloaded one is not loaded by a reload
    ;; (`agent-repl-frontend-reload-webview'), so it has no reason to keep.
    (unless (gethash id agent-repl--webhost-pages)
      (agent-repl--error ws "elisp.webhost.reload-unheld ws={ws} id={id}" :ws ws :id id)
      (error "webhost: %s holds no page to reload" ws))
    (cond
     ;; A DEFERRED PAGE IS NOT IN THE HOST TO RELOAD: it is re-pointed here
     ;; alone, and boots at its URL when it is shown.
     ((agent-repl--webhost-deferred-p id)
      (puthash id (plist-put (copy-sequence (gethash id agent-repl--webhost-pages)) :url url)
               agent-repl--webhost-pages))
     ((equal (agent-repl--webhost-page-url id) url)
      (apply #'agent-repl--webhost-call "reload" id started
             (agent-repl--webhost-downtime-args id)))
     (t
      ;; A RE-POINTED PAGE KEEPS THE REASON IT WAS LOADED FOR: it is the same
      ;; page, held at the daemon WS moved to.
      (puthash id (agent-repl--webhost-page-entry url (agent-repl-webhost-page-reason ws))
               agent-repl--webhost-pages)
      (apply #'agent-repl--webhost-call "ensure" id url nil started
             (agent-repl--webhost-downtime-args id))))
    (agent-repl--info ws "elisp.webhost.page-reloaded ws={ws} id={id} deferred={deferred}"
                      :ws ws :id id :deferred (and (agent-repl--webhost-deferred-p id) t))
    id))

(defun agent-repl-webhost-follow-daemon ()
  "Point the host's own calls, and the sidebar's, at the daemon they belong on.
That daemon is the link\='s newest (`agent-repl-webhost-daemon-conn').
The host keeps its page and every workspace\='s; only where its services\='
calls, and the sidebar\='s (sidebar-view.el), go moves (`setDaemon').
Run by the link\='s up, handover and promotion edges, never by a page: a
handover moves the host once, onto the successor, nothing moves it back
onto the daemon being left, and a daemon Emacs relinked to after a
restart (on a fresh port) takes the host\='s calls at its link-up."
  (let ((origin (agent-repl-webhost-origin (agent-repl-webhost-daemon-conn))))
    (unless (equal origin (or agent-repl--webhost-daemon-origin
                              (and agent-repl--webhost-url
                                   (agent-repl--webhost-url-origin agent-repl--webhost-url))))
      (setq agent-repl--webhost-daemon-origin origin)
      (agent-repl--info agent-repl--webhost-central "elisp.webhost.follows-daemon to={to}" :to origin)
      (agent-repl--webhost-call "setDaemon" origin)
      (agent-repl-sidebar-view-follow-daemon origin))))

(defun agent-repl-webhost-on-link-up (_conn)
  "Move the host and the sidebar onto the daemon the link just came up on.
A restarted daemon listens on a fresh port, and the host\='s page still
names the one that exited."
  (agent-repl-webhost-follow-daemon))

(defun agent-repl-webhost-on-link-handover (_old _new)
  "Move the host and the sidebar onto the successor the link just accepted."
  (agent-repl-webhost-follow-daemon))

(defun agent-repl-webhost-on-link-promote (_old _new)
  "Keep the host and the sidebar on the successor the link just promoted.
Already there since its acceptance (`agent-repl-webhost-on-link-handover'),
so this moves nothing unless the host was loaded on the daemon being left
in between."
  (agent-repl-webhost-follow-daemon))

(add-hook 'agent-repl-link-up-functions #'agent-repl-webhost-on-link-up)
(add-hook 'agent-repl-link-handover-functions #'agent-repl-webhost-on-link-handover)
(add-hook 'agent-repl-link-promote-functions #'agent-repl-webhost-on-link-promote)

(defun agent-repl--webhost-url-origin (url)
  "The scheme, host and port of URL, as the host page reads its own origin."
  (let ((parsed (url-generic-parse-url url)))
    (format "%s://%s:%d" (url-type parsed) (url-host parsed) (url-port parsed))))

(defun agent-repl-webhost-set-gate-dock (ws pixels)
  "Tell the host the PIXELS tall slot WS's gate takes; kept for its reloads.
The host draws the gate whether or not WS's page is loaded."
  (when-let ((id (agent-repl--webhost-id ws)))
    (puthash id pixels agent-repl--webhost-gate-docks)
    (agent-repl--webhost-call "setGateDock" id pixels)))

(defun agent-repl-webhost-set-sidebar-offset (pixels)
  "Tell the host the sidebar's window starts PIXELS below its own.
Kept for the host's reloads.
The host draws the sidebar's row panels beside it, at the row's height plus
this (webapp/src/host/sidebar-popups.ts).  Nothing is sent when PIXELS is
the offset already told."
  (unless (equal pixels agent-repl--webhost-sidebar-offset)
    (setq agent-repl--webhost-sidebar-offset pixels)
    (agent-repl--info agent-repl--webhost-central "elisp.webhost.sidebar-offset pixels={pixels}" :pixels pixels)
    (agent-repl--webhost-call "setSidebarOffset" pixels)))

(defun agent-repl-webhost-set-held-ingress (ws entries)
  "Tell WS's page the held-prompt ingress ENTRIES for WS; kept for its reloads.
ENTRIES is a vector of hash tables, each an entry's `key', `queuedAt' and
`said' (webapp/src/host/protocol.ts `HeldIngressWireEntry'), the whole list.
The page draws them while it cannot reach the daemon, so a prompt sent
during an outage is seen as taken."
  (when-let ((id (agent-repl--webhost-id ws)))
    (puthash id entries agent-repl--webhost-held-ingress)
    (agent-repl--webhost-call "setHeldIngress" id entries)))

(defun agent-repl-webhost-show-editor-notice (ws text)
  "Hand WS's page TEXT, a notice from its composer; non-nil when sent.
The page's footer draws it as a transient line (webapp/src/footer/
editor-notice.ts).  Not kept for the page's reloads: a transient is over
once its window passes, so a page that loads later has nothing to draw."
  (when-let ((id (agent-repl--webhost-id ws)))
    (agent-repl--webhost-call "showEditorNotice" id text)))

(defun agent-repl-webhost-set-log-level (level until-ms)
  "Raise the host and every page to LEVEL until UNTIL-MS (epoch ms).
LEVEL `info', with UNTIL-MS nil, closes the window.  Kept for the host's
reloads while the window lasts.  Non-nil when the call was sent."
  (setq agent-repl--webhost-log-level (unless (eq level 'info) (cons level until-ms)))
  (agent-repl-sidebar-view-set-log-level level until-ms)
  (agent-repl--webhost-call "setLogLevel" (symbol-name level) until-ms))

(defun agent-repl-webhost-dismiss-digest (ws)
  "Ask WS's page to close its standing news digest."
  (when-let ((id (agent-repl--webhost-id ws)))
    (agent-repl--webhost-call "dismissDigest" id)))

(defun agent-repl-webhost-set-quiet (quiet)
  "Tell the sidebar and every page whether the lid-closed QUIET state stands.
While it stands each page stops its animation, clocks and polling, and
leaving it lets each draw what the daemon resyncs.  Followed on
`agent-repl-persistent-wifi-quiet-functions'; a host or sidebar that
loads is told again by its replay."
  (agent-repl-sidebar-view-set-quiet quiet)
  (when (agent-repl-webhost-xwidget)
    (agent-repl--webhost-call "setQuiet" (if quiet t :json-false))))

(add-hook 'agent-repl-persistent-wifi-quiet-functions #'agent-repl-webhost-set-quiet)

(defun agent-repl--webhost-tell-focus-moved (cause)
  "Tell the sidebar and every page of the host that Emacs moved its focus.
CAUSE is \"window\" or \"composer\" (webapp/src/focus-left.ts
`FocusMovedCause'): each page lets go of every notice and popup the pointer
raised on it, and records CAUSE as why.  With no host there are no pages to
tell, and nothing is sent to them."
  (agent-repl-sidebar-view-focus-moved cause)
  (when (agent-repl-webhost-xwidget)
    (agent-repl--webhost-call "focusMoved" cause)))

(defun agent-repl-webhost-focus-moved (&rest _)
  "Tell every page of the host that Emacs moved its focus.
Run from `window-selection-change-functions' and `after-focus-change-function',
so the selected window changing, or the frame gaining or losing the focus,
reaches the pages: each lets go of every notice the pointer raised on it
\(webapp/src/focus-left.ts), such as the hovered response's line in the
footer.  A key the web view forwards to Emacs selects another window without
the web view ever losing the focus, so the pages cannot see this for
themselves."
  (agent-repl--webhost-tell-focus-moved "window"))

(defun agent-repl-webhost-composer-used ()
  "Tell the sidebar and every page of the host the user used the composer.
THE COMPOSER CLOSES EVERY POPUP (owner request, 2026-11-19): a key or a
click in the composer lets go of every hover panel and click menu the
pointer raised in the sidebar or a page, as Emacs moving its focus does.
The composer already holds Emacs's focus while such a popup stands, so
neither gesture moves a focus `agent-repl-webhost-focus-moved' or the pages
see.  The composer's buffer-local `post-command-hook' entry; unlogged, as it
runs per keystroke."
  (agent-repl--webhost-tell-focus-moved "composer"))

(add-hook 'window-selection-change-functions #'agent-repl-webhost-focus-moved)
(add-function :after after-focus-change-function #'agent-repl-webhost-focus-moved)

;;;; ---- Replay and reload -----------------------------------------------------

(defun agent-repl--webhost-replay-lanes (ids)
  "IDS split into two lanes around the current workspace: `(AFTER . BEFORE)'.
The drawn tab order is a RING: the first and last tabs are next to each
other.  The tabs other than the current one are halved around it: AFTER
takes the nearer half going forward from the current tab, BEFORE the rest
going backward, each nearest first, and AFTER takes the odd one out.  So
with eleven tabs and the tenth current, AFTER is 11, 1, 2, 3, 4 and BEFORE
is 9, 8, 7, 6, 5.  A page whose workspace has no drawn tab, or every page
when no tab is current, goes to whichever lane is shorter then, in the
order given."
  (let* ((order (and (fboundp 'agent-repl-roster-drawn-tab-order)
                     (agent-repl-roster-drawn-tab-order)))
         (n (length order))
         (current (and (fboundp 'agent-repl--ws-current-name) (agent-repl--ws-current-name)))
         (here (and current (cl-position current order :test #'equal)))
         (after-span (/ n 2))
         after before untabbed)
    (dolist (id ids)
      (let* ((ws (and (fboundp 'agent-repl--ws-by-ref-id) (agent-repl--ws-by-ref-id id)))
             (at (and ws (cl-position ws order :test #'equal))))
        (if (or (null at) (null here))
            (push id untabbed)
          (let ((ahead (mod (- at here) n)))
            (if (<= ahead after-span)
                (push (cons ahead id) after)
              (push (cons (mod (- here at) n) id) before))))))
    (let* ((nearest-first (lambda (ranked)
                            (mapcar #'cdr (cl-stable-sort (nreverse ranked) #'< :key #'car))))
           (after (funcall nearest-first after))
           (before (funcall nearest-first before)))
      (dolist (id (nreverse untabbed))
        (if (<= (length after) (length before))
            (setq after (append after (list id)))
          (setq before (append before (list id)))))
      (cons after before))))

(defun agent-repl--webhost-adopting-p (id)
  "Non-nil when page ID\='s workspace has an adopt waiting on its page."
  (let ((ws (and (fboundp 'agent-repl--ws-by-ref-id) (agent-repl--ws-by-ref-id id))))
    (and ws (fboundp 'agent-repl-host-adopting-p) (agent-repl-host-adopting-p ws))))

(defun agent-repl--webhost-set-deferred (id deferred)
  "Mark page ID's held entry DEFERRED, or no longer, keeping its URL and reason.
A DEFERRED PAGE IS HELD HERE AND NOT BY THE HOST: a reload handed the host
only the shown page (`agent-repl--webhost-replay'), and this one is handed
over when it is shown (`agent-repl--webhost-hand-over-deferred')."
  (when-let ((page (gethash id agent-repl--webhost-pages)))
    (puthash id (if deferred
                    (plist-put (copy-sequence page) :deferred t)
                  (agent-repl--webhost-page-entry (plist-get page :url) (plist-get page :why)))
             agent-repl--webhost-pages)))

(defun agent-repl--webhost-page-entry (url why)
  "A held page's entry: held at URL, loaded for WHY, handed to the host."
  (list :url url :why why))

(defun agent-repl--webhost-deferred-p (id)
  "Non-nil when page ID is held here and not handed to the host since a reload."
  (plist-get (gethash id agent-repl--webhost-pages) :deferred))

(defun agent-repl-webhost-page-deferred-p (ws)
  "Non-nil when WS's page is held here and not handed to the host since a reload."
  (let ((id (agent-repl--webhost-id ws)))
    (and id (agent-repl--webhost-deferred-p id))))

(defun agent-repl--webhost-restate-page (id)
  "Restate to the daemon what the host holds of page ID's workspace.
THE DAEMON'S VIEW FOLLOWS THE HOST'S FRAMES: a deferred page has no frame,
so its deferral and its hand-over each restate it
\(`agent-repl-page-report-restate'), uncounted, as a reload's retirement
and replay of the shown page are.  A page whose workspace is not known by
its id has no ref to report under, and restates nothing."
  (when-let ((ws (and (fboundp 'agent-repl--ws-by-ref-id) (agent-repl--ws-by-ref-id id))))
    (agent-repl-page-report-restate ws)))

(defun agent-repl--webhost-defer-page (id)
  "Keep page ID held while the reloaded host is not handed it, until it is shown."
  (agent-repl--webhost-set-deferred id t)
  (agent-repl--info (agent-repl--webhost-answer-ws (list :id id))
                    "elisp.webhost.page-deferred id={id}" :id id)
  (agent-repl--webhost-restate-page id))

(defun agent-repl--webhost-hand-over-deferred (id)
  "Hand the host page ID now that it is shown, when a reload deferred it.
It boots as a first switch to an unloaded page does: the host creates its
frame, and the show that follows puts it on screen as it draws.  Non-nil
when it was handed over."
  (when (agent-repl--webhost-deferred-p id)
    (agent-repl--info (agent-repl--webhost-answer-ws (list :id id))
                      "elisp.webhost.page-handed-over id={id} why=shown" :id id)
    (agent-repl--webhost-replay-page id nil)
    (agent-repl--webhost-restate-page id)
    t))

(defun agent-repl--webhost-replay-page (id lane)
  "Hand the host page ID and its state; ID is no longer deferred.
Given a LANE, the host loads it once the pages before it in LANE have drawn.
A replay after a reload hands the reload's start with the page
\(`agent-repl--webhost-reload-started-ms')."
  (when-let ((url (agent-repl--webhost-page-url id)))
    (agent-repl--webhost-set-deferred id nil)
    (apply #'agent-repl--webhost-call "ensure" id url lane agent-repl--webhost-reload-started-ms
           (agent-repl--webhost-downtime-args id))
    (when-let ((entries (gethash id agent-repl--webhost-held-ingress)))
      (agent-repl--webhost-call "setHeldIngress" id entries))))

(defun agent-repl--webhost-replay ()
  "Hand the host everything it should hold, after a load: the host starts empty.
A RELOAD BOOTS ONE PAGE NOW, THE SHOWN ONE.  Every other page held before
the reload stays held here, DEFERRED: the host is handed it only when the
user shows it (`agent-repl--webhost-hand-over-deferred'), so a page nobody
looks at costs the web process nothing until it is shown, and a page that
was not held before the reload is not held after it.  On the 2026-11-25
12:32 deploy the reload replayed 13 pages in two lanes beside the loads a
new daemon asked for, 21 pages booted within 30 seconds on the web
process\='s one main thread, and it stood blocked for about 15 of them
\(`webhost.stall' blocks of 2.8s and 3.2s).  Booting each page when it is
shown is decided over booting them one at a time while the host is idle: a
page boot holds that same main thread for hundreds of milliseconds, so a
switch the user makes during one waits on it, and the owner\='s ruling of
2026-11-23 has a page that is not shown stay quiet until it is.  A switch
to a deferred page shows what a first switch to an unloaded page shows:
the host creates its frame and shows it as it boots.

THE HOST\='S FIRST LOAD HANDS EVERY PAGE OVER IN TWO LANES, ONE PAGE AT A
TIME IN EACH (owner rulings, 2026-10-17): no page was running before it,
so each page held is one the daemon\='s verdict wants loaded now.  The
shown page loads now; every other page is handed over IN TURN, in the lane
after the current workspace or the lane before it, nearest first
\(`agent-repl--webhost-replay-lanes').  The host loads each lane\='s next
page once its last has drawn (host.ts).  A switch to a page still waiting
loads it at once.

A PAGE WHOSE WORKSPACE IS MID-ADOPT LOADS AT ONCE TOO.  A handover\='s
first transfer reloads the host onto the successor, and the replay comes
while other workspaces\' adopts are still waiting on their pages: the
successor\='s rendezvous completes only once the page has called, inside
the host\='s own 10s call bound.  Queued behind a lane\='s other pages, two
such pages missed it on the 2026-10-22 11:14 deploy, and both adopts timed
out (`agent-repl-host-adopting-p')."
  ;; THE SIDEBAR'S OFFSET, which places the sidebar's row panels.
  (unless (zerop agent-repl--webhost-sidebar-offset)
    (agent-repl--webhost-call "setSidebarOffset" agent-repl--webhost-sidebar-offset))
  ;; EVERY GATE SLOT FIRST, a loaded page's or not: the host draws the gate
  ;; of whichever workspace is shown (webapp/src/host/gate.ts).
  (maphash (lambda (id pixels) (agent-repl--webhost-call "setGateDock" id pixels))
           agent-repl--webhost-gate-docks)
  (let (ids)
    (maphash (lambda (id _page) (push id ids)) agent-repl--webhost-pages)
    (when agent-repl--webhost-shown
      (agent-repl--webhost-replay-page agent-repl--webhost-shown nil)
      ;; A SHOWN PAGE HELD BACK is shown as its load button.
      (when-let ((dir (gethash agent-repl--webhost-shown agent-repl--webhost-held-back)))
        (agent-repl--webhost-call "holdBack" agent-repl--webhost-shown dir))
      (agent-repl--webhost-call "show" agent-repl--webhost-shown))
    (let* ((rest (delete agent-repl--webhost-shown (nreverse ids)))
           (adopting (cl-remove-if-not #'agent-repl--webhost-adopting-p rest))
           (others (cl-remove-if #'agent-repl--webhost-adopting-p rest)))
      (dolist (id adopting)
        (agent-repl--webhost-replay-page id nil))
      (if agent-repl--webhost-reload-started-ms
          (progn
            (dolist (id others)
              (agent-repl--webhost-defer-page id))
            (agent-repl--info agent-repl--webhost-central "elisp.webhost.replay-shown-only deferred={deferred} adopting={adopting} reload-started-ms={reload_started_ms}"
                              :deferred (length others) :adopting (length adopting)
                              :reload_started_ms agent-repl--webhost-reload-started-ms))
        (let ((lanes (agent-repl--webhost-replay-lanes others)))
          (dolist (id (car lanes))
            (agent-repl--webhost-replay-page id "after"))
          (dolist (id (cdr lanes))
            (agent-repl--webhost-replay-page id "before"))
          (agent-repl--info agent-repl--webhost-central "elisp.webhost.replay-in-turn after={after} before={before} adopting={adopting}"
                            :after (length (car lanes)) :before (length (cdr lanes)) :adopting (length adopting))))))
  ;; THE RELOAD'S START WAS HANDED WITH THIS REPLAY'S PAGES; a later load is
  ;; not this reload's.
  (setq agent-repl--webhost-reload-started-ms nil)
  (when (and agent-repl--webhost-log-level
             (> (cdr agent-repl--webhost-log-level) (agent-repl--now-unix-ms)))
    (agent-repl--webhost-call "setLogLevel" (symbol-name (car agent-repl--webhost-log-level))
                              (cdr agent-repl--webhost-log-level)))
  (when (agent-repl-persistent-wifi-quiet-p)
    (agent-repl--webhost-call "setQuiet" t)))

(defun agent-repl--webhost-reload-now ()
  "Reload the host: retire its pages, then navigate.
THE PAGES END BEFORE THE NAVIGATION, by the host's own act (its
`retireAll'): a navigation cancels every frame's loads before their
documents see `pagehide', and each page read its streams' ends as a cut
link and drew the unreachable chip (2026-10-24).  The navigation runs on
the host's answer (`agent-repl--webhost-on-retired')."
  (setq agent-repl--webhost-reload-timer nil)
  (if (agent-repl-webhost-xwidget)
      (agent-repl--webhost-report-pages-unloading
       (agent-repl--webhost-page-workspaces)
       #'agent-repl--webhost-retire)
    (agent-repl--log agent-repl--webhost-central "elisp.webhost.reload-skipped reason=no-host")))

(defun agent-repl--webhost-page-workspaces ()
  "Every workspace the host holds a page for, by name."
  (let (out)
    (maphash (lambda (id _page)
               (when-let ((ws (and (fboundp 'agent-repl--ws-by-ref-id) (agent-repl--ws-by-ref-id id))))
                 (push ws out)))
             agent-repl--webhost-pages)
    (nreverse out)))

(defun agent-repl--webhost-report-pages-unloading (workspaces then)
  "Tell the daemon each of WORKSPACES' pages is unloading on purpose, then THEN.
THE DAEMON IS TOLD FIRST, as a page unload tells it
\(`agent-repl-host-report-page-unloading'): a page's web stream that ends
with the host's reload is then an awaited hop, never a hop down, and its
row is not drawn severed (2026-10-24, seven rows on every webapp deploy).
THEN runs once every report has answered, landed or not: the reload is
the deploy's, and a page whose report did not land is recorded."
  (let ((left (length workspaces)))
    (if (zerop left)
        (funcall then)
      (dolist (ws workspaces)
        (let ((answered (lambda ()
                          (setq left (1- left))
                          (when (zerop left) (funcall then)))))
          (agent-repl-host-report-page-unloading
           ws answered
           (lambda ()
             (agent-repl--info ws "elisp.webhost.reload-unloading-unreported ws={ws}" :ws ws)
             (funcall answered))))))))

(defun agent-repl--webhost-retire ()
  "Ask the host to end every page, navigating it on its answer."
  (if (agent-repl-webhost-read "retireAll" nil 'agent-repl--webhost-on-retired)
      (agent-repl--log agent-repl--webhost-central "elisp.webhost.retiring pages={pages}"
                       :pages (hash-table-count agent-repl--webhost-pages))
    (agent-repl--webhost-navigate)))

(defun agent-repl--webhost-on-retired (raw)
  "Navigate the host now that RAW, its `retireAll' answer, says its pages ended.
Called BY SYMBOL from the read channel (`agent-repl-webhost-read').

THE RELOAD NAVIGATES EXACTLY ONCE.  A host older than `retireAll' answers
`unknown-call', and that answer's own handling reloads it
\(`agent-repl--webhost-predates-call'): navigating here too sent the host
three navigations in 20ms, each cutting off the last (2026-10-24).  A host
still booting answers `queued' and holds no page yet, so it is navigated.
An answer that cannot be read is recorded at ERROR and still navigates: it
is the reload asked for."
  (let ((outcome nil))
    (condition-case err
        (let ((answer (agent-repl-webhost-parse-answer raw)))
          (agent-repl--webhost-answered raw)
          (setq outcome (plist-get answer :outcome))
          (agent-repl--info agent-repl--webhost-central "elisp.webhost.retired outcome={outcome} pages={pages}"
                            :outcome outcome :pages (plist-get answer :pages)))
      (error
       (agent-repl--error agent-repl--webhost-central
                          "elisp.webhost.retire-answer-unreadable raw={raw} error={error}" :raw (prin1-to-string raw) :error (prin1-to-string err))))
    (if (equal outcome "unknown-call")
        (agent-repl--info agent-repl--webhost-central
                          "elisp.webhost.retire-predated: the host predates retireAll; its reload is the predates call's")
      (agent-repl--webhost-navigate))))

(defun agent-repl--webhost-navigate ()
  "Navigate the host to its URL on its daemon; its load replays the rest.
Its daemon is the one it belongs on (`agent-repl-webhost-daemon-conn'),
read as the navigation runs, never when the reload was asked for, so a
handover in between cannot land the host on the daemon it left.  With no
link standing the host is left where it is, at WARN: the daemon the link
next reaches pushes the host\='s reload itself when the host runs another
webapp than it serves."
  (let ((xw (agent-repl-webhost-xwidget))
        (conn (agent-repl-webhost-daemon-conn)))
    (cond
     ((null xw)
      (agent-repl--log agent-repl--webhost-central "elisp.webhost.reload-skipped reason=no-host"))
     ((null conn)
      (agent-repl--warn agent-repl--webhost-central "elisp.webhost.reload-skipped reason=no-link pages={pages}"
                        :pages (hash-table-count agent-repl--webhost-pages)))
     (t
      (setq agent-repl--webhost-url (agent-repl-webhost-url conn)
            agent-repl--webhost-daemon-origin nil
            agent-repl--webhost-reload-started-ms (agent-repl--now-unix-ms))
      (agent-repl--webhost-load xw)
      ;; THE SIDEBAR RELOADS WITH THE HOST, onto the same daemon, so the
      ;; two documents run one build (sidebar-view.el).
      (agent-repl-sidebar-view-navigate conn)
      (agent-repl--info agent-repl--webhost-central "elisp.webhost.reloaded pages={pages}"
                        :pages (hash-table-count agent-repl--webhost-pages))))))

(defun agent-repl-webhost-reload ()
  "Reload the host, and so every page, on the daemon it belongs on, once per turn.
Every page re-pointed in one turn of the command loop reloads the host
once, on the next turn.  The build the host comes onto is nobody's to
name, so the build a deploy brought is forgotten."
  (setq agent-repl--webhost-build nil)
  (unless agent-repl--webhost-reload-timer
    (setq agent-repl--webhost-reload-timer
          (run-at-time 0 nil #'agent-repl--webhost-reload-now))))

(defun agent-repl-webhost-reload-onto (build)
  "Reload the host onto the webapp BUILD a deploy brings.
THE HOST RELOADS ONCE PER BUILD.  A deploy tells every workspace with a
stale page, each on its own stream, so the pushes arrive over several
turns of the command loop (eight in 100ms, 2026-10-17), and each reload
replays every page.  The host's reload fetches the build the daemon
serves, which is BUILD from the first push on, so a push naming the build
the host was last reloaded onto is already met."
  (if (equal build agent-repl--webhost-build)
      (agent-repl--info agent-repl--webhost-central "elisp.webhost.reload-met build={build}" :build build)
    (agent-repl-webhost-reload)
    (setq agent-repl--webhost-build build)
    (agent-repl--info agent-repl--webhost-central "elisp.webhost.reload-onto build={build}" :build build)))

;;;; ---- Page entries held before reasons were kept ----

(defun agent-repl--webhost-held-page-reason (id)
  "The reason page ID's workspace holds its page now, by the load rules.
`shown' when the host shows it, `slot' when its page is wanted
\(`agent-repl-page-unload-wanted-p'), and `held-before-reasons' when no
load rule explains it."
  (let ((ws (agent-repl--ws-by-ref-id id)))
    (cond
     ((equal id agent-repl--webhost-shown) 'shown)
     ((and ws (agent-repl-page-unload-wanted-p ws)) 'slot)
     (t 'held-before-reasons))))

(defun agent-repl--webhost-migrate-page-entries ()
  "Convert every page entry held as a bare URL into (:url URL :why WHY), once.
A RUNNING EMACS HOT-LOADS THIS FILE OVER ITS OWN STATE: the pages it held
before each page kept its reason are bare URLs, and a restatement of one
found no reason (2026-11-24 06:21, seven held-without-reason ERRORs at a
handover).  Each is given the reason its workspace's state shows now
\(`agent-repl--webhost-held-page-reason').  A fresh Emacs holds no page
when this runs, so it converts nothing."
  (let (converted)
    (maphash (lambda (id page)
               (when (stringp page)
                 (push (cons id (agent-repl--webhost-page-entry page (agent-repl--webhost-held-page-reason id)))
                       converted)))
             agent-repl--webhost-pages)
    (pcase-dolist (`(,id . ,entry) converted)
      (puthash id entry agent-repl--webhost-pages)
      (agent-repl--info agent-repl--webhost-central
                        "elisp.webhost.page-entry-converted id={id} why={why}"
                        :id id :why (plist-get entry :why)))))

(agent-repl--webhost-migrate-page-entries)

(agent-repl--webhost-rewatch)

(provide 'webhost)

;;; webhost.el ends here
