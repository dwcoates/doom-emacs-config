;;; webhost.el --- the one web view that holds every workspace's page -*- lexical-binding: t; -*-

;;; Commentary:

;; ONE WEB VIEW PER PAGE (owner ruling, 2026-12-14).  Every loaded
;; workspace page is an xwidget of its own, in a WebKit web content process
;; of its own (`zettel-workspace--webhost-views'), so a page's memory ends with its
;; process when the page unloads.  Until then every page was an iframe of
;; one host web view: after about 1400 page loads that one process held
;; 1.2GB with one page loaded, above WebKit's memory-pressure line, and its
;; relief stalled every page's main thread every 30 seconds
;; (`daemon.webprocess.stall_beat', 2026-12-04).
;;
;; EVERY PAGE VIEW IS LIVE BEFORE IT IS SHOWN.  WebKit freezes a web view in
;; no window, and a frozen page woke and replayed everything it missed on
;; the switch to it (0.7 to 2.6s, measured 2026-10-12).  So each view is
;; attached, hidden, to the frame's window the moment it is created
;; (`zettel-workspace--webhost-attach', zettel-emacs's `xwidget-webkit-attach-hidden'),
;; and again whenever a window change leaves it in none: an attached view
;; runs as visible, at 60 frames a second (measured 2026-12-14), so a page
;; not shown pauses its own animations and rendering
;; (webapp/src/host/unshown-animations.ts).
;;
;; THE BUFFERS STAY WHAT THEY WERE.  Every workspace still has its own
;; webview buffer (`*agent-frontend-WS*', frontend.el), with its name, its
;; owner stamp and its place in the workspace's window layout.  It is a
;; SLOT: one character displaying an xwidget, the workspace's own page once
;; that page has drawn, and the webhost's CHROME VIEW while it has none
;; (`zettel-workspace-webhost-slot-xwidget').  A switch is a window showing
;; another slot.  Each page view's own buffer is hidden (its name starts
;; with a space) and refuses to be killed by anything but this module.
;;
;; THE CHROME VIEW (webapp/src/host/host.ts) is the webapp at `?host=1', in
;; one xwidget of its own: it draws the background every page shares, a
;; held-back page's load button, and the cold gate of a workspace with no
;; page loaded.  A loaded page docks its own gate (webapp/src/feed/gate-dock.ts).
;;
;; EMACS OWNS THE DESIRED STATE AND THE VIEWS.  Which pages exist (and at
;; which URL), which one is shown, and the gates' height and each page's held
;; ingress are recorded here.  A page says hello when it boots and is handed
;; everything it should know (`zettel-workspace--webhost-send-state'); a call made
;; before its script has started is queued ON THE PAGE and run when it
;; starts (webapp/src/host/embed.ts), so no call is lost to timing.  A page
;; speaks to Emacs only through its view's script messages
;; (`zettel-workspace--webhost-on-page-message'), and Emacs mirrors the facts it
;; pushes (its drawn conversation, its selection, its held highlight).
;;
;; EVERY CALL IS ANSWERED, AND THE ANSWER IS LOGGED.  The chrome view's and
;; each page's answers, and the notes they attach, are their way into the
;; logs beside their own loggers.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'json)
(require 'url-parse)

(declare-function zettel-workspace-open-tabs-waits-on-page-p "open-tabs" (id))
(declare-function zettel-workspace-persistent-wifi-quiet-p "persistent-wifi" ())
(declare-function zettel-workspace-sidebar-view-set-quiet "sidebar-view" (quiet))
(defvar zettel-workspace-persistent-wifi-quiet-functions)
(declare-function zettel-workspace-host-report-page-unloading "host" (ws on-reported on-not-reported))
(declare-function zettel-workspace--kill-buffer-unasked "core" (buf))
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace-host-ref "host" (ws))
(declare-function zettel-workspace-link-live "daemon-link" ())
(declare-function zettel-workspace-link-successor "daemon-link" ())
(declare-function zettel-workspace-connect-connection-address "connect" (conn))
(declare-function zettel-workspace--frontend-make-webview-buffer "frontend" (url))
(declare-function zettel-workspace-dividers-fix-fringes "dividers" (buf width))
(declare-function zettel-workspace--frontend-owned-widget "frontend" (buf))
(defvar zettel-workspace--owning-workspace)
(declare-function zettel-workspace--frontend-webview-execute-script-value "frontend" (xw script callback))
(declare-function zettel-workspace--frontend-webview-navigate-widget "frontend" (xwidget uri))
(declare-function zettel-workspace--frontend-webview-uri "frontend" (xwidget))
(declare-function zettel-workspace--frontend-resize-widget "frontend" (xw width height))
(declare-function zettel-workspace--frontend-slot-display "frontend" (buf xw))
(declare-function zettel-workspace--frontend-attach-hidden "frontend" (xw window))
(declare-function zettel-workspace--frontend-webview-process-id "frontend" (xw))
(declare-function zettel-workspace--frontend-widget-view-window "frontend" (xw))
(declare-function zettel-workspace--frontend-delete-dead-views "frontend" (xw))
(declare-function zettel-workspace--ws-get "workspace" (ws key))
(declare-function zettel-workspace-page-report-restate "page-report" (ws))
(declare-function zettel-workspace--frontend-kill-webview "frontend" (buf))
(declare-function zettel-workspace-frontend-webview-url "frontend" (ws))
(declare-function zettel-workspace--ws-by-ref-id "workspace" (id))
(declare-function zettel-workspace--frontend-window-body-size "frontend" (window))
(declare-function zettel-workspace-page-unload-wanted-p "page-unload" (ws))
(declare-function zettel-workspace-page-unload-note-shown "page-unload" (ws))
(declare-function zettel-workspace-roster-drawn-tab-order "roster" ())
(declare-function zettel-workspace--ws-current-name "workspace" ())
(declare-function zettel-workspace-sidebar-view-mark-shown "sidebar-view" (id))
(declare-function zettel-workspace-sidebar-view-follow-daemon "sidebar-view" (origin))
(declare-function zettel-workspace-sidebar-view-set-log-level "sidebar-view" (level until-ms))
(declare-function zettel-workspace-sidebar-view-focus-moved "sidebar-view" (cause))
(declare-function zettel-workspace-sidebar-view-navigate "sidebar-view" (conn))
(declare-function zettel-workspace-sidebar-view-kill "sidebar-view" ())
(declare-function xwidget-get "xwidget" (xwidget propname))
(declare-function xwidget-put "xwidget" (xwidget propname value))

;; The reasons a held page may carry are page-report.el's, which loads after
;; this file; they are read only when a page's reason is asked for.
(defvar zettel-workspace-page-report-held-reasons)

(defvar xwidget-webkit-buffer-name-format)
(defvar zettel-workspace-frontend-webview-mode)

(defconst zettel-workspace-webhost-buffer-name " *agent-webview-host*"
  "The host's buffer.  The leading space hides it from buffer lists, and it
matches no workspace buffer pattern, so no panel machinery mistakes it for a
workspace's own.")

(defconst zettel-workspace--webhost-central
  '(:zettel-workspace-central "the web view host spans every workspace")
  "The log scope of a host record that names no workspace.")

;;;; ---- Desired state ---------------------------------------------------------

(defvar zettel-workspace-webhost-page-removed-functions nil
  "Functions called with WS each time the host drops a page it held for WS.
Every drop of a page comes through `zettel-workspace-webhost-remove', so a
caller that relied on the page drawing hears here that it never will.")

(defvar zettel-workspace--webhost-pages (make-hash-table :test #'equal)
  "Workspace id -> its held page, (:url URL :why WHY), deferred or not.
What the host should hold.  URL is where the page is held; WHY is the
reason it was loaded for \(`zettel-workspace-page-report-load-reasons').  A
DEFERRED page is held but was not handed to the host since its last reload:
it is handed over when something waits on it
\(`zettel-workspace--webhost-reload-pages').
THE REASON LIVES WITH THE PAGE, so no page is held without one: a
restatement reads it here
\(`zettel-workspace-page-report-restate'), whatever connection asks.")

(defun zettel-workspace--webhost-page-url (id)
  "The URL page ID is held at, or nil when no page is held for ID."
  (plist-get (gethash id zettel-workspace--webhost-pages) :url))

(defvar zettel-workspace--webhost-held-back (make-hash-table :test #'equal)
  "Workspace id -> its dir, for each page held back until the user asks.
A cold-gated workspace\='s page is not loaded when it is shown
\(`zettel-workspace-page-unload-note-shown'): the host draws a load button in
its place (webapp/src/host/load-button.ts), whose click reaches Emacs as
the host stream\='s `load_page_requested'.  The dir completes the
workspace ref the button\='s call names.  Holding the page drops the
entry, as does removing it.")

(defvar zettel-workspace--webhost-shown nil
  "The workspace id whose page is shown, or nil.")

(defvar zettel-workspace--webhost-views)
(defvar zettel-workspace--webhost-incoming)

(defconst zettel-workspace--webhost-channel "zettel-workspace-host"
  "The tag every message of the page protocol carries.
As webapp/src/host/protocol.ts names it.")

(defvar zettel-workspace--webhost-chrome-selection nil
  "What the chrome view last said it holds selected: (:text TEXT :focused BOOL).")

(defvar zettel-workspace--webhost-gate-height nil
  "The PIXELS every cold gate takes, border included, or nil before it is told.
ONE HEIGHT FOR EVERY WORKSPACE, the composer's own
(`zettel-workspace-window-sync-gate-height').  Replayed to the chrome view when
it
loads, and to a page when it says hello.")

(defvar zettel-workspace--webhost-gates-admitted (make-hash-table :test #'equal)
  "The id of each workspace whose gate may be drawn -> t.
Written only by `zettel-workspace-webhost-set-gate-admitted'.  Kept while the
workspace\='s page is unloaded: the chrome view draws the gate of a
workspace with no page (webapp/src/host/gate.ts).  Every id is replayed to
the chrome view when it loads, and to its page when it says hello.")

(defvar zettel-workspace--webhost-daemon-origin nil
  "The daemon origin the host's own calls were last pointed at, or nil.
Nil until a handover first moves them; a host load starts on the daemon
that served it.")

(defvar zettel-workspace--webhost-reloaded-for-call nil
  "The host URL a reload for an unknown call last loaded, or nil.
A host loaded from that URL that still lacks a call is not stale: the
daemon serves a webapp older than this elisp, which no reload fixes.")

(defvar zettel-workspace--webhost-predates-reload-pending nil
  "Non-nil from a reload for an unknown call until the reloaded host loads.
Answers that arrive meanwhile come from the document being left, which was
already found stale, so they ask for nothing more.")

(defvar zettel-workspace--webhost-sidebar-offset 0
  "How far below a page's window top the sidebar's window content starts,
in pixels, as last measured (`zettel-workspace-sidebar-view-tell-offset').
Handed to each page on its hello.")

(defvar zettel-workspace--webhost-held-ingress (make-hash-table :test #'equal)
  "Workspace id -> the vector of its held-prompt ingress entries the page draws
while it cannot reach the daemon (`zettel-workspace-webhost-set-held-ingress').")

(defvar zettel-workspace--webhost-log-level nil
  "The log level window the chrome view and every page record at, or nil: a
cons \(LEVEL . UNTIL-MS), LEVEL a symbol and UNTIL-MS the window's end in
epoch milliseconds.  Handed to every view that loads before it ends.")

(defvar zettel-workspace--webhost-reload-timer nil
  "The pending webapp reload of a rollout burst, or nil.")

(defvar zettel-workspace--webhost-build nil
  "The webapp build a deploy last reloaded the host onto, or nil.
Nil too after any other reload, whose build nobody named
\(`zettel-workspace-webhost-reload-onto').")

(defvar zettel-workspace--webhost-url nil
  "The URL the host was last loaded at, which names the daemon it talks to.
A handover moves the host's calls off it without a reload
\(`zettel-workspace-webhost-follow-daemon').")

(defvar zettel-workspace--webhost-killing nil
  "Non-nil only while this module itself kills the host buffer.")

;;;; ---- The chrome view ---------------------------------------------------------

(defvar zettel-workspace--webhost-buffer nil
  "The host's buffer, held by identity: the one this module created.
A buffer that merely carries the host's name is not the host.")

(defun zettel-workspace-webhost-buffer ()
  "Return the live chrome view's buffer, or nil."
  (and (buffer-live-p zettel-workspace--webhost-buffer) zettel-workspace--webhost-buffer))

(defun zettel-workspace-webhost-xwidget ()
  "Return the chrome view's live xwidget, or nil when there is none.
The xwidget its buffer owns (`zettel-workspace--frontend-owned-widget'): a host
read through its display spec was lost when a slot's kill blanked that
spec, and was created again, the last one left alive (2026-12-15: 23
chrome views, each with its web content process)."
  (when-let ((buf (zettel-workspace-webhost-buffer)))
    (zettel-workspace--frontend-owned-widget buf)))

(defun zettel-workspace-webhost-origin (conn)
  "Return the host page's origin on CONN's daemon.
  http://host.localhost:<daemon port>
The host page is the webapp's own bundle, served by the daemon like a
workspace's page, at a host name of its own so its loads share no
connection budget with any workspace's page (frontend.el's page origin)."
  (let* ((address (and conn (zettel-workspace-connect-connection-address conn)))
         (port (and address (string-match ":\\([0-9]+\\)\\'" address)
                    (match-string 1 address))))
    (unless port
      (error "zettel: the web view host has no daemon address to load from (address=%S)" address))
    (format "http://host.localhost:%s" port)))

(defun zettel-workspace-webhost-url (conn)
  "Return the host page's URL on CONN's daemon.
  http://host.localhost:<daemon port>/?host=1"
  (concat (zettel-workspace-webhost-origin conn) "/?host=1"))

(defvar zettel-workspace--webhost-reload-generation 0
  "How many times this Emacs has reloaded the host since it created it.
THE HOST'S RELOAD GENERATION (zettel.v1.WebhostPage.reload_generation):
0 at the host='s creation, raised by every load of the host after it
=(`zettel-workspace--webhost-load').  The sidebar reloads with the host and
loads
at the same generation.  Each document reads it off its URL
=(`zettel-workspace-webhost-document-url') and states it on its page stream, so
the daemon can tell a host that has not reloaded yet from one that reloaded
and still runs another webapp.")

(defun zettel-workspace-webhost-document-url (url)
  "Return URL, a host or sidebar page URL, at the host\='s reload generation.
Every load of either document goes through here, so each document states
the generation it was loaded at."
  (format "%s&reload=%d" url zettel-workspace--webhost-reload-generation))

(defun zettel-workspace--webhost-load (xw)
  "Load the host XW at its URL again, one reload generation later."
  (setq zettel-workspace--webhost-reload-generation (1+ zettel-workspace--webhost-reload-generation))
  (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.load generation={generation}"
                    :generation zettel-workspace--webhost-reload-generation)
  (zettel-workspace--frontend-webview-navigate-widget xw (zettel-workspace-webhost-document-url zettel-workspace--webhost-url)))

(defun zettel-workspace-webhost-daemon-conn ()
  "Return the connection to the daemon the host and the sidebar belong on, or nil.
THE NEWEST DAEMON THE LINK KNOWS: the accepted successor during a
handover, else the live primary (`zettel-workspace-link-live').  The host and
the sidebar are daemon-wide, like the roster (roster.el), so they follow
the link and never a workspace\='s own connection.  Mid-handover the
workspaces are split across the daemon being left and its successor, and
the host used to follow whichever one\='s page reloaded last: on
2026-11-03 22:43:05 a page reloaded on the daemon being left pointed the
sidebar at a daemon that had exited 240ms before, and every stream it
held failed for four seconds.  Every load and move of the host and the
sidebar is decided here.  Nil only when no link stands."
  (or (zettel-workspace-link-successor) (zettel-workspace-link-live)))

(defun zettel-workspace--webhost-refuse-kill ()
  "Keep the host buffer alive against every kill but this module's own.
On `kill-buffer-query-functions' in the host buffer only: a perspective that
kills its buffers would otherwise take every workspace's page with it.
The refusal is by design, so it is recorded at info, never warn."
  (or zettel-workspace--webhost-killing
      (progn
        (zettel-workspace--info zettel-workspace--webhost-central
                          "elisp.webhost.kill-refused command={command}" :command (prin1-to-string this-command))
        nil)))

(defun zettel-workspace--webhost-on-load (event-type)
  "Replay the desired state when the host's EVENT-TYPE is `load-changed'.
At the load's finish the host's boot is read
(`zettel-workspace--webview-on-finish').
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
      (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.load-changed status={status} pages={pages} shown={shown}"
                        :status status :pages (hash-table-count zettel-workspace--webhost-pages) :shown zettel-workspace--webhost-shown)
      (zettel-workspace--webview-on-commit
       status zettel-workspace--webhost-url (zettel-workspace--webhost-current-uri)
       #'zettel-workspace--webhost-take-back
       (lambda ()
         ;; From here on every answer is the new document's.
         (setq zettel-workspace--webhost-predates-reload-pending nil)
         (zettel-workspace--webhost-replay)))
      (zettel-workspace--webview-on-finish
       status zettel-workspace--webhost-url (zettel-workspace--webhost-current-uri) (zettel-workspace-webhost-xwidget)
       "zettelHost" 'zettel-workspace--webhost-on-boot))))

(defun zettel-workspace--webview-on-commit (status own-url uri take-back replay)
  "Act on one load stage STATUS of a web view loaded at OWN-URL, now showing URI.
ONE REPLAY PER DOCUMENT, at `load-committed'
(`zettel-workspace--webhost-on-load'),
and never into the blank document WebKit commits ahead of the first load
(`zettel-workspace--webhost-blank-uri-p').  A committed URI off OWN-URL's origin
is an outward link that navigated the whole view, handed to TAKE-BACK;
anything else is the view's own page, which REPLAY hands its state.  Every
other stage does nothing."
  (when (and (equal status "load-committed") (not (zettel-workspace--webhost-blank-uri-p uri)))
    (if-let ((strayed (zettel-workspace--webview-strayed-uri own-url uri)))
        (funcall take-back strayed)
      (funcall replay))))

(defun zettel-workspace--webview-boot-script (global)
  "The script answering whether the page defining GLOBAL started, and its errors.
The errors are the page\='s earliest ones.
GLOBAL names the object the page hands Emacs once it has started
\(`zettelHost', `zettelSidebar').  `hooked' is false for a page from
a build before the error hook (webapp/index.html), which has kept none."
  (format (concat "JSON.stringify({started:!!window.%s,"
                  "hooked:Array.isArray(window.__zettelPageErrors),"
                  "errors:Array.isArray(window.__zettelPageErrors)?window.__zettelPageErrors:[]})")
          global))

(defun zettel-workspace--webview-on-finish (status own-url uri xw global callback)
  "Read the boot of the page XW finished loading at URI, when it is its own.
At STATUS `load-finished' of the view's own page (not WebKit's blank
document, not a site off OWN-URL's origin) the page is asked whether it
started, as GLOBAL says, and what it threw
(`zettel-workspace--webview-boot-script');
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
             (not (zettel-workspace--webhost-blank-uri-p uri))
             (not (zettel-workspace--webview-strayed-uri own-url uri)))
    (zettel-workspace--frontend-webview-execute-script-value xw (zettel-workspace--webview-boot-script global) callback)))

(defun zettel-workspace--webview-record-boot (scope view raw)
  "Record VIEW's RAW answer to `zettel-workspace--webview-boot-script' under SCOPE.
An error the page kept is an ERROR, naming every one: a page that threw
while booting is a defect.  Otherwise whether the page has started is
recorded at INFO: its code arrives by a dynamic import, which can settle
after the load, and its own records say how it went from there.  VIEW
names the web view in the record (`host', `sidebar')."
  (condition-case err
      (let* ((state (zettel-workspace-webhost-parse-answer raw))
             (errors (plist-get state :errors)))
        (if errors
            (zettel-workspace--error scope "elisp.webview.boot-errors view={view} started={started} errors={errors}"
                               :view view :started (plist-get state :started) :errors (prin1-to-string errors))
          (zettel-workspace--info scope "elisp.webview.boot-state view={view} started={started} hooked={hooked}"
                            :view view :started (plist-get state :started) :hooked (plist-get state :hooked))))
    (error
     (zettel-workspace--error scope "elisp.webview.boot-unreadable view={view} raw={raw} error={error}" :view view :raw (prin1-to-string raw) :error (prin1-to-string err)))))

(defun zettel-workspace--webhost-on-boot (raw)
  "Record the host's RAW boot answer (`zettel-workspace--webview-record-boot').
Called BY SYMBOL from the read channel
\(`zettel-workspace--frontend-webview-read-script')."
  (zettel-workspace--webview-record-boot zettel-workspace--webhost-central "host" raw))

(defun zettel-workspace--webhost-blank-uri-p (uri)
  "Return non-nil when URI is the blank document a web view holds before a load.
WebKit commits `about:blank' ahead of the host's first navigation (and the
host's page is not that document), so the commit is neither an outward link
to take the host back from -- the take-back's own navigation replaced the
page load still in flight, and the host's page never attached (2026-10-29,
`TestEmacsTabsRehydrateFromTheRosterOnConnect') -- nor a document to replay
into.  The host's own page commits after it."
  (equal uri "about:blank"))

(defun zettel-workspace--webhost-current-uri ()
  "Return the URI the host's main frame shows, or nil when there is no host."
  (when-let ((xw (zettel-workspace-webhost-xwidget)))
    (xwidget-webkit-uri xw)))

(defun zettel-workspace--webview-strayed-uri (own-url uri)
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

(defun zettel-workspace--webhost-strayed-uri (uri)
  "Return URI when the host committed it outside its own origin, else nil.
The host only ever loads its own page (`zettel-workspace--webhost-url')."
  (zettel-workspace--webview-strayed-uri zettel-workspace--webhost-url uri))

(defun zettel-workspace--webhost-take-back (uri)
  "Navigate the host, which strayed to URI, back to its own page.
AN OUTWARD LINK NEVER OPENS IN THE WEBVIEW (owner ruling, 2026-10-26 -- an
intentional feature, do not change): every http(s) link opens in the Chrome
profile the workspace's login signs in as, through the daemon's OpenExternal
(webapp/src/link.ts).  A navigation that still reaches the host replaced
every workspace's page with the site (2026-10-26, 17:06), so it is taken back
at once and recorded at ERROR: the page that let the link through has a
defect to fix, and the link itself was not opened."
  (zettel-workspace--error zettel-workspace--webhost-central
                     "elisp.webhost.navigated-away uri={uri}: an outward link escaped the page's routing; the host is taken back and the link was not opened"
                     :uri uri)
  (zettel-workspace--webhost-load (zettel-workspace-webhost-xwidget)))

(defun zettel-workspace--webhost-callback (xwidget event-type)
  "The chrome view XWIDGET's `callback': its prior handler, then its own.
A `load-changed' replays its state; a `script-message' is the chrome view
speaking (`zettel-workspace--webhost-on-chrome-message').
INSTALLED BY NAME, never as a closure.  The xwidget keeps its callback for
the session, so a closure installed on it is code a hot reload cannot
reach: a closure calling `zettel-workspace--webhost-on-load' with one argument
broke when that function took two, and one calling it with two broke when
it went back to one, every load signalling \"Wrong number of arguments\"
and replaying nothing (2026-10-17).  By name, the host runs whatever this
module's current definitions are, and the prior handler rides the xwidget's
`zettel-workspace-prior-callback' property."
  (zettel-workspace--webview-call-prior xwidget event-type)
  (if (eq event-type 'script-message)
      (zettel-workspace--webhost-on-chrome-message (nth 3 last-input-event))
    (zettel-workspace--webhost-on-load event-type)))

(defun zettel-workspace--webhost-script-message (raw view)
  "RAW, a script message VIEW posted, as a plist; nil when it is not ours.
VIEW names the posting web view in the records (\"chrome\", or a page's
workspace id).  The one reader of every view's script messages: one that is
not JSON is recorded at ERROR, and one on no channel of the page protocol
\(webapp/src/host/protocol.ts) at WARN."
  (let ((parsed (condition-case err
                     (if (stringp raw)
                         (zettel-workspace-webhost-parse-answer raw)
                       (error "a script message must be a string, got %S" raw))
                   (error
                    (zettel-workspace--error zettel-workspace--webhost-central
                                       "elisp.webhost.script-message-unreadable view={view} raw={raw} error={error}"
                                       :view view :raw (prin1-to-string raw) :error (prin1-to-string err))
                    nil))))
    (cond
     ((null parsed) nil)
     ((equal (plist-get parsed :channel) zettel-workspace--webhost-channel) parsed)
     (t
      (zettel-workspace--warn zettel-workspace--webhost-central
                        "elisp.webhost.script-message-off-channel view={view} raw={raw}"
                        :view view :raw raw)
      nil))))

(defun zettel-workspace--webhost-on-chrome-message (raw)
  "Take RAW, a message the chrome view posted (webapp/src/host/host.ts).
`pressed': the reader pressed it, a click outside every page, which every
page is told (`webhostPressed', webapp/src/webhost-pressed.ts).
`selection': what it holds selected, mirrored for the copy keys."
  (when-let ((told (zettel-workspace--webhost-script-message raw "chrome")))
    (pcase (plist-get told :kind)
      ("pressed"
       (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message "webhostPressed")))
      ("selection"
       (setq zettel-workspace--webhost-chrome-selection
             (list :text (plist-get told :text) :focused (plist-get told :focused))))
      (kind
       (zettel-workspace--info zettel-workspace--webhost-central
                         "elisp.webhost.chrome-message-unknown kind={kind}" :kind kind)))))

(defun zettel-workspace--webview-call-prior (xwidget event-type)
  "Hand EVENT-TYPE to the handler XWIDGET had before Emacs's own wrapped it.
Every one of Emacs's web views wraps its xwidget's `callback' by name
\(`zettel-workspace--webview-watch-load'), keeping the prior handler on the
xwidget's `zettel-workspace-prior-callback' property; the webkit machinery still
gets every event through it."
  (let ((prior (xwidget-get xwidget 'zettel-workspace-prior-callback)))
    (when (functionp prior) (funcall prior xwidget event-type))))

(defun zettel-workspace--webview-watch-load (xw callback)
  "Make XW's events reach CALLBACK, a symbol, keeping its own handler.
The xwidget event handler calls the widget's `callback' property, so the
existing one is WRAPPED rather than replaced: it is kept on
`zettel-workspace-prior-callback' for CALLBACK to hand on
(`zettel-workspace--webview-call-prior').  CALLBACK is installed BY NAME, never
as
a closure, so a hot reload reaches it (`zettel-workspace--webhost-callback')."
  (xwidget-put xw 'zettel-workspace-prior-callback (xwidget-get xw 'callback))
  (xwidget-put xw 'callback callback))

(defun zettel-workspace--webhost-watch-load (xw)
  "Make XW replay the desired state on every load, keeping its own handler.
The xwidget event handler calls the widget's `callback' property, so the
existing one is WRAPPED rather than replaced: the webkit machinery still gets
every event it needs.  The wrapper is `zettel-workspace--webhost-callback', by
name (see that function)."
  (zettel-workspace--webview-watch-load xw 'zettel-workspace--webhost-callback))

(defun zettel-workspace--webhost-rewatch ()
  "Put the live host's callback back on `zettel-workspace--webhost-callback'.
Run each time this file loads, so a hot reload heals a host that an
earlier build wrapped in a closure (see `zettel-workspace--webhost-callback'). 
That
closure held the creator's handler, `xwidget-webkit-callback' (the host is
created with no handler of its own, `zettel-workspace-webhost-ensure'), so that
handler is the prior one again."
  (when-let ((xw (zettel-workspace-webhost-xwidget)))
    (let ((installed (xwidget-get xw 'callback)))
      (unless (eq installed 'zettel-workspace--webhost-callback)
        (xwidget-put xw 'zettel-workspace-prior-callback 'xwidget-webkit-callback)
        (xwidget-put xw 'callback 'zettel-workspace--webhost-callback)
        (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.rewatched replaced={replaced}"
                          :replaced (if (symbolp installed) installed (type-of installed)))))))

(defun zettel-workspace-webhost-ensure ()
  "Return the chrome view's live xwidget, creating it if needed.
It is created on the daemon it belongs on
(`zettel-workspace-webhost-daemon-conn'),
once, and lives for the session.  No window is touched: its buffer is never
displayed itself; a workspace slot displays it while the workspace has no
page drawn (`zettel-workspace-webhost-slot-xwidget')."
  (or (zettel-workspace-webhost-xwidget)
      (let* ((url (zettel-workspace-webhost-url (zettel-workspace-webhost-daemon-conn)))
             (buf (progn
                    ;; A NEW HOST STARTS AT GENERATION 0.
                    (setq zettel-workspace--webhost-reload-generation 0)
                    (zettel-workspace--webview-make-hidden
                     (zettel-workspace-webhost-document-url url)
                     zettel-workspace-webhost-buffer-name #'zettel-workspace--webhost-refuse-kill
                     (lambda (buf)
                       (let ((zettel-workspace--webhost-killing t))
                         (zettel-workspace--frontend-kill-webview buf)))
                     "the webhost's chrome view")))
             (xw (zettel-workspace--frontend-owned-widget buf)))
        (setq zettel-workspace--webhost-buffer buf
              zettel-workspace--webhost-url url)
        (zettel-workspace--webhost-watch-load xw)
        (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.created url={url}" :url url)
        xw)))

(defun zettel-workspace--webview-make-hidden (url name refuse-kill kill what)
  "Create a hidden web view buffer NAME at URL, guarded by REFUSE-KILL.
The shape every one of Emacs's own web views shares (the host, and the
sidebar, sidebar-view.el): no window is touched, the buffer has no header or
mode line and no fringes (dividers.el), and REFUSE-KILL stands on its
`kill-buffer-query-functions'.
A buffer created without a live xwidget is killed through KILL, a function
of the buffer, and signals an error naming WHAT.  Returns the buffer."
  (let ((buf (save-window-excursion (zettel-workspace--frontend-make-webview-buffer url))))
    (with-current-buffer buf
      (setq-local xwidget-webkit-buffer-name-format name)
      (setq-local header-line-format nil)
      (setq-local mode-line-format nil)
      (rename-buffer name t)
      (add-hook 'kill-buffer-query-functions refuse-kill nil t))
    (zettel-workspace-dividers-fix-fringes buf 0)
    (unless (zettel-workspace--frontend-owned-widget buf)
      (funcall kill buf)
      (error "zettel: %s was created without a live xwidget" what))
    buf))

(defun zettel-workspace-webhost-kill ()
  "Kill the chrome view, every page view, and the sidebar."
  (let (ids)
    (maphash (lambda (id _view) (push id ids)) zettel-workspace--webhost-views)
    (dolist (id ids) (zettel-workspace--webhost-drop-views id "killed")))
  (when-let ((buf (zettel-workspace-webhost-buffer)))
    (let ((zettel-workspace--webhost-killing t))
      (zettel-workspace--frontend-kill-webview buf))
    (setq zettel-workspace--webhost-buffer nil
          zettel-workspace--webhost-url nil)
    (zettel-workspace-sidebar-view-kill)
    (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.killed")))

;;;; ---- Calls -----------------------------------------------------------------

(defun zettel-workspace--webview-script (global pending method args)
  "The script calling METHOD with ARGS on the page object at window.GLOBAL.
Each of Emacs's own web views hands Emacs one such object (the host's
`zettelHost', the sidebar's `zettelSidebar').  A call made before the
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

(defun zettel-workspace--webhost-script (method &rest args)
  "The script calling the host's METHOD with ARGS, queued until the host starts.
See `zettel-workspace--webview-script'; an unknown call is handled by
`zettel-workspace--webhost-answered'."
  (zettel-workspace--webview-script "zettelHost" "__zettelHostPending" method args))

(defun zettel-workspace--webhost-predates-call (op)
  "The host has no OP: it was loaded from a build older than this elisp.
EMACS AND THE HOST SPEAK ONE PROTOCOL.  A host that predates a call Emacs
makes is reloaded on the daemon it belongs on
\(`zettel-workspace-webhost-daemon-conn'), never on the daemon a handover is
leaving.  One that still lacks the call after that reload is a daemon
serving an older webapp than this elisp, an ERROR no reload heals."
  (let* ((conn (zettel-workspace-webhost-daemon-conn))
         (url (and conn (zettel-workspace-webhost-url conn))))
    (cond
     (zettel-workspace--webhost-predates-reload-pending
      (zettel-workspace--info zettel-workspace--webhost-central
                        "elisp.webhost.predates-call op={op} action=none reason=reload-pending" :op op))
     ((null conn)
      (zettel-workspace--warn zettel-workspace--webhost-central
                        "elisp.webhost.predates-call op={op} action=none reason=no-link" :op op))
     ((equal url zettel-workspace--webhost-reloaded-for-call)
      (zettel-workspace--error zettel-workspace--webhost-central
                         "elisp.webhost.predates-call op={op} action=none reason=served-webapp-predates-elisp url={url}"
                         :op op :url url))
     (t
      (setq zettel-workspace--webhost-reloaded-for-call url
            zettel-workspace--webhost-predates-reload-pending t)
      (zettel-workspace--info zettel-workspace--webhost-central
                        "elisp.webhost.predates-call op={op} action=reload url={url}" :op op :url url)
      (zettel-workspace-webhost-reload)))))

(defun zettel-workspace--webhost-ws-of (id)
  "The workspace whose ref id is ID, or nil when none is known by it."
  (and (fboundp 'zettel-workspace--ws-by-ref-id) (zettel-workspace--ws-by-ref-id id)))

(defun zettel-workspace--webhost-answer-ws (answer)
  "The log scope for ANSWER: the workspace it names, or the central scope."
  (let ((id (plist-get answer :id)))
    (or (and (stringp id) (zettel-workspace--webhost-ws-of id))
        zettel-workspace--webhost-central)))

(defun zettel-workspace--webhost-record-note (scope op note)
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
        (zettel-workspace--log-at level scope "elisp.webhost.note op={op} note={note}"
                            :op op :note (if (stringp note) note (plist-get note :text)))
      (zettel-workspace--error scope "elisp.webhost.note-unknown-level op={op} note={note}"
                         :op op :note (prin1-to-string note)))))

(defun zettel-workspace-webhost-parse-answer (raw)
  "The host\='s RAW answer to a call or a read, as a plist.
JSON null and false read as nil, arrays as lists.  Signals when RAW is not
JSON; every reader of a host answer parses it here."
  (json-parse-string raw :object-type 'plist :array-type 'list
                     :null-object nil :false-object nil))

(defun zettel-workspace--webview-answered (raw prefix scope-of central predates)
  "Record RAW, one of Emacs's web views' answers to a call, and its notes.
The one shape every view's answer takes (webapp/src/host/answers.ts): the
call, its outcome and its notes are recorded under the scope SCOPE-OF answers
for the parsed answer, as PREFIX.answer; a view that lacks the call
\(`unknown-call') is handed to PREDATES with the call's name; an answer that
cannot be read is recorded at ERROR under CENTRAL as PREFIX.answer-unreadable."
  (condition-case err
      (let* ((answer (zettel-workspace-webhost-parse-answer raw))
             (scope (funcall scope-of answer))
             (op (plist-get answer :op)))
        (zettel-workspace--log scope "{prefix}.answer op={op} id={id} outcome={outcome}"
                         :prefix prefix :op op :id (plist-get answer :id) :outcome (plist-get answer :outcome))
        (when (equal (plist-get answer :outcome) "unknown-call")
          (funcall predates op))
        (dolist (note (plist-get answer :notes))
          (zettel-workspace--webhost-record-note scope op note)))
    (error
     (zettel-workspace--error central "{prefix}.answer-unreadable raw={raw} error={error}" :prefix prefix :raw (prin1-to-string raw) :error (prin1-to-string err)))))

(defun zettel-workspace--webhost-answered (raw)
  "Record the host's RAW answer to a call, and every note it carries.
The xwidget `javascript-callback' handler calls this BY SYMBOL: see
`zettel-workspace--frontend-webview-read-script' for why a closure would crash."
  (zettel-workspace--webview-answered raw "elisp.webhost" #'zettel-workspace--webhost-answer-ws
                                zettel-workspace--webhost-central #'zettel-workspace--webhost-predates-call))

(defun zettel-workspace--webhost-call (method &rest args)
  "Call the host's METHOD with ARGS; non-nil when the call was sent.
A call with no host to send it to sends nothing: the desired state it served
is recorded by the caller and replayed when the host loads."
  (if-let ((xw (zettel-workspace-webhost-xwidget)))
      (progn
        (zettel-workspace--frontend-webview-execute-script-value
         xw (apply #'zettel-workspace--webhost-script method args) 'zettel-workspace--webhost-answered)
        t)
    (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.call-skipped method={method} reason=no-host" :method method)
    nil))

;;;; ---- Page views ------------------------------------------------------------
;;
;; ONE XWIDGET PER LOADED PAGE.  Each held page (`zettel-workspace--webhost-pages')
;; that is not deferred has a view: a hidden buffer of its own holding the
;; page's xwidget at its URL, in a WebKit web content process of its own.
;; The workspace's slot displays that xwidget once the page has drawn
;; (`zettel-workspace-webhost-slot-xwidget'), so a switch is a window showing
;; another buffer, and the page it shows is already live and drawn.

(cl-defstruct (zettel-workspace-webhost-view
               (:constructor zettel-workspace-webhost--view-create)
               (:copier nil))
  "One workspace page's web view, and what Emacs mirrors of it."
  id url buffer
  ;; The page said hello since its last load, so a message to it is heard.
  hello
  ;; What the page reported drawn (\"page\", \"refused\"), or nil.
  drawn
  ;; Whether its slot may display it: it drew, or its first-draw bound passed.
  ready
  ;; The timer bounding its first draw, or a replacement's draw.
  timer
  ;; The facts it pushed, which Emacs reads back (the copy keys).
  (selection-text "") selection-focused highlight editing
  ;; Its web content process's pid, as last read and reported.
  pid
  ;; What its next hello's presence carries, then forgets.
  pending-switch pending-reload pending-downtime)

(defvar zettel-workspace--webhost-views (make-hash-table :test #'equal)
  "Workspace id -> its page's view (`zettel-workspace-webhost-view').")

(defvar zettel-workspace--webhost-incoming (make-hash-table :test #'equal)
  "Workspace id -> the view replacing its shown page, until it draws.
THE SHOWN PAGE STAYS ON SCREEN UNTIL ITS REPLACEMENT HAS DRAWN.  A page
re-pointed while it is shown (a handover moving its workspace to the
successor) loads in a view of its own, and the two change places when the
replacement says it has drawn, so the person looking at the page never
sees it blank.  The bound is
`zettel-workspace-webhost-replacement-bound-seconds'.")

(defconst zettel-workspace-webhost-first-draw-bound-seconds 10
  "How long a new page view may take to say it has drawn before its slot
shows it as it is.  Until it draws, its slot shows the chrome view, which
paints the background every page shares, so a page still booting never
flashes WebKit's white sheet; a page that never says so is recorded at
WARN and shown.  The bound is the one the host held a page loading in turn
to (`IN_TURN_BOUND_MS', 10s): a page boot to its conversation drawn.")

(defconst zettel-workspace-webhost-replacement-bound-seconds 30
  "How long a shown page's replacement may take to say it has drawn before
it is shown as it is.  A replacement is a handover's re-pointed page, so it
draws only once the successor has adopted its workspace: the adoption from
each reattach to its adopt took p90 3.5 to 11.1s over the twelve handovers
of 2026-11-14 and 2026-11-15, the worst 13.6s, and the draw after it 1.0s
\(2026-11-16 01:20).  30s is a little over twice the worst adoption and
its draw.")

(defconst zettel-workspace--webhost-page-view-loads
  '(zettel-workspace--webhost-make-view zettel-workspace--webhost-reload-view zettel-workspace--webhost-take-page-back)
  "The functions that load a page view, each at its workspace's own URL.
A page URL carries no reload generation, which only the chrome view's and
the sidebar's documents state (`zettel-workspace-webhost-document-url').")

(defconst zettel-workspace--webhost-page-buffer-prefix " *agent-page-"
  "What every page view buffer's name starts with.")

(defun zettel-workspace--webhost-page-buffer-name (id)
  "The hidden buffer page ID's view lives in."
  (format "%s%s*" zettel-workspace--webhost-page-buffer-prefix id))

(defun zettel-workspace--webhost-page-buffer-id (buf)
  "The page id page view buffer BUF is named for.
A name `rename-buffer' made unique keeps the id before its suffix."
  (let ((name (buffer-name buf)))
    (unless (string-match (concat "\\`" (regexp-quote zettel-workspace--webhost-page-buffer-prefix)
                                  "\\([^*]+\\)\\*")
                          name)
      (error "Zettel webhost: %s is not a page view buffer" name))
    (match-string 1 name)))

(defun zettel-workspace--webhost-refuse-page-kill ()
  "Keep a page view's buffer alive against every kill but this module's own.
A perspective that kills its buffers would otherwise end a page Emacs holds."
  (or zettel-workspace--webhost-killing
      (progn
        (zettel-workspace--info zettel-workspace--webhost-central
                          "elisp.webhost.page-kill-refused buffer={buffer} command={command}"
                          :buffer (buffer-name) :command (prin1-to-string this-command))
        nil)))

(defun zettel-workspace--webhost-view-xwidget (view)
  "VIEW's live xwidget, or nil when its buffer holds none."
  (let ((buf (zettel-workspace-webhost-view-buffer view)))
    (and (buffer-live-p buf) (zettel-workspace--frontend-owned-widget buf))))

(defun zettel-workspace--webhost-anchor-window ()
  "The window a page view is attached to while hidden.
The selected frame's window showing a workspace slot, the feed's, when one
stands; otherwise the frame's first window.  Any live window keeps the view
live: it is the frame's view hierarchy WebKit reads."
  (or (seq-find (lambda (window)
                  (buffer-local-value 'zettel-workspace-frontend-webview-mode (window-buffer window)))
                (window-list nil 'no-minibuf))
      (frame-first-window)))

(defun zettel-workspace--webhost-attach (view)
  "Attach VIEW's xwidget, hidden, when it is in no window, so WebKit runs it.
A view drawn once stays in its window while hidden, and a deleted window
takes its views with it; so this runs at a view's creation and on every
window change (`zettel-workspace--webhost-reattach-pages').  Non-nil when it
attached."
  (when-let ((xw (zettel-workspace--webhost-view-xwidget view)))
    ;; A VIEW IN A DELETED WINDOW IS GONE, and is deleted before the attach.
    ;; Left standing, Emacs refused the attach ("XWIDGET is shown in another
    ;; window"), the error ended `window-configuration-change-hook' before
    ;; `xwidget-delete-zombies' ran, and the dead window's views stayed drawn
    ;; over whatever replaced it (2026-12-19 on: `SPC .' from a workspace
    ;; hid the sidebar window the hidden pages were attached to).
    (let ((deleted (zettel-workspace--frontend-delete-dead-views xw)))
      (when (> deleted 0)
        (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.dead-views-deleted id={id} deleted={deleted}"
                         :id (zettel-workspace-webhost-view-id view) :deleted deleted)))
    (unless (zettel-workspace--frontend-widget-view-window xw)
      (let ((window (zettel-workspace--webhost-anchor-window)))
        (zettel-workspace--frontend-attach-hidden xw window)
        (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.page-attached id={id} window={window}"
                         :id (zettel-workspace-webhost-view-id view) :window (prin1-to-string window))
        t))))

(defun zettel-workspace--webhost-reattach-pages (&rest _)
  "Attach every page view that a window change left in no window.
On `window-configuration-change-hook': a window deleted (a layout change, a
perspective switch) deletes the views in it, and a page in no window is
frozen by WebKit until it is attached again.

THIS RUNS INSIDE WHOEVER CHANGED THE WINDOWS, so an error from one view's
attach must never escape: it would abort that caller (2026-12-21: pygn-mode's
board popup split a window, a nested redisplay made the view lookup transiently
nil, and `xwidget-webkit-attach-hidden' signaled \"shown in another window\",
killing the caller's buffer).  Each failure is recorded at ERROR with the view
and the anchor window, and the next window change attaches the view again."
  (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming))
    (maphash (lambda (id view)
               (condition-case err
                   (zettel-workspace--webhost-attach view)
                 (error
                  (zettel-workspace--error zettel-workspace--webhost-central
                                     "elisp.webhost.reattach-failed id={id} window={window} error={error}: the page view stays unattached until the next window change"
                                     :id id
                                     :window (prin1-to-string (zettel-workspace--webhost-anchor-window))
                                     :error (error-message-string err)))))
             table)))

(add-hook 'window-configuration-change-hook #'zettel-workspace--webhost-reattach-pages)

(defun zettel-workspace--webhost-make-view (id url)
  "Create, attach and size a view of page ID at URL, and answer it.
The view is NOT recorded in any table; the caller places it."
  (let* ((buf (zettel-workspace--webview-make-hidden
               url (zettel-workspace--webhost-page-buffer-name id)
               #'zettel-workspace--webhost-refuse-page-kill
               (lambda (buf)
                 (let ((zettel-workspace--webhost-killing t))
                   (zettel-workspace--frontend-kill-webview buf)))
               (format "workspace page %s" id)))
         (view (zettel-workspace-webhost--view-create :id id :url url :buffer buf))
         (xw (zettel-workspace--webhost-view-xwidget view))
         (window (zettel-workspace--webhost-anchor-window)))
    (zettel-workspace--webview-watch-load xw 'zettel-workspace--webhost-page-callback)
    ;; A NEW VIEW TAKES THE FEED WINDOW'S SIZE, not the size of whatever
    ;; window was selected when it was made, so it lays out once.
    (apply #'zettel-workspace--frontend-resize-widget xw (zettel-workspace--frontend-window-body-size window))
    (zettel-workspace--webhost-attach view)
    (zettel-workspace--info (zettel-workspace--webhost-answer-ws (list :id id))
                      "elisp.webhost.page-view-created id={id} url={url}" :id id :url url)
    view))

(defun zettel-workspace--webhost-kill-view (view why)
  "End VIEW: its timer, its buffer, and so its page and its process.
WHY names the end in the record."
  (when-let ((timer (zettel-workspace-webhost-view-timer view)))
    (cancel-timer timer))
  (let ((buf (zettel-workspace-webhost-view-buffer view)))
    (unless (let ((zettel-workspace--webhost-killing t))
              (zettel-workspace--frontend-kill-webview buf))
      ;; A KILL THAT LEAVES THE BUFFER ALIVE LEAKS ITS PROCESS: it is
      ;; recorded and signalled, and the caller still holds the view.
      (zettel-workspace--error (zettel-workspace--webhost-answer-ws (list :id (zettel-workspace-webhost-view-id view)))
                         "elisp.webhost.page-view-kill-failed id={id} why={why} buffer={buffer}"
                         :id (zettel-workspace-webhost-view-id view) :why why
                         :buffer (buffer-name buf))
      (error "Zettel webhost: page view %s outlived its kill (%s)"
             (zettel-workspace-webhost-view-id view) why)))
  ;; THE KILL POINTED EVERY SLOT THAT DISPLAYED THE VIEW at what outlives
  ;; it, in the same command (`zettel-workspace--frontend-release-slots').
  (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.page-view-ended id={id} why={why}"
                   :id (zettel-workspace-webhost-view-id view) :why why))

(defun zettel-workspace--webhost-arm-first-draw (view)
  "Bound VIEW's first draw: its slot shows it once it draws, or at the bound."
  (setf (zettel-workspace-webhost-view-timer view)
        (run-at-time zettel-workspace-webhost-first-draw-bound-seconds nil
                     #'zettel-workspace--webhost-first-draw-overdue view)))

(defun zettel-workspace--webhost-first-draw-overdue (view)
  "VIEW did not draw within its bound: its slot shows it as it is."
  (setf (zettel-workspace-webhost-view-timer view) nil)
  (unless (zettel-workspace-webhost-view-ready view)
    (zettel-workspace--warn zettel-workspace--webhost-central
                      "elisp.webhost.page-draw-overdue id={id} bound_s={bound}: the page did not say it had drawn; its slot shows it as it is"
                      :id (zettel-workspace-webhost-view-id view) :bound zettel-workspace-webhost-first-draw-bound-seconds)
    (zettel-workspace--webhost-set-ready view)))

(defun zettel-workspace--webhost-set-ready (view)
  "Let VIEW's slot display it, and display it there."
  (setf (zettel-workspace-webhost-view-ready view) t)
  (zettel-workspace--webhost-refresh-slot (zettel-workspace-webhost-view-id view)))

(defun zettel-workspace--webhost-create-view (id url pending)
  "Make page ID's view at URL its view, handing it PENDING, and answer it.
PENDING is (:switch MS :reload MS :downtime MS), what its first hello's
presence carries."
  (let ((view (zettel-workspace--webhost-make-view id url)))
    (setf (zettel-workspace-webhost-view-pending-switch view) (plist-get pending :switch)
          (zettel-workspace-webhost-view-pending-reload view) (plist-get pending :reload)
          (zettel-workspace-webhost-view-pending-downtime view) (plist-get pending :downtime))
    (puthash id view zettel-workspace--webhost-views)
    (zettel-workspace--webhost-arm-first-draw view)
    (zettel-workspace--webhost-refresh-slot id)
    view))

(defun zettel-workspace--webhost-drop-views (id why)
  "End page ID's view and any replacement, forgetting each once it is dead.
A view is forgotten only after its kill: a kill that fails signals, and the
view stays held rather than leaking an untracked buffer and process."
  (when-let ((incoming (gethash id zettel-workspace--webhost-incoming)))
    (zettel-workspace--webhost-kill-view incoming why)
    (remhash id zettel-workspace--webhost-incoming))
  (when-let ((view (gethash id zettel-workspace--webhost-views)))
    (zettel-workspace--webhost-kill-view view why)
    (remhash id zettel-workspace--webhost-views)))

(defun zettel-workspace--webhost-view-of-xwidget (xw)
  "The view, current or replacing, whose xwidget is XW, or nil."
  (catch 'found
    (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming))
      (maphash (lambda (_id view)
                 (when (eq (zettel-workspace--webhost-view-xwidget view) xw)
                   (throw 'found view)))
               table))
    nil))

;;;; ---- Slots -------------------------------------------------------------------

(defun zettel-workspace--webhost-ready-page-xwidget (ws)
  "The live xwidget of WS's page once it has drawn, or nil."
  (let* ((id (zettel-workspace--webhost-id ws))
         (view (and id (gethash id zettel-workspace--webhost-views))))
    (and view (zettel-workspace-webhost-view-ready view) (zettel-workspace--webhost-view-xwidget view))))

(defun zettel-workspace-webhost-slot-xwidget (ws)
  "The xwidget WS's slot displays: its page once ready, else the chrome view.
A page not yet drawn, or none at all, is the chrome view's place: it draws
the background every page shares, a held-back page's load button, and a
gate standing on a workspace with no page (webapp/src/host/host.ts).  The
chrome view is created when it is first needed."
  (or (zettel-workspace--webhost-ready-page-xwidget ws)
      (zettel-workspace-webhost-ensure)))

(defun zettel-workspace-webhost-slot-successor (ws dying)
  "What WS's slot displays once the xwidget DYING is gone, or nil for nothing.
The choice `zettel-workspace-webhost-slot-xwidget' makes, less DYING, and
creating nothing: the chrome view dying is the host going down
\(`zettel-workspace-webhost-kill'), which must not raise a new one."
  (seq-find (lambda (xw) (and xw (not (eq xw dying))))
            (list (zettel-workspace--webhost-ready-page-xwidget ws)
                  (zettel-workspace-webhost-xwidget))))

(defun zettel-workspace--webhost-point-slot (ws)
  "Make WS's slot display what it should now, when it stands."
  (when-let* ((buf (zettel-workspace--ws-get ws :frontend-buffer))
              ((buffer-live-p buf)))
    (when (zettel-workspace--frontend-slot-display buf (zettel-workspace-webhost-slot-xwidget ws))
      (zettel-workspace--log ws "elisp.webhost.slot-displays ws={ws} what={what}"
                       :ws ws :what (if (zettel-workspace-webhost-page-ready-p ws) "page" "chrome")))))

(defun zettel-workspace--webhost-refresh-slot (id)
  "Make page ID's workspace's slot display what it should now, when it stands."
  (when-let ((ws (zettel-workspace--webhost-ws-of id)))
    (zettel-workspace--webhost-point-slot ws)))

(defun zettel-workspace-webhost-page-ready-p (ws)
  "Non-nil when WS's slot displays WS's own page."
  (let* ((id (zettel-workspace--webhost-id ws))
         (view (and id (gethash id zettel-workspace--webhost-views))))
    (and view (zettel-workspace-webhost-view-ready view) t)))

;;;; ---- Speaking to a page ------------------------------------------------------

(defun zettel-workspace--webhost-message (kind &rest fields)
  "A page message of KIND with FIELDS, a plist, as the alist JSON encodes."
  (let (out)
    (while fields
      (push (cons (intern (substring (symbol-name (pop fields)) 1)) (pop fields)) out))
    (cons (cons 'channel zettel-workspace--webhost-channel) (cons (cons 'kind kind) (nreverse out)))))

(defun zettel-workspace--webhost-page-answered (raw)
  "Record a page's RAW answer to a message, and every note it carries.
Called BY SYMBOL from the read channel
\(`zettel-workspace--frontend-webview-read-script')."
  (zettel-workspace--webview-answered raw "elisp.webhost.page" #'zettel-workspace--webhost-answer-ws
                                zettel-workspace--webhost-central #'ignore))

(defun zettel-workspace--webhost-post (view message)
  "Hand VIEW's page MESSAGE (`zettel-workspace--webhost-message'); non-nil when
sent.
A message Emacs sends before the page connected is queued on the page and
run when it does (webapp/src/host/embed.ts)."
  (if-let ((xw (zettel-workspace--webhost-view-xwidget view)))
      (progn
        (zettel-workspace--frontend-webview-execute-script-value
         xw (zettel-workspace--webview-script "zettelPage" "__zettelPagePending" "post" (list message))
         'zettel-workspace--webhost-page-answered)
        t)
    (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.post-skipped id={id} kind={kind} reason=no-view"
                     :id (zettel-workspace-webhost-view-id view) :kind (alist-get 'kind message))
    nil))

(defun zettel-workspace--webhost-post-id (id message)
  "Hand page ID MESSAGE, and its replacement too; non-nil when its view stood.
A replacement comes on screen holding everything the page it replaces was told."
  (when-let ((incoming (gethash id zettel-workspace--webhost-incoming)))
    (zettel-workspace--webhost-post incoming message))
  (when-let ((view (gethash id zettel-workspace--webhost-views)))
    (zettel-workspace--webhost-post view message)))

(defun zettel-workspace--webhost-broadcast (message)
  "Hand every page view MESSAGE."
  (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming))
    (maphash (lambda (_id view) (zettel-workspace--webhost-post view message)) table)))

(defun zettel-workspace--webhost-presence (shown &optional switch reload downtime)
  "A page's presence message: SHOWN, and the instants it carries."
  (apply #'zettel-workspace--webhost-message "presence"
         :shown (if shown t :json-false)
         (append (and switch (list :switchStartedAtMs switch))
                 (and reload (list :reloadStartedAtMs reload))
                 (and downtime (list :downtimeStartedAtMs downtime)))))

(defun zettel-workspace--webhost-send-state (view)
  "Hand VIEW's page, which just said hello, everything it should know.
THE INSTANTS RIDE ONCE: the switch that showed it, the reload that loaded
it and the daemon change before it are forgotten once handed."
  (let* ((id (zettel-workspace-webhost-view-id view))
         (shown (equal id zettel-workspace--webhost-shown)))
    (zettel-workspace--webhost-post
     view (zettel-workspace--webhost-presence
           shown
           (and shown (zettel-workspace-webhost-view-pending-switch view))
           (zettel-workspace-webhost-view-pending-reload view)
           (zettel-workspace-webhost-view-pending-downtime view)))
    (setf (zettel-workspace-webhost-view-pending-switch view) nil
          (zettel-workspace-webhost-view-pending-reload view) nil
          (zettel-workspace-webhost-view-pending-downtime view) nil)
    (when (and zettel-workspace--webhost-log-level
               (> (cdr zettel-workspace--webhost-log-level) (zettel-workspace--now-unix-ms)))
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-message
                                      "logLevel" :level (symbol-name (car zettel-workspace--webhost-log-level))
                                      :untilMs (cdr zettel-workspace--webhost-log-level))))
    (when-let ((entries (gethash id zettel-workspace--webhost-held-ingress)))
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-message "heldIngress" :entries entries)))
    (when (zettel-workspace-persistent-wifi-quiet-p)
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-message "quiet" :quiet t)))
    (when zettel-workspace--webhost-gate-height
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-message
                                      "gateDock" :pixels zettel-workspace--webhost-gate-height)))
    (when (gethash id zettel-workspace--webhost-gates-admitted)
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-gate-admitted-message t)))
    (unless (zerop zettel-workspace--webhost-sidebar-offset)
      (zettel-workspace--webhost-post view (zettel-workspace--webhost-message
                                      "sidebarOffset" :pixels zettel-workspace--webhost-sidebar-offset)))))

;;;; ---- Hearing a page ----------------------------------------------------------

(defun zettel-workspace--webhost-page-callback (xwidget event-type)
  "A page view XWIDGET's `callback': its prior handler, then the page's own.
INSTALLED BY NAME, never as a closure (see
`zettel-workspace--webhost-callback').
A `script-message' is the page speaking (webapp/src/host/embed.ts); a
`load-changed' is its load, read for its boot and its process."
  (zettel-workspace--webview-call-prior xwidget event-type)
  (pcase event-type
    ('script-message (zettel-workspace--webhost-on-page-message xwidget (nth 3 last-input-event)))
    ('load-changed (zettel-workspace--webhost-on-page-load xwidget (nth 3 last-input-event)))))

(defun zettel-workspace--webhost-on-page-load (xw status)
  "Act on page view XW's load stage STATUS.
At commit, a page off its own origin (an outward link that navigated the
view) is taken back, and the view's process is read: a new process is
reported (`zettel-workspace--webhost-note-process').  At finish its boot is
read."
  (when-let ((view (zettel-workspace--webhost-view-of-xwidget xw)))
    (let ((uri (zettel-workspace--frontend-webview-uri xw))
          (url (zettel-workspace-webhost-view-url view)))
      (zettel-workspace--webview-on-commit
       status url uri
       (lambda (strayed) (zettel-workspace--webhost-take-page-back view strayed))
       (lambda () (zettel-workspace--webhost-note-process view)))
      (zettel-workspace--webview-on-finish status url uri xw "zettelPage" 'zettel-workspace--webhost-on-page-boot))))

(defun zettel-workspace--webhost-on-page-boot (raw)
  "Record a page's RAW boot answer (`zettel-workspace--webview-record-boot').
Called BY SYMBOL from the read channel."
  (zettel-workspace--webview-record-boot zettel-workspace--webhost-central "page" raw))

(defun zettel-workspace--webhost-take-page-back (view uri)
  "Navigate VIEW, which strayed to URI, back to its page.
AN OUTWARD LINK NEVER OPENS IN A WEB VIEW (owner ruling, 2026-10-26): it is
taken back at once and recorded at ERROR, since the page that let it
through has a defect to fix (`zettel-workspace--webhost-take-back')."
  (zettel-workspace--error zettel-workspace--webhost-central
                     "elisp.webhost.page-navigated-away id={id} uri={uri}: an outward link escaped the page's routing; the page is taken back and the link was not opened"
                     :id (zettel-workspace-webhost-view-id view) :uri uri)
  (zettel-workspace--frontend-webview-navigate-widget (zettel-workspace--webhost-view-xwidget view)
                                                (zettel-workspace-webhost-view-url view)))

(defun zettel-workspace--webhost-note-process (view)
  "Read VIEW's web content process, and report it when it changed.
A view's first load starts its process, and a reload or a crash relaunch
may move it to another: each new pid is restated
\(`zettel-workspace-page-report-restate')."
  (let ((pid (zettel-workspace--frontend-webview-process-id (zettel-workspace--webhost-view-xwidget view)))
        (id (zettel-workspace-webhost-view-id view)))
    (unless (or (null pid) (eql pid (zettel-workspace-webhost-view-pid view)))
      (setf (zettel-workspace-webhost-view-pid view) pid)
      (zettel-workspace--info (zettel-workspace--webhost-answer-ws (list :id id))
                        "elisp.webhost.page-process id={id} pid={pid}" :id id :pid pid)
      (when (and (eq view (gethash id zettel-workspace--webhost-views))
                 (fboundp 'zettel-workspace-page-report-restate))
        (when-let ((ws (zettel-workspace--webhost-ws-of id)))
          (zettel-workspace-page-report-restate ws))))))

(defun zettel-workspace-webhost-page-buffers ()
  "Answers (NAME . BUFFER) for every page view standing, replacements too.
NAME is the page's workspace, or its id when no workspace is known by it."
  (let (out)
    (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming))
      (maphash (lambda (id view)
                 (let ((buf (zettel-workspace-webhost-view-buffer view)))
                   (when (buffer-live-p buf)
                     (push (cons (or (zettel-workspace--webhost-ws-of id) id) buf) out))))
               table))
    (nreverse out)))

(defun zettel-workspace-webhost-page-pid (ws)
  "The pid of WS's page view's web content process, or nil."
  (let* ((id (zettel-workspace--webhost-id ws))
         (view (and id (gethash id zettel-workspace--webhost-views))))
    (and view (zettel-workspace-webhost-view-pid view))))

(defun zettel-workspace--webhost-on-page-message (xw raw)
  "Take RAW, a message page view XW posted (webapp/src/host/protocol.ts)."
  (let ((view (zettel-workspace--webhost-view-of-xwidget xw)))
    (if (null view)
        ;; A VIEW THIS MODULE ENDED can still deliver its last word.
        (zettel-workspace--info zettel-workspace--webhost-central
                          "elisp.webhost.page-message-from-ended-view raw={raw}" :raw (prin1-to-string raw))
      (when-let ((told (zettel-workspace--webhost-script-message raw (zettel-workspace-webhost-view-id view))))
        (zettel-workspace--webhost-take view told)))))

(defun zettel-workspace--webhost-take (view message)
  "Apply MESSAGE, which VIEW's page sent: its hello, or a fact it pushed."
  (let ((id (zettel-workspace-webhost-view-id view)))
    (pcase (plist-get message :kind)
      ("hello"
       (setf (zettel-workspace-webhost-view-hello view) t
             (zettel-workspace-webhost-view-drawn view) nil
             (zettel-workspace-webhost-view-selection-text view) ""
             (zettel-workspace-webhost-view-selection-focused view) nil
             (zettel-workspace-webhost-view-highlight view) nil
             (zettel-workspace-webhost-view-editing view) nil)
       (zettel-workspace--webhost-send-state view))
      ("drawn"
       (setf (zettel-workspace-webhost-view-drawn view) (plist-get message :what))
       (cond
        ((eq view (gethash id zettel-workspace--webhost-incoming))
         (zettel-workspace--webhost-swap-in id))
        ((not (zettel-workspace-webhost-view-ready view))
         (when-let ((timer (zettel-workspace-webhost-view-timer view)))
           (cancel-timer timer)
           (setf (zettel-workspace-webhost-view-timer view) nil))
         (zettel-workspace--webhost-set-ready view))))
      ("selection"
       (setf (zettel-workspace-webhost-view-selection-text view) (plist-get message :text)
             (zettel-workspace-webhost-view-selection-focused view) (plist-get message :focused)))
      ("responseHighlight"
       (setf (zettel-workspace-webhost-view-highlight view) (plist-get message :words)))
      ("editing"
       (setf (zettel-workspace-webhost-view-editing view) (plist-get message :editing)))
      (kind
       ;; A PAGE FROM ANOTHER BUILD, which a rollout makes for a moment.
       (zettel-workspace--info zettel-workspace--webhost-central
                         "elisp.webhost.page-message-unknown id={id} kind={kind}" :id id :kind kind)))))

(defun zettel-workspace--webhost-swap-in (id)
  "Page ID's replacement takes the old view's place, on screen if it is shown."
  (when-let ((fresh (gethash id zettel-workspace--webhost-incoming)))
    (remhash id zettel-workspace--webhost-incoming)
    (when-let ((timer (zettel-workspace-webhost-view-timer fresh)))
      (cancel-timer timer)
      (setf (zettel-workspace-webhost-view-timer fresh) nil))
    (let ((old (gethash id zettel-workspace--webhost-views)))
      (setf (zettel-workspace-webhost-view-ready fresh) t)
      (puthash id fresh zettel-workspace--webhost-views)
      (zettel-workspace--webhost-refresh-slot id)
      (when old (zettel-workspace--webhost-kill-view old "replaced"))
      (zettel-workspace--info (zettel-workspace--webhost-answer-ws (list :id id))
                        "elisp.webhost.page-replaced id={id} drawn={drawn}"
                        :id id :drawn (zettel-workspace-webhost-view-drawn fresh))
      (zettel-workspace--webhost-post fresh (zettel-workspace--webhost-presence (equal id zettel-workspace--webhost-shown)))
      (zettel-workspace--webhost-note-process fresh))))

(defun zettel-workspace--webhost-replacement-overdue (id)
  "Page ID's replacement did not draw within its bound: it is shown as it is."
  (when (gethash id zettel-workspace--webhost-incoming)
    (zettel-workspace--warn zettel-workspace--webhost-central
                      "elisp.webhost.replacement-overdue id={id} bound_s={bound}: the replacement did not say it had drawn; it is shown as it is"
                      :id id :bound zettel-workspace-webhost-replacement-bound-seconds)
    (zettel-workspace--webhost-swap-in id)))

(defun zettel-workspace-webhost-selection (ws)
  "What WS's slot holds selected: (:text TEXT :focused BOOL :held WORDS), or nil.
From the mirror of what WS's view pushed (webapp/src/host/embed.ts): its
page's when the slot displays its page, the chrome view's when it displays
the chrome view.  Nil when WS has no slot standing."
  (when-let* ((buf (zettel-workspace--ws-get ws :frontend-buffer))
              ((buffer-live-p buf)))
    (if (zettel-workspace-webhost-page-ready-p ws)
        (let ((view (gethash (zettel-workspace--webhost-id ws) zettel-workspace--webhost-views)))
          (list :text (zettel-workspace-webhost-view-selection-text view)
                :focused (zettel-workspace-webhost-view-selection-focused view)
                :held (zettel-workspace-webhost-view-highlight view)))
      (list :text (plist-get zettel-workspace--webhost-chrome-selection :text)
            :focused (plist-get zettel-workspace--webhost-chrome-selection :focused)
            :held nil))))

;;;; ---- Pages -------------------------------------------------------------------

(defun zettel-workspace--webhost-id (ws)
  "WS's workspace id, the key its page is held under; nil without a ref."
  (plist-get (and (fboundp 'zettel-workspace-host-ref) (zettel-workspace-host-ref ws)) :id))

(defun zettel-workspace--webhost-point (id url pending)
  "Make page ID's view stand at URL, handing a page this loads PENDING.
PENDING is as `zettel-workspace--webhost-create-view' takes it.  Answers what
was done: `created', `unchanged', `replacing' or `navigated'.

A RE-POINTED PAGE IS A NEW VIEW.  Navigating the old view left its
document running until the new one committed, so a page re-pointed while
it loaded still booted against the address it was leaving (2026-10-22
11:14).  Ending the old view ends that document now.  A page shown and
ready stays on screen until its replacement has drawn
\(`zettel-workspace--webhost-incoming')."
  (let ((view (gethash id zettel-workspace--webhost-views))
        (incoming (gethash id zettel-workspace--webhost-incoming)))
    (cond
     ((null view)
      (zettel-workspace--webhost-create-view id url pending)
      'created)
     ((if incoming
          (equal (zettel-workspace-webhost-view-url incoming) url)
        (equal (zettel-workspace-webhost-view-url view) url))
      'unchanged)
     ((and (equal id zettel-workspace--webhost-shown) (zettel-workspace-webhost-view-ready view))
      (when incoming
        (remhash id zettel-workspace--webhost-incoming)
        (zettel-workspace--webhost-kill-view incoming "superseded"))
      (let ((fresh (zettel-workspace--webhost-make-view id url)))
        (setf (zettel-workspace-webhost-view-pending-reload fresh) (plist-get pending :reload)
              (zettel-workspace-webhost-view-pending-downtime fresh) (plist-get pending :downtime)
              (zettel-workspace-webhost-view-timer fresh)
              (run-at-time zettel-workspace-webhost-replacement-bound-seconds nil
                           #'zettel-workspace--webhost-replacement-overdue id))
        (puthash id fresh zettel-workspace--webhost-incoming))
      'replacing)
     (t
      (let ((switch (zettel-workspace-webhost-view-pending-switch view)))
        (zettel-workspace--webhost-drop-views id "re-pointed")
        (zettel-workspace--webhost-create-view id url (plist-put (copy-sequence pending) :switch switch)))
      'navigated))))

(defun zettel-workspace-webhost-ensure-page (ws why)
  "Hold WS's page at WS's URL, loaded for WHY, in a view of its own.
WHY, a load reason (`zettel-workspace-page-report-load-reasons'), is kept with
the page (`zettel-workspace-webhost-page-reason').  Answers WS's id.  Signals
when WS has no ref or no connection: its URL cannot be built
\(`zettel-workspace-frontend-webview-url')."
  (let* ((url (zettel-workspace-frontend-webview-url ws))
         (id (zettel-workspace--webhost-id ws))
         (was (gethash id zettel-workspace--webhost-pages)))
    ;; AN ENSURE LOADS THE PAGE, so it is no longer deferred.
    (unless (and (equal (plist-get was :url) url) (eq (plist-get was :why) why)
                 (not (plist-get was :deferred)))
      (puthash id (zettel-workspace--webhost-page-entry url why) zettel-workspace--webhost-pages)
      (zettel-workspace--info ws "elisp.webhost.page-ensured ws={ws} id={id} why={why}" :ws ws :id id :why why))
    ;; A HELD PAGE IS NO LONGER HELD BACK: the chrome view drops its load button.
    (when (gethash id zettel-workspace--webhost-held-back)
      (remhash id zettel-workspace--webhost-held-back)
      (zettel-workspace--webhost-call "endHoldBack" id))
    (let ((outcome (zettel-workspace--webhost-point
                    id url (list :downtime (zettel-workspace--webhost-take-downtime id)))))
      (zettel-workspace--log ws "elisp.webhost.page-pointed ws={ws} id={id} outcome={outcome}"
                       :ws ws :id id :outcome outcome))
    id))

(defun zettel-workspace-webhost-hold-back (ws)
  "Hold WS\='s page back until the user asks for it.
The chrome view draws a load button in its place while WS is shown.
Signals when WS has no ref: a workspace Emacs shows is always registered."
  (let* ((ref (zettel-workspace-host-ref ws))
         (id (plist-get ref :id))
         (dir (plist-get ref :dir)))
    (unless (and id dir)
      (zettel-workspace--error ws "elisp.webhost.hold-back-unregistered ws={ws} ref={ref}" :ws ws :ref (prin1-to-string ref))
      (error "webhost: %s has no workspace ref to hold its page back under" ws))
    (unless (equal (gethash id zettel-workspace--webhost-held-back) dir)
      (puthash id dir zettel-workspace--webhost-held-back)
      (zettel-workspace--info ws "elisp.webhost.page-held-back ws={ws} id={id}" :ws ws :id id))
    (zettel-workspace-webhost-ensure)
    (zettel-workspace--webhost-call "holdBack" id dir)
    id))

(defun zettel-workspace-webhost-held-back-p (ws)
  "Non-nil when WS\='s page is held back."
  (let ((id (zettel-workspace--webhost-id ws)))
    (and id (gethash id zettel-workspace--webhost-held-back) t)))

(defvar zettel-workspace--webhost-switch-started nil
  "The user\='s latest switch not yet handed to a show: (WS . UNIX-MS), or nil.
Set by `zettel-workspace-webhost-note-switch\=' at the switch keystroke, taken by
the next `zettel-workspace-webhost-show\=' whatever workspace it shows, so an
instant can never be charged to a later show it did not cause.")

(defun zettel-workspace-webhost-note-switch (ws)
  "Note that the user\='s switch to WS began now, for the page to measure.
The page times the switch from this instant to its first shown frame, or to
its conversation drawn on a first show (webapp/src/switch-latency.ts), and
reports it to the daemon\='s metrics.  The instant is the wall clock in Unix
milliseconds, the clock the page reads too.  Answers the instant, which the
switch\='s select carries to the sidebar."
  (let ((started (zettel-workspace--now-unix-ms)))
    (setq zettel-workspace--webhost-switch-started (cons ws started))
    started))

(defun zettel-workspace--webhost-take-switch-start (ws)
  "The noted switch start for WS in Unix milliseconds, or nil; always cleared."
  (let ((noted zettel-workspace--webhost-switch-started))
    (setq zettel-workspace--webhost-switch-started nil)
    (and noted (equal (car noted) ws) (cdr noted))))

(defun zettel-workspace-webhost-downtime-start (ws)
  "The instant a daemon change took WS\='s daemon, in epoch ms, or nil.
Answered only when the user is viewing WS: nobody feels the outage of a
workspace not shown.  The reattach walk that found the outage carries the
instant (`zettel-workspace-host--begin-walk'), so it cannot outlive that walk:
the page measures from it to its conversation drawn
\(webapp/src/viewed-downtime.ts) when a load takes it
\(`zettel-workspace--webhost-take-downtime'), and Emacs measures it when the walk
lands with no load having taken it (`zettel-workspace-host--measure-downtime')."
  (when (zettel-workspace-webhost-shown-p ws)
    (let ((started (zettel-workspace--now-unix-ms)))
      (zettel-workspace--info ws "elisp.webhost.downtime-noted ws={ws} id={id}"
                        :ws ws :id (zettel-workspace--webhost-id ws))
      started)))

(defun zettel-workspace--webhost-take-downtime (id)
  "The downtime start the walk of page ID\='s workspace carries, or nil.
The walk gives it up once (`zettel-workspace-host-take-downtime')."
  (let ((ws (zettel-workspace--webhost-ws-of id)))
    (and ws (fboundp 'zettel-workspace-host-take-downtime)
         (zettel-workspace-host-take-downtime ws))))

(defun zettel-workspace-webhost-show (ws)
  "Show WS's page.  Nothing is sent when it is already the one shown.
The window showing WS's slot displays the page; this tells the page it is
shown and the page it replaces that it is not, and tells the chrome view.
A switch the user began to WS (`zettel-workspace-webhost-note-switch\=') rides
the show, so the page can measure it."
  (let ((id (zettel-workspace--webhost-id ws))
        (switch-started (zettel-workspace--webhost-take-switch-start ws)))
    ;; A SHOWN SLOT DISPLAYS WHAT IT SHOULD, page or no page, so nothing
    ;; that left it displaying nothing outlives the workspace's next show.
    (zettel-workspace--webhost-point-slot ws)
    (when (fboundp 'zettel-workspace-page-unload-note-shown)
      (zettel-workspace-page-unload-note-shown ws))
    (when (and id (not (equal id zettel-workspace--webhost-shown)))
      (let ((previous (and zettel-workspace--webhost-shown
                           (gethash zettel-workspace--webhost-shown zettel-workspace--webhost-views))))
        (setq zettel-workspace--webhost-shown id)
        (zettel-workspace--info ws "elisp.webhost.show ws={ws} id={id}" :ws ws :id id)
        ;; A PAGE A RELOAD DEFERRED BOOTS NOW, the one page the show asks for.
        (zettel-workspace--webhost-hand-over-deferred id 'shown)
        (when previous
          (setf (zettel-workspace-webhost-view-pending-switch previous) nil)
          (zettel-workspace--webhost-post-id (zettel-workspace-webhost-view-id previous)
                                       (zettel-workspace--webhost-presence nil)))
        (when-let ((next (gethash id zettel-workspace--webhost-views)))
          ;; A LISTENING PAGE IS TOLD THE SWITCH NOW; one still loading is
          ;; told with the presence its hello replays.
          (if (zettel-workspace-webhost-view-hello next)
              (zettel-workspace--webhost-post-id id (zettel-workspace--webhost-presence t switch-started))
            (setf (zettel-workspace-webhost-view-pending-switch next) switch-started)))
        (when (zettel-workspace-webhost-xwidget)
          (zettel-workspace--webhost-call "show" id))
        ;; THE SIDEBAR'S HIGHLIGHT MOVES WITH THE PAGE, in the same command:
        ;; the sidebar is a web view of its own (sidebar-view.el).
        (zettel-workspace-sidebar-view-mark-shown id)))))

(defun zettel-workspace-webhost-remove (ws &optional unloading)
  "Drop WS's page, and everything held for it.
UNLOADING keeps WS's gate admitted: the chrome view draws the gate of a
workspace with no page, so an unloaded page's workspace still shows its
gate at the composer's height (webapp/src/host/gate.ts).  Answers non-nil
when a page was held and is now dropped, so the caller reports the unload
\(`zettel-workspace-page-report-unloaded'), and runs
`zettel-workspace-webhost-page-removed-functions' with WS.

A REMOVAL WITH NOTHING HELD SENDS NOTHING.  Every teardown of a workspace
calls this, held page or not, so a workspace whose tab is torn down and
revived over and over wrote a `page-removed' record per teardown for a
page already gone (2026-11-23: 1,870 records in 90 minutes).  The skip is
recorded at DEBUG with its cause, so the teardown that asked stays visible."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (let ((page (gethash id zettel-workspace--webhost-pages))
          (held-back (gethash id zettel-workspace--webhost-held-back))
          (dock (and (not unloading)
                     (gethash id zettel-workspace--webhost-gates-admitted)))
          (ingress (gethash id zettel-workspace--webhost-held-ingress))
          (shown (equal id zettel-workspace--webhost-shown)))
      (if (not (or page held-back dock ingress shown))
          (progn
            (zettel-workspace--log ws "elisp.webhost.page-remove-skipped ws={ws} id={id} cause=nothing-held" :ws ws :id id)
            nil)
        (remhash id zettel-workspace--webhost-pages)
        (remhash id zettel-workspace--webhost-held-back)
        (when dock (zettel-workspace-webhost-set-gate-admitted ws nil))
        (remhash id zettel-workspace--webhost-held-ingress)
        (when shown
          (setq zettel-workspace--webhost-shown nil))
        (zettel-workspace--webhost-drop-views id "removed")
        (when (and held-back (zettel-workspace-webhost-xwidget))
          (zettel-workspace--webhost-call "endHoldBack" id))
        (zettel-workspace--webhost-refresh-slot id)
        (zettel-workspace--info ws "elisp.webhost.page-removed ws={ws} id={id}" :ws ws :id id)
        (when page
          (run-hook-with-args 'zettel-workspace-webhost-page-removed-functions ws))
        (and page t)))))

(defun zettel-workspace-webhost-shown-p (ws)
  "Non-nil when WS's page is the one shown."
  (let ((id (zettel-workspace--webhost-id ws)))
    (and id (equal id zettel-workspace--webhost-shown))))

(defun zettel-workspace-webhost-has-page-p (ws)
  "Non-nil when WS's page is held."
  (let ((id (zettel-workspace--webhost-id ws)))
    (and id (gethash id zettel-workspace--webhost-pages) t)))

(defun zettel-workspace-webhost-page-reason (ws)
  "The reason WS's held page was loaded for, or nil when no page is held.
A STORED REASON THE RUNNING BUILD NO LONGER NAMES is a page held before the
current reasons existed: a running Emacs hot-loads new code over the pages
it holds, and a landing that renames a reason leaves each page with the old
name (2026-11-25 12:33).  Such a page is rewritten to
`held-before-reasons', once, and recorded at INFO.  The reasons the build
names are page-report.el's (`zettel-workspace-page-report-held-reasons'); they
are read here, when the reason is asked for, so the order the two files
load in during a reload does not matter."
  (let* ((id (zettel-workspace--webhost-id ws))
         (page (and id (gethash id zettel-workspace--webhost-pages)))
         (why (plist-get page :why)))
    (when (and why (not (memq why zettel-workspace-page-report-held-reasons)))
      (puthash id (plist-put (copy-sequence page) :why 'held-before-reasons)
               zettel-workspace--webhost-pages)
      (zettel-workspace--info ws "elisp.webhost.page-reason-retired ws={ws} id={id} why={why}"
                        :ws ws :id id :why why)
      (setq why 'held-before-reasons))
    why))

(defun zettel-workspace--webhost-reload-view (view started downtime)
  "Load VIEW's page again at its URL, in its own view, from STARTED.
Its facts are forgotten until it says hello again."
  (setf (zettel-workspace-webhost-view-hello view) nil
        (zettel-workspace-webhost-view-drawn view) nil
        (zettel-workspace-webhost-view-pending-switch view) nil
        (zettel-workspace-webhost-view-pending-reload view) started
        (zettel-workspace-webhost-view-pending-downtime view) downtime)
  (zettel-workspace--frontend-webview-navigate-widget (zettel-workspace--webhost-view-xwidget view)
                                                (zettel-workspace-webhost-view-url view)))

(defun zettel-workspace-webhost-reload-page (ws)
  "Load WS's page again, at its URL now: re-point it when the URL moved
\(a daemon handover), reload it in place otherwise.  The page keeps the
reason it was loaded for.  WS's page is held: a page not held is a defect,
recorded at ERROR and signalled.

A PAGE BEING REPLACED RELOADS ITS REPLACEMENT, at the URL Emacs last
pointed it to, and the shown page stays until that replacement has drawn.
Reloading the shown view instead booted the page against the address it
was leaving (2026-10-30 17:35: 617 boots on the departing daemon, and the
handover never finished)."
  (let* ((url (zettel-workspace-frontend-webview-url ws))
         (id (zettel-workspace--webhost-id ws))
         (started (zettel-workspace--now-unix-ms)))
    ;; ONLY A HELD PAGE IS RELOADED: an unloaded one is not loaded by a reload
    ;; (`zettel-workspace-frontend-reload-webview'), so it has no reason to keep.
    (unless (gethash id zettel-workspace--webhost-pages)
      (zettel-workspace--error ws "elisp.webhost.reload-unheld ws={ws} id={id}" :ws ws :id id)
      (error "webhost: %s holds no page to reload" ws))
    (let ((downtime (zettel-workspace--webhost-take-downtime id))
          (target (zettel-workspace--webhost-current-view id)))
      (cond
       ;; A DEFERRED PAGE HAS NO VIEW TO RELOAD: it is re-pointed here alone,
       ;; and loads at its URL when it is shown.
       ((zettel-workspace--webhost-deferred-p id)
        (puthash id (plist-put (copy-sequence (gethash id zettel-workspace--webhost-pages)) :url url)
                 zettel-workspace--webhost-pages))
       ((and target (equal (zettel-workspace-webhost-view-url target) url))
        (zettel-workspace--webhost-reload-view target started downtime))
       (t
        ;; A RE-POINTED PAGE KEEPS THE REASON IT WAS LOADED FOR: it is the same
        ;; page, held at the daemon WS moved to.
        (puthash id (zettel-workspace--webhost-page-entry url (zettel-workspace-webhost-page-reason ws))
                 zettel-workspace--webhost-pages)
        (zettel-workspace--webhost-point id url (list :reload started :downtime downtime)))))
    (zettel-workspace--info ws "elisp.webhost.page-reloaded ws={ws} id={id} deferred={deferred}"
                      :ws ws :id id :deferred (and (zettel-workspace--webhost-deferred-p id) t))
    id))

(defun zettel-workspace-webhost-follow-daemon ()
  "Point the chrome view's calls, and the sidebar's, at the daemon they belong on.
That daemon is the link\='s newest (`zettel-workspace-webhost-daemon-conn').
Only where their services\=' calls go moves (`setDaemon'); each page is on
its own workspace\='s daemon, which a re-point moves
\(`zettel-workspace-webhost-reload-page').  Run by the link\='s up, handover and
promotion edges, never by a page."
  (let ((origin (zettel-workspace-webhost-origin (zettel-workspace-webhost-daemon-conn))))
    (unless (equal origin (or zettel-workspace--webhost-daemon-origin
                              (and zettel-workspace--webhost-url
                                   (zettel-workspace--webhost-url-origin zettel-workspace--webhost-url))))
      (setq zettel-workspace--webhost-daemon-origin origin)
      (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.follows-daemon to={to}" :to origin)
      (zettel-workspace--webhost-call "setDaemon" origin)
      (zettel-workspace-sidebar-view-follow-daemon origin))))

(defun zettel-workspace-webhost-on-link-up (_conn)
  "Move the chrome view and the sidebar onto the daemon the link just came up on."
  (zettel-workspace-webhost-follow-daemon))

(defun zettel-workspace-webhost-on-link-handover (_old _new)
  "Move the chrome view and the sidebar onto the successor the link just accepted."
  (zettel-workspace-webhost-follow-daemon))

(defun zettel-workspace-webhost-on-link-promote (_old _new)
  "Keep the chrome view and the sidebar on the successor the link just promoted."
  (zettel-workspace-webhost-follow-daemon))

(add-hook 'zettel-workspace-link-up-functions #'zettel-workspace-webhost-on-link-up)
(add-hook 'zettel-workspace-link-handover-functions #'zettel-workspace-webhost-on-link-handover)
(add-hook 'zettel-workspace-link-promote-functions #'zettel-workspace-webhost-on-link-promote)

(defun zettel-workspace--webhost-url-origin (url)
  "The scheme, host and port of URL, as a page reads its own origin."
  (let ((parsed (url-generic-parse-url url)))
    (format "%s://%s:%d" (url-type parsed) (url-host parsed) (url-port parsed))))

(defun zettel-workspace-webhost-set-gate-height (pixels)
  "Tell every page and the chrome view the PIXELS every cold gate takes.
A loaded page docks its own gate and the chrome view draws a workspace\='s
with no page, so both are told, whether or not a gate stands.  Kept for
each one\='s load.  Nothing is sent when PIXELS is the height already told."
  (unless (equal pixels zettel-workspace--webhost-gate-height)
    (setq zettel-workspace--webhost-gate-height pixels)
    (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.gate-height pixels={pixels}" :pixels pixels)
    (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message "gateDock" :pixels pixels))
    (zettel-workspace--webhost-call "setGateHeight" pixels)))

(defun zettel-workspace-webhost-set-gate-admitted (ws admitted)
  "Say whether WS\='s gate may be drawn: ADMITTED, or withdrawn when nil.
The one caller is `zettel-workspace-window-sync-gate-admission', which reads it
off WS\='s input window.  Both surfaces that draw a gate are told, WS\='s page
and the chrome view (which draws the gate of a workspace with no page), and
it is kept for their reloads.  Non-nil when it changed; an admission
already told is not told again."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (let ((admitted (and admitted t))
          (told (gethash id zettel-workspace--webhost-gates-admitted)))
      (unless (eq admitted told)
        (if admitted
            (puthash id t zettel-workspace--webhost-gates-admitted)
          (remhash id zettel-workspace--webhost-gates-admitted))
        (zettel-workspace--info ws "elisp.webhost.gate-admission ws={ws} id={id} admitted={admitted}"
                          :ws ws :id id :admitted admitted)
        (zettel-workspace--webhost-post-id id (zettel-workspace--webhost-gate-admitted-message admitted))
        (zettel-workspace--webhost-call "setGateAdmitted" id (if admitted t :json-false))
        t))))

(defun zettel-workspace--webhost-gate-admitted-message (admitted)
  "The page message saying whether its gate may be drawn: ADMITTED or not."
  (zettel-workspace--webhost-message "gateAdmitted" :admitted (if admitted t :json-false)))

(defun zettel-workspace-webhost-set-sidebar-offset (pixels)
  "Tell every page the sidebar's window starts PIXELS below its own.
Kept for each page's hello.  A page draws the sidebar's row popups beside
it, at the row's height plus this (webapp/src/host/sidebar-offset.ts).
Nothing is sent when PIXELS is the offset already told."
  (unless (equal pixels zettel-workspace--webhost-sidebar-offset)
    (setq zettel-workspace--webhost-sidebar-offset pixels)
    (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.sidebar-offset pixels={pixels}" :pixels pixels)
    (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message "sidebarOffset" :pixels pixels))))

(defun zettel-workspace-webhost-set-held-ingress (ws entries)
  "Tell WS's page the held-prompt ingress ENTRIES for WS; kept for its reloads.
ENTRIES is a vector of hash tables, each an entry's `key', `queuedAt' and
`said' (webapp/src/host/protocol.ts `HeldIngressWireEntry'), the whole list.
The page draws them while it cannot reach the daemon, so a prompt sent
during an outage is seen as taken."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (puthash id entries zettel-workspace--webhost-held-ingress)
    (zettel-workspace--webhost-post-id id (zettel-workspace--webhost-message "heldIngress" :entries entries))))

(defun zettel-workspace-webhost-show-editor-notice (ws text)
  "Hand WS's page TEXT, a notice from its composer; non-nil when sent.
The page's footer draws it for five seconds (webapp/src/footer/
editor-notice.ts).  Not kept for the page's reloads: a notice is over
once its window passes, so a page that loads later has nothing to draw."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (zettel-workspace--webhost-post-id id (zettel-workspace--webhost-message "editorNotice" :text text))))

(defun zettel-workspace-webhost-set-log-level (level until-ms)
  "Raise the chrome view, the sidebar and every page to LEVEL until UNTIL-MS.
UNTIL-MS is epoch ms; LEVEL `info', with UNTIL-MS nil, closes the window.
Kept for every view's load while the window lasts.  Non-nil when the
chrome view was told."
  (setq zettel-workspace--webhost-log-level (unless (eq level 'info) (cons level until-ms)))
  (zettel-workspace-sidebar-view-set-log-level level until-ms)
  (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message
                                  "logLevel" :level (symbol-name level) :untilMs until-ms))
  (zettel-workspace--webhost-call "setLogLevel" (symbol-name level) until-ms))

(defun zettel-workspace-webhost-dismiss-overlays (ws)
  "Ask WS's page to close every overlay over its feed, its news digest among them."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (zettel-workspace--webhost-post-id id (zettel-workspace--webhost-message "dismissOverlays"))))

(defun zettel-workspace-webhost-set-quiet (quiet)
  "Tell the sidebar, the chrome view and every page whether QUIET stands.
QUIET is persistent wifi's lid-closed quiet state: while it stands each
page stops its animation, clocks and polling, and leaving it lets each draw
what the daemon resyncs.  Followed on
`zettel-workspace-persistent-wifi-quiet-functions'; a view that loads is told
again by its hello or its replay."
  (zettel-workspace-sidebar-view-set-quiet quiet)
  (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message "quiet" :quiet (if quiet t :json-false)))
  (when (zettel-workspace-webhost-xwidget)
    (zettel-workspace--webhost-call "setQuiet" (if quiet t :json-false))))

(add-hook 'zettel-workspace-persistent-wifi-quiet-functions #'zettel-workspace-webhost-set-quiet)

(defun zettel-workspace--webhost-tell-focus-moved (cause)
  "Tell the sidebar, the chrome view and every page that Emacs moved its focus.
CAUSE is \"window\" or \"composer\" (webapp/src/focus-left.ts
`FocusMovedCause'): each lets go of every notice and popup the pointer
raised on it, and records CAUSE as why."
  (zettel-workspace-sidebar-view-focus-moved cause)
  (zettel-workspace--webhost-broadcast (zettel-workspace--webhost-message "focusMoved" :cause cause))
  (when (zettel-workspace-webhost-xwidget)
    (zettel-workspace--webhost-call "focusMoved" cause)))

(defun zettel-workspace-webhost-focus-moved (&rest _)
  "Tell every page that Emacs moved its focus.
Run from `window-selection-change-functions' and `after-focus-change-function',
so the selected window changing, or the frame gaining or losing the focus,
reaches the pages: each lets go of every notice the pointer raised on it
\(webapp/src/focus-left.ts), such as the hovered response's line in the
footer.  A key the web view forwards to Emacs selects another window without
the web view ever losing the focus, so the pages cannot see this for
themselves."
  (zettel-workspace--webhost-tell-focus-moved "window"))

(defun zettel-workspace-webhost-composer-used ()
  "Tell the sidebar and every page the user used the composer.
THE COMPOSER CLOSES EVERY POPUP (owner request, 2026-11-19): a key or a
click in the composer lets go of every hover panel and click menu the
pointer raised in the sidebar or a page, as Emacs moving its focus does.
The composer already holds Emacs's focus while such a popup stands, so
neither gesture moves a focus `zettel-workspace-webhost-focus-moved' or the
pages
see.  The composer's buffer-local `post-command-hook' entry; unlogged, as it
runs per keystroke."
  (zettel-workspace--webhost-tell-focus-moved "composer"))

(add-hook 'window-selection-change-functions #'zettel-workspace-webhost-focus-moved)
(add-function :after after-focus-change-function #'zettel-workspace-webhost-focus-moved)

;;;; ---- The chrome view's replay, and reloads ----------------------------------

(defun zettel-workspace--webhost-set-deferred (id deferred)
  "Mark page ID's held entry DEFERRED, or no longer, keeping its URL and reason.
A DEFERRED PAGE IS HELD HERE WITH NO VIEW: a webapp reload loaded only the
pages something waited on (`zettel-workspace--webhost-reload-pages'), and this
one is loaded when something waits on it
\(`zettel-workspace--webhost-hand-over-deferred')."
  (when-let ((page (gethash id zettel-workspace--webhost-pages)))
    (puthash id (if deferred
                    (plist-put (copy-sequence page) :deferred t)
                  (zettel-workspace--webhost-page-entry (plist-get page :url) (plist-get page :why)))
             zettel-workspace--webhost-pages)))

(defun zettel-workspace--webhost-page-entry (url why)
  "A held page's entry: held at URL, loaded for WHY, with a view."
  (list :url url :why why))

(defun zettel-workspace--webhost-deferred-p (id)
  "Non-nil when page ID is held here with no view since a reload."
  (plist-get (gethash id zettel-workspace--webhost-pages) :deferred))

(defun zettel-workspace-webhost-page-deferred-p (ws)
  "Non-nil when WS's page is held here with no view since a reload."
  (let ((id (zettel-workspace--webhost-id ws)))
    (and id (zettel-workspace--webhost-deferred-p id))))

(defun zettel-workspace--webhost-restate-page (id)
  "Restate to the daemon what Emacs holds of page ID's workspace.
A deferred page has no view, so its deferral and its hand-over each
restate it (`zettel-workspace-page-report-restate'), uncounted.  A page whose
workspace is not known by its id has no ref to report under, and restates
nothing."
  (when-let ((ws (zettel-workspace--webhost-ws-of id)))
    (zettel-workspace-page-report-restate ws)))

(defun zettel-workspace--webhost-defer-page (id)
  "End page ID's view and keep the page held, until it is shown."
  (zettel-workspace--webhost-drop-views id "deferred")
  (zettel-workspace--webhost-set-deferred id t)
  (zettel-workspace--webhost-refresh-slot id)
  (zettel-workspace--info (zettel-workspace--webhost-answer-ws (list :id id))
                    "elisp.webhost.page-deferred id={id}" :id id)
  (zettel-workspace--webhost-restate-page id))

(defun zettel-workspace--webhost-hand-over-deferred (id why)
  "Load page ID, when a reload deferred it, now that something waits on it.
WHY, recorded, is what waits: `shown', `adopting' or `opening'
\(`zettel-workspace--webhost-waiting').  Non-nil when it was loaded."
  (when (zettel-workspace--webhost-deferred-p id)
    (zettel-workspace--info (zettel-workspace--webhost-answer-ws (list :id id))
                      "elisp.webhost.page-handed-over id={id} why={why}" :id id :why why)
    (zettel-workspace--webhost-set-deferred id nil)
    (zettel-workspace--webhost-point id (zettel-workspace--webhost-page-url id)
                               (list :downtime (zettel-workspace--webhost-take-downtime id)))
    (zettel-workspace--webhost-restate-page id)
    t))

(defun zettel-workspace--webhost-adopting-p (id)
  "Non-nil when page ID\='s workspace has an adopt waiting on its page."
  (let ((ws (zettel-workspace--webhost-ws-of id)))
    (and ws (fboundp 'zettel-workspace-host-adopting-p) (zettel-workspace-host-adopting-p ws))))

(defun zettel-workspace--webhost-waiting (id)
  "What waits on page ID, or nil when nothing does.
`shown' when the page is on screen, `adopting' while its workspace\='s adopt
waits on it, `opening' while its workspace\='s open waits on it to draw
\(`zettel-workspace-open-tabs-waits-on-page-p')."
  (cond
   ((equal id zettel-workspace--webhost-shown) 'shown)
   ((zettel-workspace--webhost-adopting-p id) 'adopting)
   ((and (fboundp 'zettel-workspace-open-tabs-waits-on-page-p)
         (zettel-workspace-open-tabs-waits-on-page-p id))
    'opening)))

(defun zettel-workspace-webhost-load-for-open (ws)
  "Load WS\='s held page when a reload deferred it, because WS\='s open is asked.
The open is answered only once the page draws, and a deferred page draws
nothing: A PAGE SOMETHING WAITS ON IS NEVER DEFERRED
\(`zettel-workspace--webhost-reload-pages').  Non-nil when it was loaded."
  (when-let ((id (zettel-workspace--webhost-id ws)))
    (zettel-workspace--webhost-hand-over-deferred id 'opening)))

(defun zettel-workspace--webhost-replay ()
  "Hand the chrome view everything it should hold, after a load: it starts empty.
The gates' height, the gates admitted, its held-back pages, the workspace
shown, and the log level and quiet state standing."
  (when zettel-workspace--webhost-gate-height
    (zettel-workspace--webhost-call "setGateHeight" zettel-workspace--webhost-gate-height))
  (maphash (lambda (id _) (zettel-workspace--webhost-call "setGateAdmitted" id t))
           zettel-workspace--webhost-gates-admitted)
  (maphash (lambda (id dir) (zettel-workspace--webhost-call "holdBack" id dir))
           zettel-workspace--webhost-held-back)
  (when zettel-workspace--webhost-shown
    (zettel-workspace--webhost-call "show" zettel-workspace--webhost-shown))
  (when (and zettel-workspace--webhost-log-level
             (> (cdr zettel-workspace--webhost-log-level) (zettel-workspace--now-unix-ms)))
    (zettel-workspace--webhost-call "setLogLevel" (symbol-name (car zettel-workspace--webhost-log-level))
                              (cdr zettel-workspace--webhost-log-level)))
  (when (zettel-workspace-persistent-wifi-quiet-p)
    (zettel-workspace--webhost-call "setQuiet" t)))

(defun zettel-workspace--webhost-reload-pages (started)
  "Load every page something waits on again, from STARTED, and defer every other.
A PAGE SOMETHING WAITS ON IS NEVER DEFERRED, and one found already deferred
is loaded.  Three things wait on a page (`zettel-workspace--webhost-waiting'):
  - the user, on the shown page: the page Emacs shows is never left with no
    view (2026-12-15 11:00, a page held with no view from the build before
    each page had its own was shown dead, and Emacs reported it held with no
    page view standing);
  - an adopt: the successor\='s rendezvous completes only once the page has
    called it (2026-10-22 11:14, two adopts timed out behind deferred pages);
  - an open: its tab is held out of the tab order until the page draws, and
    a deferred page loads only when shown, which such a tab never is
    (2026-12-22 15:32, three new workspaces could not be selected).
Every other page held before the reload stays held here, DEFERRED, with no
view: it is loaded only when the user shows it, so a page nobody looks at
costs nothing until it is shown (owner ruling, 2026-11-23)."
  (let (ids)
    (maphash (lambda (id _page) (push id ids)) zettel-workspace--webhost-pages)
    (let ((reloaded 0) (deferred 0))
      (dolist (id ids)
        (let ((waiting (zettel-workspace--webhost-waiting id)))
          (cond
           ((and waiting (zettel-workspace--webhost-deferred-p id))
            (zettel-workspace--webhost-hand-over-deferred id waiting)
            (setq reloaded (1+ reloaded)))
           ((zettel-workspace--webhost-deferred-p id))
           (waiting
            (zettel-workspace--webhost-reload-view (zettel-workspace--webhost-held-view id) started nil)
            (setq reloaded (1+ reloaded)))
           (t
            (zettel-workspace--webhost-defer-page id)
            (setq deferred (1+ deferred))))))
      (zettel-workspace--info zettel-workspace--webhost-central
                        "elisp.webhost.pages-reloaded reloaded={reloaded} deferred={deferred} reload-started-ms={started}"
                        :reloaded reloaded :deferred deferred :started started))))

(defun zettel-workspace--webhost-current-view (id)
  "Page ID\='s view a reload loads: its replacement while one loads, else its view.
Nil when the page has neither, as a deferred page has."
  (or (gethash id zettel-workspace--webhost-incoming)
      (gethash id zettel-workspace--webhost-views)))

(defun zettel-workspace--webhost-held-view (id)
  "The view of page ID, held and not deferred: its replacement, else its view.
A HELD PAGE NOT DEFERRED HAS A VIEW: a page is held only through
`zettel-workspace-webhost-ensure-page', which makes its view, and a deferral
ends it (`zettel-workspace--webhost-defer-page').  A page with neither breaks
that invariant: it is recorded at ERROR and signalled."
  (or (zettel-workspace--webhost-current-view id)
      (progn
        (zettel-workspace--error (zettel-workspace--webhost-answer-ws (list :id id))
                           "elisp.webhost.held-without-view id={id}" :id id)
        (error "webhost: page %s is held, not deferred, and has no view" id))))

(defun zettel-workspace--webhost-reload-now ()
  "Reload the webapp in every view: the chrome view, the shown page, the sidebar.
THE DAEMON IS TOLD FIRST that each page is unloading on purpose
\(`zettel-workspace--webhost-report-pages-unloading'), so a page's stream that
ends with the reload is an awaited hop, never a hop down."
  (setq zettel-workspace--webhost-reload-timer nil)
  (zettel-workspace--webhost-report-pages-unloading
   (zettel-workspace--webhost-page-workspaces)
   #'zettel-workspace--webhost-navigate))

(defun zettel-workspace--webhost-page-workspaces ()
  "Every workspace a page view stands for, by name."
  (let (out)
    (maphash (lambda (id _view)
               (when-let ((ws (zettel-workspace--webhost-ws-of id)))
                 (push ws out)))
             zettel-workspace--webhost-views)
    (nreverse out)))

(defun zettel-workspace--webhost-report-pages-unloading (workspaces then)
  "Tell the daemon each of WORKSPACES' pages is unloading on purpose, then THEN.
THE DAEMON IS TOLD FIRST, as a page unload tells it
\(`zettel-workspace-host-report-page-unloading'): a page's web stream that ends
with the reload is then an awaited hop, never a hop down, and its row is
not drawn severed (2026-10-24, seven rows on every webapp deploy).  THEN
runs once every report has answered, landed or not: the reload is the
deploy's, and a page whose report did not land is recorded."
  (let ((left (length workspaces)))
    (if (zerop left)
        (funcall then)
      (dolist (ws workspaces)
        (let ((answered (lambda ()
                          (setq left (1- left))
                          (when (zerop left) (funcall then)))))
          (zettel-workspace-host-report-page-unloading
           ws answered
           (lambda ()
             (zettel-workspace--info ws "elisp.webhost.reload-unloading-unreported ws={ws}" :ws ws)
             (funcall answered))))))))

(defun zettel-workspace--webhost-navigate ()
  "Reload every view onto the daemon each belongs on.
The chrome view and the sidebar go to the link\='s daemon
\(`zettel-workspace-webhost-daemon-conn'), read as the navigation runs, never
when the reload was asked for, so a handover in between cannot land them on
the daemon it left; the pages reload at their own URLs
\(`zettel-workspace--webhost-reload-pages').  With no link standing the chrome
view is left where it is, at WARN: the daemon the link next reaches pushes
the reload itself when it serves another webapp."
  (let ((xw (zettel-workspace-webhost-xwidget))
        (conn (zettel-workspace-webhost-daemon-conn))
        (started (zettel-workspace--now-unix-ms)))
    (zettel-workspace--webhost-reload-pages started)
    (cond
     ((null xw)
      (zettel-workspace--log zettel-workspace--webhost-central "elisp.webhost.reload-skipped reason=no-chrome-view"))
     ((null conn)
      (zettel-workspace--warn zettel-workspace--webhost-central "elisp.webhost.reload-skipped reason=no-link"))
     (t
      (setq zettel-workspace--webhost-url (zettel-workspace-webhost-url conn)
            zettel-workspace--webhost-daemon-origin nil)
      (zettel-workspace--webhost-load xw)
      ;; THE SIDEBAR RELOADS WITH THE CHROME VIEW, onto the same daemon, so
      ;; the two documents run one build (sidebar-view.el).
      (zettel-workspace-sidebar-view-navigate conn)
      (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.reloaded")))))

(defun zettel-workspace-webhost-reload ()
  "Reload the webapp in every view, once per turn of the command loop.
Every reload asked for in one turn of the command loop runs once, on the
next turn.  The build the views come onto is nobody's to name, so the
build a deploy brought is forgotten."
  (setq zettel-workspace--webhost-build nil)
  (unless zettel-workspace--webhost-reload-timer
    (setq zettel-workspace--webhost-reload-timer
          (run-at-time 0 nil #'zettel-workspace--webhost-reload-now))))

(defun zettel-workspace-webhost-reload-onto (build)
  "Reload the webapp in every view onto the BUILD a deploy brings.
THE VIEWS RELOAD ONCE PER BUILD.  A deploy tells every workspace with a
stale page, each on its own stream, so the pushes arrive over several
turns of the command loop (eight in 100ms, 2026-10-17), and a push naming
the build the views were last reloaded onto is already met."
  (if (equal build zettel-workspace--webhost-build)
      (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.reload-met build={build}" :build build)
    (zettel-workspace-webhost-reload)
    (setq zettel-workspace--webhost-build build)
    (zettel-workspace--info zettel-workspace--webhost-central "elisp.webhost.reload-onto build={build}" :build build)))

;;;; ---- Page entries held before reasons were kept ----

(defun zettel-workspace--webhost-held-page-reason (id)
  "The reason page ID's workspace holds its page now, by the load rules.
`shown' when the host shows it, `slot' when its page is wanted
\(`zettel-workspace-page-unload-wanted-p'), and `held-before-reasons' when no
load rule explains it."
  (let ((ws (zettel-workspace--webhost-ws-of id)))
    (cond
     ((equal id zettel-workspace--webhost-shown) 'shown)
     ((and ws (zettel-workspace-page-unload-wanted-p ws)) 'slot)
     (t 'held-before-reasons))))

(defun zettel-workspace--webhost-migrate-page-entries ()
  "Convert every page entry held as a bare URL into (:url URL :why WHY), once.
A RUNNING EMACS HOT-LOADS THIS FILE OVER ITS OWN STATE: the pages it held
before each page kept its reason are bare URLs, and a restatement of one
found no reason (2026-11-24 06:21, seven held-without-reason ERRORs at a
handover).  Each is given the reason its workspace's state shows now
\(`zettel-workspace--webhost-held-page-reason').  A fresh Emacs holds no page
when this runs, so it converts nothing."
  (let (converted)
    (maphash (lambda (id page)
               (when (stringp page)
                 (push (cons id (zettel-workspace--webhost-page-entry page (zettel-workspace--webhost-held-page-reason id)))
                       converted)))
             zettel-workspace--webhost-pages)
    (pcase-dolist (`(,id . ,entry) converted)
      (puthash id entry zettel-workspace--webhost-pages)
      (zettel-workspace--info zettel-workspace--webhost-central
                        "elisp.webhost.page-entry-converted id={id} why={why}"
                        :id id :why (plist-get entry :why)))))

(defun zettel-workspace--webhost-migrate-viewless-pages ()
  "Defer every page held with no view, once.
A RUNNING EMACS HOT-LOADS THIS FILE OVER ITS OWN STATE: the build before
each page had a view of its own (2026-12-14) held its pages in the chrome
view, so the pages it holds have no view here.  Left so, a page was
restated held while no page view stood for it, and the shown page was never
reloaded (2026-12-15 11:00, `daemon.pageheld.views' cause=emacs_only).
Each is deferred (`zettel-workspace--webhost-defer-page'), the state this build
gives a page held with no view: it is restated not held, and loaded when it
is shown, or by the next reload if it is the shown page
\(`zettel-workspace--webhost-reload-pages').  A fresh Emacs holds no page when
this runs, so it defers nothing."
  (let (viewless)
    (maphash (lambda (id _page)
               (unless (or (zettel-workspace--webhost-deferred-p id)
                           (gethash id zettel-workspace--webhost-views)
                           (gethash id zettel-workspace--webhost-incoming))
                 (push id viewless)))
             zettel-workspace--webhost-pages)
    (dolist (id viewless)
      (zettel-workspace--webhost-defer-page id))))

(zettel-workspace--webhost-migrate-page-entries)

(zettel-workspace--webhost-migrate-viewless-pages)

(defun zettel-workspace--webhost-untracked-kind (buf tracked)
  "The kind of web view BUF is when nothing holds it: `page', `chrome', or nil.
TRACKED lists the buffers this module holds."
  (unless (memq buf tracked)
    (let ((name (buffer-name buf)))
      (cond ((string-prefix-p zettel-workspace--webhost-page-buffer-prefix name) 'page)
            ((string-prefix-p zettel-workspace-webhost-buffer-name name) 'chrome)))))

(defun zettel-workspace--webhost-kill-untracked-buffers ()
  "Kill every page or chrome view buffer nothing holds; answer how many.
A LOAD OF THIS FILE OVER EARLIER STATE CAN FIND WEB VIEWS NOTHING HOLDS:
a build whose kill could stop to ask forgot each page view before its
buffer died (2026-12-15: six page buffers, each with its web content
process, left alive behind an answered or pending prompt), and a build that
read the chrome view through its display spec lost it when a slot's kill
blanked that spec, and created another (2026-12-15: 23 chrome views).
Each is recorded and killed, so its process ends with it, and the slots
displaying it are pointed at what outlives it in the same kill
\(`zettel-workspace--frontend-release-slots').  A fresh Emacs has none, so it
kills nothing."
  (let ((tracked (delq nil (list (zettel-workspace-webhost-buffer))))
        (killed 0))
    (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming))
      (maphash (lambda (_id view) (push (zettel-workspace-webhost-view-buffer view) tracked)) table))
    (dolist (buf (buffer-list))
      (when-let ((kind (zettel-workspace--webhost-untracked-kind buf tracked)))
        (zettel-workspace--info zettel-workspace--webhost-central
                          "elisp.webhost.untracked-view-buffer-killed buffer={buffer} kind={kind}"
                          :buffer (buffer-name buf) :kind kind)
        (let ((zettel-workspace--webhost-killing t))
          (zettel-workspace--frontend-kill-webview buf))
        (setq killed (1+ killed))))
    killed))

(zettel-workspace--webhost-kill-untracked-buffers)

(defun zettel-workspace--webhost-point-every-slot ()
  "Point every standing workspace slot at its display; answer how many changed.
A LOAD OF THIS FILE OVER EARLIER STATE CAN FIND SLOTS DISPLAYING NOTHING: a
build whose slot release took a slot's kill for the chrome view's left every
pageless workspace's slot blank (2026-12-15), and nothing pointed them
again.  A fresh Emacs has no slot, so it points nothing."
  (let ((pointed 0))
    (dolist (buf (buffer-list))
      (when-let ((ws (buffer-local-value 'zettel-workspace--owning-workspace buf)))
        (when (and (eq buf (zettel-workspace--ws-get ws :frontend-buffer))
                   (zettel-workspace--frontend-slot-display buf (zettel-workspace-webhost-slot-xwidget ws)))
          (zettel-workspace--info ws "elisp.webhost.slot-repointed ws={ws}" :ws ws)
          (setq pointed (1+ pointed)))))
    pointed))

(zettel-workspace--webhost-point-every-slot)

(zettel-workspace--webhost-rewatch)

(provide 'webhost)

;;; webhost.el ends here
