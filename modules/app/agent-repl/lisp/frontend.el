;;; frontend.el --- xwidget webview panel for the web frontend -*- lexical-binding: t; -*-

;;; Commentary:

;; Mounts the agent-repld webapp inside Emacs as an xwidget-webkit
;; buffer placed in the workspace's agent output window — the in-Emacs
;; browser rendering of the session.
;;
;; The command `agent-repl-frontend-open-panel' is the user entry point
;; AND the lazy initialization trigger: it ensures the daemon (built
;; if stale, launched if absent — daemon.el), ensures the workspace's
;; session (frontend-client.el), then shows the webview attached to
;; that session's URL.
;;
;; Buffer identity rules (hard-won from the panel machinery's naming
;; regexes in core.el):
;;   - Webview buffers use the `*agent-frontend-WS*' prefix, matched by
;;     `agent-repl--frontend-buffer-re'.  Now that vterm is gone, the
;;     webview is simply one of a workspace's two buffers —
;;     `agent-repl--agent-panel-buffer-p' matches it alongside the
;;     input composer, and the orphan sweep / close-panels-on-open
;;     treat it as the agent panel it is, with no special-casing left
;;     to carve out.
;;   - xwidget-webkit renames its buffer on every document-title change
;;     (the webapp sets document.title per model); the buffer-local
;;     `xwidget-webkit-buffer-name-format' is pinned to the fixed name
;;     so the identity never drifts.
;;   - `xwidget-webkit-mode' installs a "WebKit: <document title>"
;;     header-line; the panel is chrome, not a browser, so the
;;     header-line is cleared on mount.
;;
;; ONE WEB VIEW PER PAGE, A SLOT PER WORKSPACE.  Every loaded workspace page
;; is a web view of its own (webhost.el), in a WebKit process of its own.  A
;; workspace's webview buffer is a SLOT: it holds no web view itself, only a
;; display of an xwidget, its page's once that page has drawn and the
;; webhost's chrome view's until then, so showing the slot in a window shows
;; that view there, and the page is told it is shown
;; (`agent-repl--frontend-show-displayed-pages').
;;
;; The WKWebView is external state: every view's creation funnels through the
;; boundary wrapper `agent-repl--frontend-make-webview-buffer',
;; registered in `agent-repl--external-boundary-functions'; batch tests
;; mock it (xwidgets do not exist in `emacs -batch' builds anyway).

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function agent-repl-input-hidden-p "window" (ws))
(declare-function agent-repl-refill-keymap "core" (map fill))
(declare-function agent-repl--sanitize-ws-name "core" (name))
(declare-function agent-repl-window-sync-gate-admission "window" (ws))
(declare-function agent-repl-window-sync-shown-gate "window" (&optional frame))
(declare-function agent-repl-refill-keymap "core" (map fill))
(declare-function agent-repl--log-level-window "core" (level until now))
(defvar agent-repl--log-level-clock)
(declare-function agent-repl--kill-buffer-unasked "core" (buf))
(declare-function agent-repl--kill-cause-str "core")
(declare-function agent-repl--user-message "core")

(require 'cl-lib)
(require 'url-util)
(require 'url-parse)

(declare-function agent-repl--with-deferred-quit "agent-repl-core")
(declare-function agent-repl-link-held-p "daemon-link" ())
(declare-function agent-repl-link-teardown "daemon-link" ())
(declare-function agent-repl--deferred-quit-arm-audit "agent-repl-core" (context))
(declare-function agent-repl--deferred-quit-hand-off "agent-repl-core" (context))
(declare-function agent-repl--ws-live-p "agent-repl-workspace" (ws))
(declare-function agent-repl--ws-gui-frontend-p "agent-repl-frontends" (ws))
(declare-function agent-repl--agent-view-buffer-p "agent-repl-core" (&optional buf))
(declare-function agent-repl--buffer-owner "agent-repl-core" (buf))
(declare-function agent-repl--current-ws-p "agent-repl-core" (ws))
(declare-function agent-repl--ws-current-name "agent-repl-workspace" ())
(declare-function agent-repl--live-ws-names "agent-repl-workspace" ())
(declare-function agent-repl--ws-get "agent-repl-workspace" (ws key))
(declare-function agent-repl--ws-put "agent-repl-workspace" (ws key val))
(declare-function agent-repl--align-buffer-to-ws-dir "agent-repl-status" (buf ws))
;; open-progress.el loads after this file; the placeholder API is resolved at
;; call time (see config.el for why that ordering is the right one).
(declare-function agent-repl--open-progress-note "agent-repl-open-progress" (ws phase &optional detail))
(declare-function agent-repl--open-progress-fail "agent-repl-open-progress" (ws detail))
(declare-function agent-repl--open-progress-finish "agent-repl-open-progress" (ws))
(declare-function xwidget-get "xwidget" (xwidget propname))
(declare-function xwidget-put "xwidget" (xwidget propname value))
(declare-function agent-repl--read-known-workspace "agent-repl-keybindings" (prompt))
(declare-function agent-repl-window--panel-window "agent-repl-window" (kind &optional ws frame))
(declare-function agent-repl-window--side-window-p "agent-repl-window" (win))
(declare-function agent-repl-window--deletable-p "agent-repl-window" (win))
(declare-function agent-repl-window--unharden "agent-repl-window" (win))
(declare-function agent-repl-window--harden "agent-repl-window" (win &rest recipe))
(declare-function agent-repl-window--input-height "agent-repl-window" (&optional frame ws))
(declare-function agent-repl-window-sizes-note "window-sizes" (kind win))
(declare-function agent-repl-window--apply-height "agent-repl-window" (win lines &optional ws))
(declare-function agent-repl--panels-visible-p "agent-repl-panels" ())
(declare-function agent-repl--call-in-background-workspace "workspace" (ws fn))
(declare-function agent-repl--hide-panels "agent-repl-panels" ())
(declare-function agent-repl--ensure-input-buffer "agent-repl-panels" (ws))
(declare-function agent-repl--clear-main-area-for-panels "agent-repl-panels" ())
(declare-function agent-repl--close-buffer-windows "agent-repl-panels" (&rest bufs))
(declare-function agent-repl--restore-fullscreen-config "agent-repl-panels" (ws))
(declare-function agent-repl--save-pre-panel-layout "agent-repl-panels" (ws site))
(declare-function agent-repl--buffer-name "agent-repl-core" (suffix ws))
(declare-function agent-repl--ws-backend-name "agent-repl-backend" (ws))
(declare-function agent-repl--frontend-validate-pair "agent-repl-frontends" (frontend-name backend-name &optional env))
(declare-function agent-repl--frontend-validate-for-ws "agent-repl-frontends" (frontend-name ws))
(declare-function agent-repl--ws-choose-frontend "agent-repl-frontends" (ws name))
(declare-function agent-repl-register-frontend "agent-repl-frontends" (frontend))
(declare-function agent-repl-frontend-create "agent-repl-frontends")
(declare-function xwidget-webkit--create-new-session-buffer "xwidget" (url &optional callback))
(declare-function xwidget-webkit-current-session "xwidget" ())
(declare-function xwidget-webkit-goto-uri "xwidget.c" (xwidget uri))
(declare-function xwidget-webkit-get-selection "xwidget" (proc))
(declare-function xwidget-webkit-execute-script "xwidget" (xwidget script &optional callback))
(declare-function xwidget-webkit-uri "xwidget.c" (xwidget))
(declare-function xwidget-webkit-mode "xwidget" ())
(declare-function xwidget-at "xwidget" (pos))
(declare-function xwidget-live-p "xwidget" (xwidget))
(declare-function get-buffer-xwidgets "xwidget.c" (buffer))
(declare-function xwidget-view-lookup "xwidget.c" (xwidget &optional window))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function agent-repl-bind-feed-zoom-keys "core" (map))
(declare-function evil-normalize-keymaps "evil-core" (&optional state))

(defvar xwidget-webkit-buffer-name-format)
(declare-function xwidget-webkit-attach-hidden "xwidget" (xwidget window))
(declare-function xwidget-webkit-process-id "xwidget" (xwidget))
(defvar agent-repl--owning-workspace)

;; The workspace pages' web views and the chrome view (webhost.el).
(declare-function agent-repl-sidebar-view-show "sidebar-view" ())
(declare-function agent-repl-sidebar-view-hide "sidebar-view" ())
(declare-function agent-repl-webhost-xwidget "webhost" ())
(declare-function agent-repl-page-unload-wanted-p "page-unload" (ws))
(declare-function agent-repl-page-unload-load "page-unload" (ws why))
(declare-function agent-repl-webhost-has-page-p "webhost" (ws))
(declare-function agent-repl-webhost-ensure-page "webhost" (ws why))
(declare-function agent-repl-webhost-remove "webhost" (ws &optional unloading))
(declare-function agent-repl-page-report-unloaded "page-report" (ws why))
(declare-function agent-repl-editor-instance "rpc" ())
(declare-function agent-repl-page-drop-announced "page-unload" (ws still-p drop on-kept))
(declare-function agent-repl-webhost-reload-page "webhost" (ws))
(declare-function agent-repl-webhost-show "webhost" (ws))
(declare-function agent-repl-webhost-buffer "webhost" ())
(declare-function agent-repl-webhost-selection "webhost" (ws))
(declare-function agent-repl-webhost-slot-xwidget "webhost" (ws))
(declare-function agent-repl-webhost-slot-successor "webhost" (ws dying))
(declare-function agent-repl-webhost-url "webhost" (conn))
(defvar agent-repl--webhost-url)
(declare-function agent-repl-webhost-reload "webhost" ())
(declare-function agent-repl-webhost-reload-onto "webhost" (build))
(declare-function agent-repl--ws-resolve-persp "workspace" (ws))
(declare-function agent-repl--ws-add-buffer "workspace" (buffer persp &optional switch))

;; W2-A's names (host.el) and the transport's connection accessor.
(declare-function agent-repl-host-ref "host" (ws))
(declare-function agent-repl-host-conn "host" (ws))
(declare-function agent-repl-host-page-conn "host" (ws))
(declare-function agent-repl-host-vendor-session-id "host" (ws))
(declare-function agent-repl-connect-connection-address "connect" (conn))

;;;; ---- Customization ------------------------------------------------------

(defcustom agent-repl-frontend-buffer-name-format "*agent-frontend-%s*"
  "Format for webview buffer names; %s is the workspace name.
Must NOT collide with `agent-repl-panel-buffer-name-format' — the
panel regexes in core.el key real behavior (bounce, orphan sweep) off
that namespace and the webview must stay outside it."
  :type 'string
  :group 'agent-repl)

(defun agent-repl--frontend-getenv (name)
  "External-boundary wrapper: return environment variable NAME.
The body does nothing but read Emacs's process environment.  URL-building
tests bind `process-environment' so they never depend on ambient host state."
  (getenv name))

(defun agent-repl--frontend-log-level (ws)
  "Return the effective log level window for WS's webview URL.
The answer is `agent-repl--log-level-window' over `AGENT_REPL_LOG_LEVEL' and
`AGENT_REPL_LOG_LEVEL_UNTIL': an unset level means `info', the logging
contract's declared default, and a level other than `info' rides the URL
only with the end of its window.  A present value outside the four-level
vocabulary, or a malformed window, is an invariant violation and aborts
before a webview is created."
  (let ((value (agent-repl--frontend-getenv "AGENT_REPL_LOG_LEVEL"))
        (until (agent-repl--frontend-getenv "AGENT_REPL_LOG_LEVEL_UNTIL")))
    (condition-case err
        (agent-repl--log-level-window value until (funcall agent-repl--log-level-clock))
      (error
       (agent-repl--fatal
        ws
        "elisp.frontend.log-level: invalid ws={ws} variable=AGENT_REPL_LOG_LEVEL value={value} until={until} allowed=debug,info,warn,error reason={reason}"
        :ws ws :value (prin1-to-string value) :until (prin1-to-string until) :reason (error-message-string err))))))

;;;; ---- Capability -----------------------------------------------------------

(defun agent-repl--frontend-xwidget-available-p ()
  "Return non-nil when this Emacs can host WKWebView xwidgets.
`xwidget-internal' (the C feature) proves build support; the lisp-side
creator is NOT autoloaded, so xwidget.el must be required BEFORE the
`fboundp' probe — checking first false-negatives on every xwidget
build that has not happened to load xwidget.el yet."
  (and (featurep 'xwidget-internal)
       (require 'xwidget nil t)
       (fboundp 'xwidget-webkit--create-new-session-buffer)))

(defun agent-repl--frontend-page-views-available-p ()
  "Return non-nil when this Emacs has zettel-emacs's page view primitives.
Each workspace page is a web view of its own, kept live while hidden by
`xwidget-webkit-attach-hidden', speaking to Emacs through `script-message'
xwidget events, and naming its process through `xwidget-webkit-process-id'
\(webhost.el); the build that has all three provides
`xwidget-agent-repl-pages'."
  (featurep 'xwidget-agent-repl-pages))

(defconst agent-repl--frontend-central
  '(:agent-repl-central "a web view's slots span every workspace")
  "The log scope of a slot record that names no one workspace.")

(defconst agent-repl--page-views-remedy
  (concat "agent-repl: this Emacs lacks zettel-emacs's page view primitives "
          "(feature `xwidget-agent-repl-pages'), which every workspace page needs: "
          "each page is a web view of its own, kept live while hidden.\n\n"
          "Rebuild Emacs from zettel-emacs at the commit requirements.json pins "
          "(the agent-repl-install skill does it), then restart Emacs.")
  "What a refusal for want of the page view primitives tells the user.")

(defun agent-repl--xwidget-remedy ()
  "Return the recipe, as indented lines, for obtaining an xwidget Emacs.
The Homebrew formulae are offered only on darwin, where they are the two
builds that actually carry `--with-xwidgets'; every platform gets the
from-source flag."
  (concat
   (when (eq system-type 'darwin)
     (concat
      "  brew reinstall emacs-mac  --with-xwidgets    (railwaycat/emacsmacport)\n"
      "  brew reinstall emacs-plus --with-xwidgets    (d12frosted/emacs-plus)\n"))
   "  ./configure --with-xwidgets                  (building from source)\n"))

(defun agent-repl--frontend-missing-remedy (missing)
  "Return what the user is told about MISSING, a capability this Emacs lacks.
MISSING is `:xwidget' or `:page-views', as `agent-repl--frontend-missing'
records it.  The one text both the open's refusal
\(`agent-repl--frontend-require-xwidget') and the startup's warning
\(`agent-repl--frontend-check-editor') show, so the two never disagree."
  (pcase missing
    (:xwidget
     (concat
      "agent-repl: this Emacs has no xwidget-webkit support, which the gui "
      "frontend requires — and the gui is the only frontend.\n\n"
      "Rebuild Emacs with xwidgets:\n"
      (agent-repl--xwidget-remedy)
      "\nThen verify with:  M-: (featurep 'xwidget-internal)  =>  t"))
    (:page-views agent-repl--page-views-remedy)
    (_ (error "agent-repl--frontend-missing-remedy: unknown capability %S" missing))))

(defun agent-repl--frontend-require-xwidget (&optional ws)
  "Signal a `user-error' unless this Emacs can host WKWebView xwidgets.

The gui is the only frontend agent-repl has, so an Emacs without
xwidget-webkit cannot open a workspace AT ALL — there is nothing to fall
back to (vterm was the fallback, and it is gone).  That makes this the
one error in the module a user can hit with no way forward, so it hands
back the recipe out instead of just the diagnosis."
  (unless (agent-repl--frontend-xwidget-available-p)
    (agent-repl--log ws "gui open rejected: xwidget-unavailable")
    (user-error "%s" (agent-repl--frontend-missing-remedy :xwidget)))
  (unless (agent-repl--frontend-page-views-available-p)
    (agent-repl--error ws "gui open rejected: page-views-unavailable feature=xwidget-agent-repl-pages")
    (user-error "%s" (agent-repl--frontend-missing-remedy :page-views))))

;;;; ---- Whether this editor hosts the gui at all ------------------------------

(defconst agent-repl--frontend-editor-scope
  '(:agent-repl-central "the editor's capabilities span every workspace")
  "The log scope of a record about what this Emacs can host.")

(defvar agent-repl--frontend-missing nil
  "The capability this Emacs lacks to host the gui, or nil when it has them all.
`:xwidget' for an Emacs built without xwidget-webkit, `:page-views' for
an xwidget Emacs without zettel-emacs's page view primitives.  Recorded
ONCE, at load, by `agent-repl--frontend-check-editor': both are
properties of the binary, which cannot change under a running Emacs.
A batch run records nothing (a batch test run has no pages).")

(defun agent-repl--frontend-check-editor ()
  "Record, and warn at once, what this Emacs lacks to host the gui.
Sets `agent-repl--frontend-missing' and returns it.  The gui is the only
frontend, so an Emacs lacking either capability can open no workspace,
and the startup says so loudly rather than leaving the first open, or a
roster row, to find out.

A LINK ALREADY HELD IS ENDED HERE.  The refusal at the link's entry
points (`agent-repl--frontend-link-refused-p') holds only for links not
yet dialled, and this check also runs on every elisp reload: on
2026-12-15 an xwidget-less Emacs linked at 15:09, before the refusal
existed, took it by reload at 15:39, and went on failing every row and
open its roster sent for as long as the link stood."
  (let ((missing (cond
                  ((not (agent-repl--frontend-xwidget-available-p)) :xwidget)
                  ((not (agent-repl--frontend-page-views-available-p)) :page-views))))
    (setq agent-repl--frontend-missing missing)
    (when missing
      (agent-repl--error agent-repl--frontend-editor-scope
                         "elisp.frontend.editor-cannot-host-gui missing={missing}" :missing missing)
      (display-warning 'agent-repl (agent-repl--frontend-missing-remedy missing) :error)
      (when (agent-repl-link-held-p)
        (agent-repl--error agent-repl--frontend-editor-scope
                           "elisp.frontend.link-severed missing={missing}" :missing missing)
        (agent-repl-link-teardown)))
    missing))

(defun agent-repl--frontend-link-refused-p (operation)
  "Non-nil, recorded at ERROR, when this Emacs may not link to a daemon.
OPERATION names what asked for the link, for the record.

AN EDITOR THAT CANNOT HOST THE GUI NEVER LINKS.  A linked Emacs is
handed the roster, and every row it reconciles opens a workspace tab
whose page this Emacs cannot draw: each row failed, and each open it
raised hung on its placeholder until the escalation fired.  It would
also build and spawn a daemon on a cold start, and stand as an editor
the daemon routes work to.  So the refusal sits at the link itself
\(`agent-repl-daemon-ensure', `agent-repl-link-connect'), before any of
that can begin, rather than at each thing a link brings."
  (when agent-repl--frontend-missing
    (agent-repl--error agent-repl--frontend-editor-scope
                       "elisp.frontend.link-refused operation={operation} missing={missing}"
                       :operation operation :missing agent-repl--frontend-missing)
    t))

;;;; ---- Webview buffer lifecycle ---------------------------------------------

(defun agent-repl--frontend-webview-buffer-name (ws)
  "Return the pinned webview buffer name for workspace WS.
WS is sanitized as every workspace buffer's name is
\(`agent-repl--sanitize-ws-name'), so the name always matches
`agent-repl--frontend-buffer-re' and its identity segment is the one the
input buffer carries: a thread's `chat/NAME' is `chat_NAME' in both."
  (format agent-repl-frontend-buffer-name-format (agent-repl--sanitize-ws-name ws)))

(defun agent-repl--frontend-make-webview-buffer (url)
  "External-boundary wrapper: create a WKWebView xwidget buffer on URL.
The creator only seeds the buffer — it does NOT navigate (upstream
callers like `xwidget-webkit-new-session' always follow with
`xwidget-webkit-goto-uri', and skipping it shows a blank about:blank
webview).  Body does nothing but the external calls; tests mock via
`cl-letf'.  Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (let ((buf (xwidget-webkit--create-new-session-buffer url))) ;; ALLOW-EXTERNAL-BOUNDARY
    (with-current-buffer buf
      (xwidget-webkit-goto-uri (xwidget-webkit-current-session) url))
    buf))

(defun agent-repl--frontend-make-slot-buffer (name xw)
  "Create buffer NAME as a SLOT displaying the xwidget XW.
The slot holds one character whose display is an xwidget, so a window
showing the slot shows that web view: the workspace's own page once it has
drawn, and the webhost's chrome view while it has none (webhost.el
`agent-repl-webhost-slot-xwidget').  No native view is created here: the
page's web view is its own buffer's, so a slot is free to create."
  (let ((buf (generate-new-buffer name)))
    (with-current-buffer buf
      ;; The same major mode a web view's own buffer has, so every key the
      ;; page forwards to Emacs meets the bindings it always met there.
      ;; An Emacs without xwidget support has no such mode, and no slot
      ;; displays anything there either.
      (when (fboundp 'xwidget-webkit-mode)
        (xwidget-webkit-mode))
      (let ((inhibit-read-only t))
        (insert "*"))
      (setq buffer-read-only t)
      (goto-char (point-min)))
    (agent-repl--frontend-slot-display buf xw)
    buf))

(defun agent-repl--frontend-slot-display (buf xw)
  "Make slot BUF display the xwidget XW; non-nil when that changed anything.
A slot already displaying XW is left alone, so no window showing it
redraws for nothing.

A SLOT HANDED ANOTHER XWIDGET FITS IT TO EVERY WINDOW SHOWING THE SLOT
\(`agent-repl--frontend-fit-webview-to-window').  A page keeps the size it
had when it was last shown, and a switch swaps xwidgets inside the same
slot buffer, which no window hook sees: after the user resized the sidebar
or the composer (window-sizes.el), a switch drew the arriving page at its
old size, leaving a blank strip beside and under it (owner report,
2026-12-19)."
  (with-current-buffer buf
    (let ((spec (list 'xwidget :xwidget xw)))
      (unless (equal (get-text-property (point-min) 'display) spec)
        (let ((inhibit-read-only t))
          (put-text-property (point-min) (1+ (point-min)) 'display spec))
        (dolist (window (get-buffer-window-list buf 'no-minibuf t))
          (agent-repl--frontend-fit-webview-to-window window))
        t))))

(defun agent-repl--frontend-widget-size (xw)
  "External-boundary wrapper: XW's requested size, as (WIDTH HEIGHT).
Registered in `agent-repl--external-boundary-functions'."
  (xwidget-size-request xw)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-resize-widget (xw width height)
  "External-boundary wrapper: resize XW to WIDTH x HEIGHT pixels.
Registered in `agent-repl--external-boundary-functions'."
  (xwidget-resize xw width height)) ;; ALLOW-EXTERNAL-BOUNDARY

;;;; ---- Webview sizing -------------------------------------------------------
;;
;; (The mode variable is defined further down by its `define-minor-mode'.)
;;
;; A WEBVIEW IS SIZED BY ITS WINDOW, ALWAYS.  Emacs creates a webkit xwidget at
;; the size of whatever window is SELECTED at that instant
;; (`xwidget-webkit--create-new-session-buffer') and never resizes it.
;;
;; EMACS'S STOCK AUTO-ADJUST IS TAKEN OFF THE HOOK.  xwidget.el passes
;; `eval-after-load' an unquoted `add-to-list', which runs as xwidget.el
;; loads, so `xwidget-webkit-adjust-size-in-frame' IS on
;; `window-size-change-functions'.  It resizes each `xwidget-webkit-mode'
;; window's `xwidget-webkit-current-session', which in a workspace slot is
;; some other page: a feed window's resize resized another workspace's
;; hidden page to it (2026-12-21, page cfd24b11 in xwidget-board's slot).  A page created while the composer window
;; was selected was therefore drawn 255 px tall inside a 1189 px window, the
;; rest blank (observed 2026-10-06).  So agent-repl fits each of its webviews
;; to the window showing it whenever a window's size or buffer changes.

(defvar agent-repl-frontend-webview-mode)

(defun agent-repl--frontend-fit-webview-to-window (window)
  "Resize the agent-repl webview WINDOW shows to WINDOW's body, when they differ.
No-op for a window showing anything else, or a webview with no live widget."
  (let ((buf (window-buffer window)))
    (when (buffer-local-value 'agent-repl-frontend-webview-mode buf)
      (when-let ((xw (agent-repl--frontend-webview-live-widget buf)))
        (let* ((edges (window-inside-pixel-edges window))
               (width (- (nth 2 edges) (nth 0 edges)))
               (height (- (nth 3 edges) (nth 1 edges)))
               (size (agent-repl--frontend-widget-size xw)))
          (unless (and (equal (car size) width) (equal (cadr size) height))
            (agent-repl--log '(:agent-repl-central "webview sizing walks every window of a frame")
                             "elisp.frontend.webview-fit buffer={buffer} from={from}x{size} to={to}x{height}"
                             :buffer (buffer-name buf) :from (prin1-to-string (car size)) :size (prin1-to-string (cadr size)) :to width :height height)
            (agent-repl--frontend-resize-widget xw width height)))))))

(defun agent-repl--frontend-fit-webviews (&optional frame)
  "Fit every agent-repl webview on FRAME to the window showing it.
Registered on `window-size-change-functions' and
`window-buffer-change-functions', which call it with FRAME."
  (walk-windows #'agent-repl--frontend-fit-webview-to-window 'no-minibuf
                (or frame (selected-frame))))

(add-hook 'window-size-change-functions #'agent-repl--frontend-fit-webviews)
(with-eval-after-load 'xwidget
  (remove-hook 'window-size-change-functions 'xwidget-webkit-adjust-size-in-frame))
(add-hook 'window-buffer-change-functions #'agent-repl--frontend-fit-webviews)

;; THE PAGE SHOWN IS THE PAGE ON SCREEN.  Every workspace's slot displays its
;; own page's web view (or the chrome view while it has none), so which page
;; is shown is decided by which workspace's slot a window of the selected
;; frame displays: a switch puts the arriving workspace's layout on the
;; frame, its slot in its webview window, and its page is told it is shown
;; in the same redisplay.  Nothing else decides what is shown, so the page
;; told it is shown and the slot on screen cannot disagree.

(defun agent-repl--frontend-show-displayed-pages (&optional frame)
  "Show the page of the workspace whose slot FRAME displays.
Registered on `window-buffer-change-functions', which calls it with FRAME.
Only the selected frame decides: one page is shown at a time."
  (let ((frame (or frame (selected-frame))))
    (when (eq frame (selected-frame))
      (walk-windows
       (lambda (window)
         (let ((buf (window-buffer window)))
           (when (buffer-local-value 'agent-repl-frontend-webview-mode buf)
             (when-let ((ws (buffer-local-value 'agent-repl--owning-workspace buf)))
               (agent-repl-webhost-show ws)))))
       'no-minibuf frame))))

(add-hook 'window-buffer-change-functions #'agent-repl--frontend-show-displayed-pages)
;; A gate is never drawn beside a composer: every window change settles it.
(add-hook 'window-buffer-change-functions #'agent-repl-window-sync-shown-gate)

(defun agent-repl--frontend-kill-webview (buf)
  "Kill webview BUF without the xwidget kill-query prompt.
`xwidget-kill-buffer-query-function' (on `kill-buffer-query-functions')
raises a blocking yes-or-no minibuffer prompt for any buffer holding
xwidgets; every frontend kill site is an INTENTIONAL teardown (rebind,
close-panel, workspace kill), so the prompt is suppressed — left in
place it deadlocks non-interactive callers like the kill hook.  Answers
non-nil when BUF is dead afterwards (`agent-repl--kill-buffer-unasked')."
  (agent-repl--frontend-release-slots buf)
  (agent-repl--kill-buffer-unasked buf))

(defun agent-repl--frontend-release-slots (buf)
  "Point every buffer that displays the xwidget BUF owns at what outlives it.
Answers how many it changed.
A KILLED XWIDGET IS NEVER DISPLAYED.  A slot displays another buffer\='s
xwidget through its display spec (`agent-repl--frontend-slot-display'), and
the spec outlives the xwidget\='s buffer: redisplay then drew the killed
xwidget, whose native view was already released, and Emacs crashed in
`nsxwidget_init_view' (2026-12-15 13:57:30, a slot still naming a page
view a load-time sweep had killed).  Every web view kill comes through
`agent-repl--frontend-kill-webview', which calls this first, so no spec can
name the xwidget once it dies.

ONLY AN XWIDGET BUF OWNS DIES WITH IT (`agent-repl--frontend-owned-widget').
A slot owns none: it displays its page\='s view or the chrome view, so a
slot\='s kill releases nothing.  Reading the xwidget out of the dying
buffer\='s display spec instead took a pageless workspace\='s slot, killed at
its teardown, for the chrome view: every other slot displaying the chrome
view, and the chrome view\='s own buffer, were made to display nothing
\(2026-12-15 16:31 to 16:35), and the host, its xwidget no longer found,
was created again on each show, leaking the last one.

A RELEASED SLOT IS POINTED AGAIN AT ONCE, in this same command, at what its
workspace\='s slot displays once the xwidget is gone
\(`agent-repl-webhost-slot-successor').  Only when nothing outlives it (the
chrome view itself dying under a pageless workspace) does the slot display
nothing, until its workspace is next shown (`agent-repl-webhost-show')."
  (let ((xw (agent-repl--frontend-owned-widget buf))
        (released 0))
    (when xw
      (dolist (slot (buffer-list))
        (unless (eq slot buf)
          (with-current-buffer slot
            (when (and (< (point-min) (point-max))
                       (equal (get-text-property (point-min) 'display)
                              (list 'xwidget :xwidget xw)))
              (let* ((ws agent-repl--owning-workspace)
                     (next (and ws (agent-repl-webhost-slot-successor ws xw))))
                (if next
                    (agent-repl--frontend-slot-display slot next)
                  (let ((inhibit-read-only t))
                    (put-text-property (point-min) (1+ (point-min)) 'display "")))
                (setq released (1+ released))
                (agent-repl--info agent-repl--frontend-central
                                  "elisp.frontend.slot-released slot={slot} buffer={buffer} then={then}"
                                  :slot (buffer-name slot) :buffer (buffer-name buf)
                                  :then (cond ((null next) "nothing")
                                              ((eq next (agent-repl-webhost-xwidget)) "chrome")
                                              (t "page")))))))))
    released))

(defun agent-repl--frontend-detach-webview (ws buf)
  "Kill webview slot BUF, drop WS\='s page, and clear WS\='s binding, in order.
The two halves are ONE act: `agent-repl--frontend-ensure-webview-buffer'
reuses whatever `:frontend-buffer' names, so a kill that left the key set
would hand a dead buffer to the next mount, and a cleared key over a live
buffer would leak a WKWebView holding an open WebSocket.  Every site that
takes a workspace\='s webview down for a later remount — close-panel, the
bundle remount, the restart verb\='s bounce — goes through here so neither
half can be forgotten at one of them.  The workspace stays open, so every
such site calls this only once the daemon is told
\(`agent-repl-page-drop-announced').

The kill path deliberately does NOT: tombstoning nils the plist keys
itself, and the put would resurrect the record."
  (agent-repl--frontend-kill-webview buf)
  (when (agent-repl-webhost-remove ws)
    (agent-repl-page-report-unloaded ws 'detached))
  (agent-repl--ws-put ws :frontend-buffer nil))

;;;; ---- Refreshing live webviews ----------------------------------------------

(defun agent-repl--frontend-webview-live-widget (buf)
  "External-boundary wrapper: return BUF's live WKWebView xwidget, or nil.
Reads the xwidget out of BUF itself rather than through
`xwidget-webkit-current-session', whose last-session fallback would hand
back some OTHER buffer's webview for a buffer that has lost its own —
a sweep over many buffers must never be able to act on the wrong page.
Body does nothing but the external calls; tests mock via `cl-letf'.
Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (with-current-buffer buf
    (let ((xw (xwidget-at (point-min)))) ;; ALLOW-EXTERNAL-BOUNDARY
      (and (xwidget-live-p xw) xw))))    ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-owned-widget (buf)
  "External-boundary wrapper: return the live xwidget BUF owns, or nil.
A web view\='s buffer owns the xwidget created in it; a slot owns none, and
only displays another buffer\='s (`agent-repl--frontend-slot-display').  So
ownership, not the display spec at `point-min' that
`agent-repl--frontend-webview-live-widget' reads, is what names a web
view\='s own xwidget: a display spec can be changed under it.
Body does nothing but the external calls; tests mock via `cl-letf'.
Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (seq-find #'xwidget-live-p (get-buffer-xwidgets buf))) ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-webview-reload-widget (xwidget)
  "External-boundary wrapper: re-navigate XWIDGET to its current URI.
Returns the URI navigated to.  Re-navigation (rather than
`xwidget-webkit-reload's zero-offset history walk) is what a redeploy
needs: the page must come back from the daemon's freshly restarted
listener, on the same session URL it already carries.  Signals when the
webview reports no URI — there is nothing to navigate to, and the sweep
records that as a failed refresh rather than pretending one happened.
Body does nothing but the external calls; tests mock via `cl-letf'.
Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (let ((uri (xwidget-webkit-uri xwidget))) ;; ALLOW-EXTERNAL-BOUNDARY
    (when (or (null uri) (string-empty-p uri))
      (error "agent-repl: webview reports no URI to reload (xwidget=%S)" xwidget))
    (xwidget-webkit-goto-uri xwidget uri) ;; ALLOW-EXTERNAL-BOUNDARY
    uri))

(defun agent-repl--frontend-webview-navigate-widget (xwidget uri)
  "External-boundary wrapper: navigate XWIDGET to URI.
Distinct from `agent-repl--frontend-webview-reload-widget', which can
only re-fetch the address the page already carries: a page running a
SUPERSEDED bundle must be sent to a DIFFERENT address, because the build
identity is folded into the URL precisely so a cache cannot answer a new
build out of an old one \(`agent-repl--frontend-workspace-url').
Re-navigating such a page to its own URI would hand it the same stale
bundle back.  Signals on an empty URI rather than navigating a webview
to nothing.  Body does nothing but the external calls; tests mock via
`cl-letf'.  Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (when (or (null uri) (string-empty-p uri))
    (error "agent-repl: refusing to navigate webview to an empty URI (xwidget=%S)" xwidget))
  (xwidget-webkit-goto-uri xwidget uri) ;; ALLOW-EXTERNAL-BOUNDARY
  uri)

(defun agent-repl--frontend-webview-uri (xwidget)
  "External-boundary wrapper: return the URI XWIDGET is currently showing.
READ-ONLY, and deliberately separate from
`agent-repl--frontend-webview-reload-widget', which reads the same URI
only to navigate back to it: the rescue command has to know WHERE a
webview went before deciding whether to act, and asking a navigating
wrapper would mean navigating to find out.  Body does nothing but the
external call; tests mock via `cl-letf'.  Registered in
`agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (xwidget-webkit-uri xwidget)) ;; ALLOW-EXTERNAL-BOUNDARY

;;;; ---- Page views: the zettel-emacs primitives ---------------------------------
;;
;; EACH WORKSPACE PAGE IS A WEB VIEW OF ITS OWN (webhost.el), and Emacs keeps
;; every one live by giving it a view in the frame's window the moment it is
;; created, hidden until shown: WebKit freezes a web view in no window.  The
;; three wrappers below are the zettel-emacs primitives that do it
;; (`xwidget-agent-repl-pages'), each an external boundary the tests mock.

(defun agent-repl--frontend-attach-hidden (xw window)
  "External-boundary wrapper: give XW a hidden view in WINDOW's frame.
WebKit then runs XW's page as visible before it is ever drawn, and a later
redisplay of XW in WINDOW reuses the view.  Signals when XW is shown in
another window.  Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (xwidget-webkit-attach-hidden xw window)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-webview-process-id (xw)
  "External-boundary wrapper: the pid of XW's WebKit web content process.
Nil before the view has a process.  Registered in
`agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (xwidget-webkit-process-id xw)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-delete-dead-views (xw)
  "External-boundary wrapper: delete every view of XW whose window is dead.
Answers how many it deleted.  A deleted window leaves its views behind until
`xwidget-delete-zombies' runs, and Emacs refuses to attach XW anywhere else
while one stands.  Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (let ((deleted 0))
    (dolist (view xwidget-view-list) ;; ALLOW-EXTERNAL-BOUNDARY
      (when (and (eq (xwidget-view-model view) xw) ;; ALLOW-EXTERNAL-BOUNDARY
                 (not (window-live-p (xwidget-view-window view)))) ;; ALLOW-EXTERNAL-BOUNDARY
        (delete-xwidget-view view) ;; ALLOW-EXTERNAL-BOUNDARY
        (setq deleted (1+ deleted))))
    deleted))

(defun agent-repl--frontend-widget-view-window (xw)
  "External-boundary wrapper: a live window holding a view of XW, or nil.
A view stays in its window while hidden, so nil means XW is in no window,
where WebKit freezes it.  Registered in
`agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (seq-find (lambda (window) (xwidget-view-lookup xw window)) ;; ALLOW-EXTERNAL-BOUNDARY
            (window-list-1 nil 'nomini t)))

;;;; ---- Webview buffer adoption ----------------------------------------------

(defvar agent-repl-frontend-webview-adopt-hook nil
  "Hook run with the freshly adopted webview buffer CURRENT.

The seam for anything that must decorate the OUTPUT buffer specifically.
`agent-repl--frontend-adopt-webview-buffer' is the one place every mount
site passes through, and the input buffer never passes through it at
all, so a consumer registered here reaches the output window and only
the output window.

Consumers run inside `with-current-buffer' and must not signal: an error
here would abort a webview mount, which is a far worse outcome than a
missing decoration.")

(defun agent-repl--frontend-adopt-webview-buffer (buf name owner)
  "Make webview BUF an agent-repl panel called NAME owned by OWNER, and return it.
Every mount site (the workspace gui panel) adopts its webview through
here, so the four properties that make a webview OURS never drift
apart:
  - the buffer name is pinned via the buffer-local
    `xwidget-webkit-buffer-name-format' (itself the fixed NAME, with no
    %-constructs), so the webapp's `document.title' changes never rename it;
  - `xwidget-webkit-mode's \"WebKit: <title>\" header-line is cleared,
    since the webview is a panel, not a browser;
  - `agent-repl--owning-workspace' records OWNER, the workspace name whose
    REPL this webview shows.

OWNER is REQUIRED, not optional: the ownership stamp is what every
owner-keyed predicate reads, and the one that matters most is
`agent-repl--foreign-owned-buffer-p' — the screen
`agent-repl--clean-frame-foreign-windows' uses to decide which windows a
workspace may tear down.  An unstamped webview reads as owned by nobody,
so a background panel build was free to take the window the user was
watching ANOTHER workspace's page in and mount its own page there.
Passing the owner at the sole adoption chokepoint is what makes an
unowned workspace webview unrepresentable rather than merely unlikely."
  (with-current-buffer buf
    (setq-local agent-repl--owning-workspace owner)
    (setq-local xwidget-webkit-buffer-name-format name)
    (setq-local header-line-format nil)
    (setq-local mode-line-format nil)
    (rename-buffer name t)
    ;; Last, so consumers see a fully adopted buffer (final name, mode armed).
    ;; Wrapped because a decoration that fails must not cost the user a
    ;; webview; the failure is surfaced through the log rather than swallowed.
    (condition-case err
        (run-hooks 'agent-repl-frontend-webview-adopt-hook)
      (error
       (agent-repl--warn owner "frontend webview adopt-hook failed buffer={buffer} err={err}"
                        :buffer name :err (prin1-to-string err)))))
  buf)

(defun agent-repl--frontend-rename-webview (ws)
  "Give WS's webview the name and owner of WS, and return the buffer.
A renamed workspace keeps its webview, which still wears the OLD name and
owner.  Every panel predicate reads the workspace out of a panel's name
\(`agent-repl--extract-panel-id'), so the window-change sweep took the
current workspace's own webview for another workspace's orphan and
deleted it, the layout reconciler showed it again, and the two looped
forever.  Nil when WS has no live webview.  A name another buffer already
holds is an error, logged, and the webview keeps its name: a uniquified
name matches no panel pattern."
  (let ((buf (agent-repl--ws-get ws :frontend-buffer))
        (name (agent-repl--frontend-webview-buffer-name ws)))
    (cond
     ((not (buffer-live-p buf)) nil)
     ((equal (buffer-name buf) name) buf)
     ((get-buffer name)
      (agent-repl--error ws "elisp.frontend.webview-rename-target-taken ws={ws} buffer={buffer} target={target}"
                         :ws ws :buffer (buffer-name buf) :target name)
      nil)
     (t
      (let ((old (buffer-name buf)))
        (with-current-buffer buf
          (setq-local agent-repl--owning-workspace ws)
          (setq-local xwidget-webkit-buffer-name-format name)
          (rename-buffer name))
        (agent-repl--info ws "elisp.frontend.webview-renamed ws={ws} from={from} to={to}"
                          :ws ws :from old :to name)
        buf)))))

(defun agent-repl--frontend-remap-stock-reload ()
  "Point this webview buffer's stock reload keys at our own reload command.

Run from `agent-repl-frontend-webview-adopt-hook' with the adopted
webview buffer current.  The stock `xwidget-webkit-history-reload' (bound
to \\`g' in `xwidget-webkit-mode-map') calls
`xwidget-webkit-back-forward-list', which is VOID in this Emacs build:
pressing the stock reload key in one of our panels signals \"Symbol's
function definition is void\" instead of reloading.  The sibling
`xwidget-webkit-reload' walks history at offset zero, which is also not
what a redeploy needs.

Both are remapped, buffer-locally, to
`agent-repl-frontend-reload-webview' — the command that re-navigates the
panel to its workspace URL, the correct reload after the daemon redeploys
the bundle.  A fresh keymap parented on the live local map carries the
remap, so ONLY our panels are affected; plain `xwidget-webkit-mode'
buffers elsewhere keep the stock (broken) bindings untouched, and every
other stock xwidget binding still resolves through the parent."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (current-local-map))
    (define-key map [remap xwidget-webkit-history-reload]
                #'agent-repl-frontend-reload-webview)
    (define-key map [remap xwidget-webkit-reload]
                #'agent-repl-frontend-reload-webview)
    (use-local-map map)))

(add-hook 'agent-repl-frontend-webview-adopt-hook
          #'agent-repl--frontend-remap-stock-reload)

;;;; ---- Copying the webview's highlighted text ------------------------------
;;
;; WHERE THE KEYS GO.  On the NS port the WKWebView's `keyDown:' override
;; (src/nsxwidget.m) evaluates the injected `xwHasFocus()' and FORWARDS
;; a plain key to Emacs unless an INPUT or TEXTAREA holds DOM focus.  A
;; reader who drag-selected feed text has focused neither, so `y' arrives
;; HERE, in the webview buffer's keymaps, and never reaches the page.  The
;; page cannot copy for it; Emacs must, and it writes the system clipboard
;; through `kill-new' (the kill ring's `interprogram-cut-function' end),
;; the same write every agent-repl copy command makes.
;;
;; `C-c' and Command-c (`s-c') never reach `keyDown:' while the web view
;; holds the keyboard: a Control or Command chord is a key equivalent,
;; which WKWebView's `performKeyEquivalent:' takes first and hands to the
;; page as a DOM keydown.  The page copies those two itself (webapp
;; src/copy.ts).  They arrive HERE only when Emacs's own view holds the
;; keyboard over the webview buffer (after a `C-g' in the page, say), so
;; they are bound here too.
;;
;; THE OWNER'S RULING (2026-10-02).  The three keys copy ONLY when the page
;; holds a NONEMPTY selection AND has focus (`document.hasFocus()'); in
;; every other case each key does exactly what it did before this mode
;; existed.  So all three are bound to ONE command,
;; `agent-repl-frontend-copy-selection', which asks the page and then
;; either copies or replays the key with this mode's map out of the way.
;;
;; THE ANSWER IS EMACS'S OWN MIRROR.  Each page pushes its selection, its
;; focus and its held response highlight to Emacs as they change (webapp
;; src/host/embed.ts), and so does the chrome view, so the copy command
;; decides at once from what Emacs holds (`agent-repl-webhost-selection'),
;; with no question to the page and nothing to wait on: the fall-through
;; happens before any key the reader types after it, by construction.

(defconst agent-repl--frontend-copy-keys '("y" "C-c" "s-c")
  "The keys that copy the webview's selection: vim's, the terminal's, macOS's.")

(defun agent-repl--frontend-fill-webview-map (map)
  "Bind the copy chords in MAP."
  (dolist (key agent-repl--frontend-copy-keys)
    (define-key map (kbd key) #'agent-repl-frontend-copy-selection)))

(defvar agent-repl-frontend-webview-mode-map (make-sparse-keymap)
  "Keymap of `agent-repl-frontend-webview-mode': the copy chords.")

(agent-repl-refill-keymap agent-repl-frontend-webview-mode-map
                          #'agent-repl--frontend-fill-webview-map)

(define-minor-mode agent-repl-frontend-webview-mode
  "Give an agent-repl webview its copy chords: `y', `C-c' and `s-c'.
Enabled on every webview the module adopts, and nowhere else, so plain
`xwidget-webkit-mode' browsing keeps its own bindings."
  :lighter nil
  :keymap agent-repl-frontend-webview-mode-map
  ;; Evil consults a minor mode's per-state maps only once
  ;; `evil-normalize-keymaps' has rebuilt the buffer's evil map list, and
  ;; enabling a minor mode does not trigger that.
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(defun agent-repl--frontend-webview-execute-script-value (xw script callback)
  "External-boundary wrapper: evaluate SCRIPT in widget XW, value to CALLBACK.
The raw read injection, and nothing else.  Callers go through
`agent-repl--frontend-webview-read-script', which owns the liveness and
callback invariants that keep this call from crashing Emacs; nothing else
may call this directly.  Body does nothing but the external call; tests
mock via `cl-letf'.
Registered in `agent-repl--external-boundary-functions'."
  (require 'xwidget)
  (xwidget-webkit-execute-script xw script callback)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun agent-repl--frontend-webview-read-script (buf script callback)
  "Evaluate SCRIPT in BUF's live webview, handing its value to CALLBACK.
The ONLY read channel Emacs has into a mounted webview.

CALLBACK MUST BE A SYMBOL NAMING A FUNCTION, AND THAT IS A CRASH
INVARIANT, NOT A STYLE RULE.  On the NS port
`xwidget-webkit-execute-script' hands the callback to
`nsxwidget_webkit_execute_script', which captures it BY VALUE into an
Objective-C block (src/nsxwidget.m) the garbage collector cannot see, and
roots it nowhere.  A freshly consed closure is collectable the moment
this returns, and WebKit's completion handler later resurrects the
dangling object into an input event: a use-after-free.  An interned
symbol is permanently rooted, so per-call context travels through SCRIPT
and comes back in the page's reply, never in a closure.

The widget is resolved through `agent-repl--frontend-webview-live-widget',
never the session fallback, so a read can reach neither a dead page nor
another buffer's.  Returns non-nil when the read was injected, and nil,
injecting nothing, when BUF holds no live webview."
  (unless (and callback (symbolp callback) (fboundp callback))
    (agent-repl--error agent-repl--owning-workspace
                       "elisp.frontend.read-script: refused callback={callback}" :callback (prin1-to-string callback))
    (error "agent-repl: webview read callback must name a function, got %S"
           callback))
  (when-let ((xw (agent-repl--frontend-webview-live-widget buf)))
    (agent-repl--frontend-webview-execute-script-value xw script callback)
    t))

(defun agent-repl--frontend-copy-decision (answer)
  "Decide what a copy key does given ANSWER, what the slot holds selected.
ANSWER is `agent-repl-webhost-selection''s, or nil with no slot standing.
Returns `copy' when the page holds a nonempty selection and has focus,
else `no-webview', `unfocused' or `empty', each a fall-through.  An
answer whose text is null is an invariant violation: signalled."
  (cond
   ((null answer) 'no-webview)
   ((not (plist-member answer :text))
    (error "agent-repl: the webview's selection answer carries no text: %S" answer))
   ((null (plist-get answer :text))
    (agent-repl--error agent-repl--owning-workspace
                       "elisp.frontend.copy-selection: the page has no selection object answer={answer}"
                       :answer (prin1-to-string answer))
    (error "agent-repl: the webview has no selection object"))
   ((not (plist-get answer :focused)) 'unfocused)
   ((string-empty-p (plist-get answer :text)) 'empty)
   (t 'copy)))

(defun agent-repl--frontend-copy-fall-through (keys mode)
  "Run KEYS as they would run without the copy chords.
KEYS are queued ahead of anything already queued, and the key sequence is
read and resolved with MODE, the minor mode that bound the copy chord,
bound off, so a prefix such as `C-c' completes with the reader's next key
exactly as it always did."
  (setq unread-command-events
        (append (listify-key-sequence keys) unread-command-events))
  (let* ((seq (cl-progv (list mode) (list nil)
                (read-key-sequence-vector nil)))
         (cmd (cl-progv (list mode) (list nil)
                (key-binding seq t))))
    (agent-repl--log agent-repl--owning-workspace
                     "elisp.frontend.copy-selection: fall-through keys={keys} command={command}"
                     :keys (key-description seq) :command (prin1-to-string cmd))
    (setq prefix-arg current-prefix-arg
          this-command (or cmd #'undefined))
    (command-execute (or cmd #'undefined) nil seq)))

(defun agent-repl-frontend-copy-selection ()
  "Copy the webview's highlighted text, or do what this key did before.
Bound to `y', `C-c' and Command-c (`s-c') in every agent-repl webview,
the ONE copy path for all three.  When the page holds a nonempty
selection and has focus, the text goes onto the kill ring and the
system clipboard through `kill-new'; otherwise the key runs as though
this binding did not exist.  See the commentary above for where the
selection is read from."
  (interactive)
  (let* ((ws agent-repl--owning-workspace)
         (keys (this-command-keys-vector))
         (answer (agent-repl-webhost-selection ws))
         (decision (agent-repl--frontend-copy-decision answer)))
    (agent-repl--log ws "elisp.frontend.copy-selection: keys={keys} decision={decision}"
                     :keys (key-description keys) :decision decision)
    (if (eq decision 'copy)
        (let ((text (plist-get answer :text)))
          (kill-new text)
          (agent-repl--user-message ws "copied %d characters from the webview"
                                    (list (length text))))
      (agent-repl--frontend-copy-fall-through keys 'agent-repl-frontend-webview-mode))))

(defun agent-repl--frontend-bind-evil-copy-keys (map keys command)
  "Bind each of KEYS (`kbd' strings) to COMMAND in MAP's Evil state maps.
Evil's state maps (`y' is `evil-yank' in normal state) outrank a plain
minor-mode map, so a copy chord must live in its mode's own state maps,
in every state the reader may be in."
  (dolist (state '(normal motion visual insert emacs))
    (dolist (key keys)
      (evil-define-key* state map (kbd key) command))))

(defun agent-repl--frontend-copy-bind-evil-keys ()
  "Plant the webview's copy chords in its mode map's Evil state maps."
  (agent-repl--frontend-bind-evil-copy-keys agent-repl-frontend-webview-mode-map
                                            agent-repl--frontend-copy-keys
                                            #'agent-repl-frontend-copy-selection))

(with-eval-after-load 'evil
  (agent-repl--frontend-copy-bind-evil-keys))

;; THE COMPOSER COPIES THE HELD RESPONSE HIGHLIGHT (owner request,
;; 2026-10-30).  Highlighting words of a final response moves the keyboard
;; to the composer, and WebKit drops the page's selection as the focus
;; leaves, but the page keeps the words highlighted (purple) until the
;; reader lets go of them.  So Command-c (`s-c') in the composer, with no
;; Emacs region active, copies those words: the page pushes them to Emacs,
;; which holds them as `held' beside the selection
;; (`agent-repl-webhost-selection').  With
;; a region, or no words held, `s-c' does what it did before, through the
;; same fall-through as the webview's chords.

(defun agent-repl--frontend-held-copy-decision (answer)
  "Decide what the composer's `s-c' does given ANSWER, what the slot holds.
Returns `copy' when the shown page holds highlighted words, else
`no-webview' or `none', each a fall-through."
  (cond
   ((null answer) 'no-webview)
   ((let ((held (plist-get answer :held)))
      (and (stringp held) (not (string-empty-p held))))
    'copy)
   (t 'none)))

(defun agent-repl-frontend-copy-held ()
  "Copy the words the webview holds highlighted, or do what this key did before.
Bound to Command-c (`s-c') in the composer.  An active region is Emacs's
own to copy, so the key falls through at once.  Otherwise words of a final
response the workspace's page holds highlighted, as Emacs mirrors them
\(`agent-repl-webhost-selection'), go onto the kill ring and the system
clipboard through `kill-new'."
  (interactive)
  (let* ((ws (agent-repl--ws-current-name))
         (keys (this-command-keys-vector)))
    (if (use-region-p)
        (progn
          (agent-repl--log ws "elisp.frontend.copy-held: keys={keys} decision=region"
                           :keys (key-description keys))
          (agent-repl--frontend-copy-fall-through keys 'agent-repl-frontend-composer-copy-mode))
      (let* ((answer (agent-repl-webhost-selection ws))
             (decision (agent-repl--frontend-held-copy-decision answer)))
        (agent-repl--log ws "elisp.frontend.copy-held: keys={keys} decision={decision}"
                         :keys (key-description keys) :decision decision)
        (if (eq decision 'copy)
            (let ((text (plist-get answer :held)))
              (kill-new text)
              (agent-repl--user-message ws "copied %d highlighted characters from the webview"
                                        (list (length text))))
          (agent-repl--frontend-copy-fall-through
           keys 'agent-repl-frontend-composer-copy-mode))))))

(defun agent-repl--frontend-fill-composer-copy-map (map)
  "Bind Command-c (`s-c') in MAP to the held-highlight copy."
  (define-key map (kbd "s-c") #'agent-repl-frontend-copy-held))

(defvar agent-repl-frontend-composer-copy-mode-map (make-sparse-keymap)
  "Keymap of `agent-repl-frontend-composer-copy-mode': Command-c.")

(agent-repl-refill-keymap agent-repl-frontend-composer-copy-mode-map
                          #'agent-repl--frontend-fill-composer-copy-map)

(define-minor-mode agent-repl-frontend-composer-copy-mode
  "Give the composer Command-c (`s-c') for the webview's held highlight.
Enabled in every composer (`agent-repl-input-mode-hook')."
  :lighter nil
  :keymap agent-repl-frontend-composer-copy-mode-map
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(defun agent-repl--frontend-composer-copy-bind-evil-keys ()
  "Plant the composer's Command-c in its copy mode map's Evil state maps."
  (agent-repl--frontend-bind-evil-copy-keys agent-repl-frontend-composer-copy-mode-map
                                            '("s-c")
                                            #'agent-repl-frontend-copy-held))

(with-eval-after-load 'evil
  (agent-repl--frontend-composer-copy-bind-evil-keys))

(add-hook 'agent-repl-input-mode-hook #'agent-repl-frontend-composer-copy-mode)

;; FEED TEXT ZOOM in the webview too (owner request, 2026-10-06): `C-+' / `C--'
;; zoom the feed whichever of the two windows holds the keyboard.
(agent-repl-bind-feed-zoom-keys agent-repl-frontend-webview-mode-map)
(with-eval-after-load 'evil
  (agent-repl-bind-feed-zoom-keys agent-repl-frontend-webview-mode-map))

(add-hook 'agent-repl-frontend-webview-adopt-hook
          #'agent-repl-frontend-webview-mode)


(defun agent-repl--frontend-ensure-webview-buffer (ws)
  "Return WS's live webview slot, and hold WS's page in a view of its own.
Reuses the recorded `:frontend-buffer' while it is live, and otherwise
creates the slot (`agent-repl--frontend-make-slot-buffer') displaying
what WS's slot shows now (`agent-repl-webhost-slot-xwidget').  A freshly
made slot is handed to
`agent-repl--frontend-adopt-webview-buffer', which pins its name, drops the
browser header-line, and arms the copy chords, and is told the input
window's background its page's gate wears.

Either way WS's page is held
\(`agent-repl-page-unload-load') when it is wanted
\(`agent-repl-page-unload-wanted-p': unless cold-gated or dormant), which is
idempotent: a page already held at WS's URL is left alone, so this is safe
on every open and show.  A slot that is not wanted is made with no page.

Whichever buffer is returned, its `default-directory' is realigned to WS's
project root via `agent-repl--align-buffer-to-ws-dir', so `SPC .' from the
webview window resolves against the worktree the REPL is attached to."
  ;; THE MOUNT IS ONE STEP, NOT THREE.  Creating the slot, adopting it
  ;; (name pinned, header-line dropped, chords armed) and binding it to the
  ;; workspace are what makes a slot belong to WS.  A `C-g' landing between
  ;; them leaves a slot no workspace holds -- invisible to `gui-kill' -- or
  ;; an adopted-but-unbound slot the next open makes a SECOND one beside.
  ;; Quit is held off until the registry names the buffer it just created,
  ;; through `agent-repl--with-deferred-quit' so the deferral is recorded.
  (let* ((existing (agent-repl--ws-get ws :frontend-buffer))
         (fresh (not (buffer-live-p existing)))
         (buf (if (not fresh)
                  (progn
                    (agent-repl--log ws "ensure-webview: outcome=reused buf={buf}"
                                     :buf (buffer-name existing))
                    existing)
                (agent-repl--with-deferred-quit "frontend-ensure-webview"
                  (let* ((xw (agent-repl-webhost-slot-xwidget ws))
                         (name (agent-repl--frontend-webview-buffer-name ws))
                         (buf (agent-repl--frontend-make-slot-buffer name xw)))
                    (agent-repl--frontend-adopt-webview-buffer buf name ws)
                    (agent-repl--ws-put ws :frontend-buffer buf)
                    (agent-repl--info ws "elisp.frontend.slot-mounted ws={ws} buffer={buffer}" :ws ws :buffer name)
                    buf)))))
    ;; A PAGE IS LOADED FOR A WORKSPACE HELD HERE, which the daemon calls
    ;; visible, only while it is wanted: a cold-gated or dormant one's slot
    ;; is made with no page, and its show loads it or holds it back
    ;; (`agent-repl-page-unload-note-shown').
    (when (agent-repl-page-unload-wanted-p ws)
      (agent-repl-page-unload-load ws 'slot))
    (agent-repl--align-buffer-to-ws-dir buf ws)
    buf))

;;;; ---- Placement ---------------------------------------------------------------

(defun agent-repl--frontend-largest-main-area-window ()
  "Return the largest live non-side window of the selected frame.
Used as the parent to split a host out of when every main-area window
is dedicated.  Side windows are excluded because splitting one keeps
the child inside the side-window tree, which is not the main area.
Returns nil only when the frame carries no non-side window at all."
  (car (sort (seq-remove #'agent-repl-window--side-window-p
                         (window-list nil 'no-minibuffer))
             (lambda (a b)
               (> (* (window-total-height a) (window-total-width a))
                  (* (window-total-height b) (window-total-width b)))))))

(defun agent-repl--frontend-main-area-window ()
  "Return a live, UNDEDICATED main-area window able to host the webview.
`window-main-window' can return an INTERNAL window when the main area
is split, and `select-window' on an internal window errors — so walk
the frame's live windows and take the first that is neither a side
window nor DEDICATED (a dedicated window rejects `set-window-buffer',
and the workspace's own hardened input panel is exactly such a window).

When NO undedicated candidate exists, a host is MADE by splitting the
frame's largest main-area window.  This is the routine shape on a
workspace switch, not an exotic one: `agent-repl--maybe-autoselect-input'
leaves the previous workspace's input panel selected, and that panel is
hardened dedicated — so the frame can genuinely be all-dedicated at
mount time.  The old fallback returned `(selected-window)' WITHOUT
re-checking dedication, handed that dedicated window to
`set-window-buffer', and the mount died with \"Window is dedicated
to ...\" — the new workspace's webview never appeared.

Splitting is deliberately preferred over lifting the dedication: the
child of a split is undedicated and unhardened even when its parent is
dedicated and size-fixed, so a host is obtained without ever clearing
a dedication some other workspace's panel recipe set.  The stale-input
reclaim in `agent-repl--frontend-display-webview' does unharden, but
only ever the CALLING workspace's own input window."
  (or (seq-find (lambda (win)
                  (and (not (agent-repl-window--side-window-p win))
                       (not (window-dedicated-p win))))
                (window-list nil 'no-minibuffer))
      (let* ((ws (agent-repl--ws-current-name))
             (parent (or (agent-repl--frontend-largest-main-area-window)
                         (selected-window)))
             (host (split-window parent nil 'below)))
        (agent-repl--log ws
                         "frontend-main-area-window: no undedicated host; split parent={parent} host={host}"
                         :parent (prin1-to-string parent) :host (prin1-to-string host))
        host)))

(defun agent-repl--frontend-display-webview (ws buf)
  "Display BUF as the workspace's frontend view filling the frame's main area.
When the webview/input panels are visible they are HIDDEN first through
the module's own path (`agent-repl--hide-panels') rather than swapped
under: replacing the buffer of the strongly-dedicated output window
would (a) leave the input panel orphaned for the sync-panels sweep to
reap and (b) break the next display against the still-dedicated
window.  The webview then takes a live main-area window, and — since
fullscreen is the sole display format — every OTHER main-area window is
cleared \(`agent-repl--clear-main-area-for-panels', side windows
excluded), so the webview + input panels end up the only main-area
windows.
Without the clear, whatever the frame carried before the mount (magit,
the dashboard, a previous workspace's leftovers) stayed up beside the
panels — the extra-windows-on-first-switch bug."
  (agent-repl--log ws "display-webview: begin buf={buf} panels-visible={panels_visible}"
                   :buf (buffer-name buf) :panels_visible (agent-repl--panels-visible-p))
  (when (agent-repl--panels-visible-p)
    (agent-repl--log ws "display-webview: hiding agent panels first")
    (agent-repl--hide-panels))
  (let* ((input-buf (agent-repl--ensure-input-buffer ws))
         (stale-input-win (get-buffer-window input-buf)))
    ;; A surviving input window from a previous webview mount (the
    ;; webview died or was rebound, or the workspace's saved layout kept
    ;; only its composer) is dedicated, so it can neither host the
    ;; webview nor be left to shadow the host search — remove it and
    ;; rebuild the canonical layout from scratch.  When it cannot be
    ;; deleted — the frame's sole window, or its MAIN window beside the
    ;; sidebar (`agent-repl-window--deletable-p') — reclaim it as the host
    ;; by lifting the composer's locks instead (`agent-repl-window--unharden').
    (when (window-live-p stale-input-win)
      (let ((deletable (agent-repl-window--deletable-p stale-input-win)))
        (agent-repl--info ws "elisp.frontend.display-webview-stale-input ws={ws} window={window} outcome={outcome}"
                          :ws ws :window stale-input-win :outcome (if deletable "deleted" "reclaimed-as-host"))
        (if deletable
            (delete-window stale-input-win)
          (agent-repl-window--unharden stale-input-win))))
    ;; Save the pre-panel layout before mounting: the gui hide/close
    ;; paths restore it, which is what removes BOTH gui windows
    ;; (deleting them directly is impossible once the input window is
    ;; the frame's sole survivor).
    ;;
    ;; What is skipped is a mount that still COVERS THE FRAME: a re-show
    ;; over standing panels, or the reconciler remounting over the
    ;; remains of the pair.  In both the layout already saved is the one
    ;; underneath, and clobbering it would lose the user's real
    ;; pre-panel frame.
    ;;
    ;; Anything else on the frame means the saved configuration no
    ;; longer describes it — `delete-other-windows' from the composer
    ;; leaves the delete-protected composer alone with a landing-era
    ;; configuration behind it, and the user then builds their own
    ;; windows on top — so it is REPLACED here by the layout actually
    ;; being covered now.  Keeping it instead is what used to make the
    ;; next close restore the landing over the user's own windows.  The
    ;; same rule reads the key on the restore side
    ;; (`agent-repl--fullscreen-config-stale-p').
    ;;
    ;; Saved AFTER the stale-input-window reclaim above so a leftover
    ;; composer window is not baked into the layout a later close
    ;; restores.
    (agent-repl--save-pre-panel-layout ws "display-webview")
    (let ((win (agent-repl--frontend-main-area-window)))
      (select-window win)
      (agent-repl--clear-main-area-for-panels)
      ;; Re-validate the host between the clear and the mount.
      ;; `--clear-main-area-for-panels' keeps `(selected-window)'
      ;; unconditionally, so whatever WIN is at this point is what
      ;; `set-window-buffer' gets — and a dedicated WIN is precisely
      ;; how the mount used to die ("Window is dedicated to ...")
      ;; when a foreign workspace's hardened input panel was
      ;; selected.  `--frontend-main-area-window' now guarantees an
      ;; undedicated host, so neither branch below should ever fire;
      ;; they exist so a regression surfaces as a named failure
      ;; instead of a raw dedication error from deep inside redisplay.
      (unless (window-live-p win)
        (error "agent-repl--frontend-display-webview: host window died during main-area clear (ws=%s)"
               ws))
      (when (window-dedicated-p win)
        (agent-repl--warn ws
                          "display-webview: host window {win} still dedicated to {buffer} after clear; reclaiming"
                          :win (prin1-to-string win) :buffer (buffer-name (window-buffer win)))
        (set-window-dedicated-p win nil))
      (set-window-buffer win buf)
      ;; THE COMPOSER IS OFF SCREEN HERE EITHER WAY: a standing gate is
      ;; admitted into its slot, and one no longer standing is withdrawn
      ;; before the composer below is laid out.
      (agent-repl-window-sync-gate-admission ws)
      (if (agent-repl-input-hidden-p ws)
          ;; A STANDING GATE HIDES THE INPUT WINDOW: its answer replaces
          ;; the composer, and the webview, filling the input's space,
          ;; draws the gate at the bottom at the input's height, as just
          ;; admitted (webapp/src/host/gate.ts).  The view is where
          ;; the user lands.
          (progn
            (select-window win)
            (agent-repl--info ws "display-webview: mounted webview-window={webview_window} input-hidden-by-gate=t"
                              :webview_window win))
      ;; Hybrid UI: the classic input panel sits below the webview,
      ;; hardened with the panel recipe (dedicated,
      ;; delete-protected, mini-window-shrink-proof).
      ;; Focus lands there — typing is the whole point of the panel.
      ;;
      ;; The composer's height is the frame's, not this window's: it
      ;; comes from `agent-repl-window--input-height', which derives it
      ;; once per frame geometry.  Splitting by a fraction of WIN — what
      ;; this did — made the height depend on what the frame looked like
      ;; at the instant of the mount, so workspaces disagreed with each
      ;; other and a remount changed one workspace's composer under the
      ;; user.  The resize after the split is the check that the frame
      ;; granted the lines the split asked for.  The height is not
      ;; locked, so the owner can resize the composer by hand
      ;; (window-sizes.el stores it).
      (let* ((height (agent-repl-window--input-height (window-frame win) ws))
             (input-win (split-window win (- height) 'below))
             (actual-height nil))
        (set-window-buffer input-win input-buf)
        (setq actual-height (agent-repl-window--apply-height input-win height ws))
        (agent-repl-window--harden input-win
                                   :dedicate       t
                                   :delete-protect t
                                   :preserve-size  'height)
        ;; No size-fix: the user resizes the composer (window-sizes.el stores it).
        (agent-repl-window-sizes-note 'input input-win)
        (select-window input-win)
        (agent-repl--log ws "display-webview: mounted webview-window={webview_window} input-window={input_window} input-height={input_height}"
                         :webview_window win :input_window input-win :input_height actual-height))))
    ;; THE SIDEBAR STANDS BESIDE THE PANELS, in a full-height window of its
    ;; own at the frame's left edge (sidebar-view.el).  One for every
    ;; workspace: a switch leaves the standing one where it is.
    (agent-repl-sidebar-view-show))
  buf)

;;;; ---- Entry point ----------------------------------------------------------------

(defun agent-repl--gui-open (ws)
  "The gui frontend's open capability (registry `:open-fn').
Mounts WS's webview at its URL and places it over the input panel.

THERE IS NO SESSION TO ENSURE.  The daemon starts or revives a
workspace's session implicitly, and the page connects to whatever state
the workspace is in and draws it honestly, so the mount waits on
nothing.  What it does need is WS's ref — the URL is built from it —
which the roster supplies the moment the workspace exists.

The mount runs through `agent-repl--call-in-background-workspace', which
activates WS for the duration of the display and restores the caller's
focus afterward: `--display-webview' deletes and re-lays the frame's
main-area windows, so a mis-anchored mount would evict the looked-at
workspace's layout.  The anchor is inert when WS is already current.

A mount the anchor HOLDS for an active minibuffer answers `:pending': the
display, and the placeholder's finish with it, run once the minibuffer
has exited, so the open still owns its own outcome."
  (agent-repl--log ws "elisp.frontend.gui-open: begin ws={ws}" :ws ws)
  (agent-repl--frontend-require-xwidget ws)
  (agent-repl--frontend-validate-for-ws 'gui ws)
  (agent-repl--open-progress-note ws :acked)
  (let ((outcome
         (agent-repl--call-in-background-workspace
          ws
          (lambda ()
            (let ((buf (agent-repl--frontend-ensure-webview-buffer ws)))
              (agent-repl--frontend-display-webview ws buf)
              ;; The real panel is on the frame; the placeholder has nothing left
              ;; to say and goes away in the same call that replaced it.
              (agent-repl--open-progress-finish ws)
              (agent-repl--info ws "elisp.frontend.gui-open: displayed ws={ws} buffer={buffer}"
                                :ws ws :buffer (and (buffer-live-p buf) (buffer-name buf)))
              buf)))))
    (if (eq outcome :held) :pending outcome)))

(defun agent-repl--gui-boot (ws &optional _project-dir-hint _active-env-hint)
  "The gui frontend's boot capability (registry `:boot-fn').
Pre-creates WS's page in the BACKGROUND — no window is touched, because
the birth and restore paths run in the CALLER's frame and mounting a
webview here would evict the user's windows.  The view arrives later,
when the user switches to WS and the `:pending-show-panels' drain shows
it through the frontend.

NO LOCAL STATE IS WRITTEN and no session is started: both are the
daemon's, and a colour or a session Emacs invented here would be a
second answer that outlives the daemon's own.

The hints are unused: the gui reads WS's directory from its ref."
  (agent-repl--frontend-validate-for-ws 'gui ws)
  (agent-repl--log ws "elisp.frontend.gui-boot: begin ws={ws}" :ws ws)
  (agent-repl--frontend-precreate-webview ws))

(defun agent-repl--frontend-precreate-webview (ws)
  "Create WS's webview buffer WITHOUT displaying or selecting it.
The non-displaying twin of `agent-repl--gui-open': it stops at the mount
\(`agent-repl--frontend-ensure-webview-buffer'), never reaching
`agent-repl--frontend-display-webview'.  The frame's windows and the
current perspective are therefore untouched — the buffer simply exists,
addressed at the served bundle.

WHY EAGERLY.  Mounting a WKWebView and loading the webapp is the slow
part of opening a workspace, and doing it at first look puts that cost
in front of the user every time.  Pre-creation is blessed performance
machinery, and it is STAGGERED (webview-recovery.el) so a link-up does
not mount every workspace at once.

Returns `:created' when a mount happened and nil when WS is not entitled
to one; the refusals are preconditions, not failures (see
`agent-repl--frontend-precreate-refusal')."
  (let ((refusal (agent-repl--frontend-precreate-refusal ws)))
    (if refusal
        (progn
          (agent-repl--log ws "elisp.frontend.precreate: skipped ws={ws} reason={reason}" :ws ws :reason refusal)
          nil)
      (agent-repl--log ws "elisp.frontend.precreate: begin ws={ws}" :ws ws)
      (agent-repl--frontend-precreate-mount ws)
      :created)))

(defun agent-repl--frontend-precreate-mount (ws)
  "Make WS's webview slot and page without displaying them; return the slot.
The slot is attached to WS's perspective directly, so it is born into WS's
buffers rather than whichever perspective is current, and no window and no
perspective is touched: making a slot creates no native view, so there is
nothing to anchor."
  (let ((buf (agent-repl--frontend-ensure-webview-buffer ws)))
    (when-let ((persp (agent-repl--ws-resolve-persp ws)))
      (agent-repl--ws-add-buffer buf persp nil))
    (agent-repl--log ws "elisp.frontend.precreate: mounted ws={ws} buffer={buffer}"
                     :ws ws :buffer (and (buffer-live-p buf) (buffer-name buf)))
    buf))

(defun agent-repl--frontend-precreate-refusal (ws)
  "Return the keyword naming why WS may NOT be pre-created, or nil when it may.

THE ONE eligibility answer, shared by the mount
\(`agent-repl--frontend-precreate-webview') and the pre-creation queue
\(`agent-repl--webview-precreate-needed-p') so the two can never
disagree about which workspaces are owed a page.

Refusals, all preconditions rather than failures:

  - `:not-live'          a dead or killed workspace;
  - `:not-gui'           a workspace whose frontend is not the web gui;
  - `:no-ref'            no `WorkspaceRef' yet, so no URL exists to
                         mount — the roster has not reached this
                         workspace, and a guessed URL is not an option;
  - `:already-mounted'   a live webview buffer already exists (this is
                         what makes pre-creation idempotent);
  - `:no-xwidget'        an Emacs with no xwidget support has no webview
                         to make;
  - `:no-page-views'     an Emacs without zettel-emacs's page view
                         primitives cannot keep a page live
                         \(`agent-repl--frontend-page-views-available-p')."
  (cond
   ((not (agent-repl--ws-live-p ws)) :not-live)
   ((not (agent-repl--ws-gui-frontend-p ws)) :not-gui)
   ((null (and (fboundp 'agent-repl-host-ref) (agent-repl-host-ref ws))) :no-ref)
   ((buffer-live-p (agent-repl--ws-get ws :frontend-buffer)) :already-mounted)
   ((not (agent-repl--frontend-xwidget-available-p)) :no-xwidget)
   ((not (agent-repl--frontend-page-views-available-p)) :no-page-views)))

(defun agent-repl--frontend-page-host-label (id)
  "Return the DNS label that names workspace ID's page host.
A real workspace id is already a valid label (lowercase hex), and is used
as is so the host reads as the workspace in any log.  Anything else is
hashed, because the label only has to be STABLE and DISTINCT per
workspace — it is never parsed back into an id."
  (if (string-match-p "\\`[a-z0-9-]\\{1,60\\}\\'" id)
      id
    (substring (secure-hash 'sha1 id) 0 16)))

(defun agent-repl--frontend-page-origin (ws conn)
  "Return the origin WS's page is served from over CONN, or signal.

  http://ws-<id>.localhost:<daemon port>

EACH WORKSPACE'S PAGE GETS A HOST OF ITS OWN, and that is what keeps the
page's requests moving.  WebKit caps HTTP/1.1 at six connections PER
HOST, and the cap is shared by every page of that host in the one
networking process — not per page.  Each page holds exactly one standing
stream (`WatchPage'), so six pages on the daemon's bare address pinned
all six connections, and every later request from every page — its log
forwarding, its cold-gate answer, every unary verb — queued forever with
nothing on the wire and no error.  A host per workspace gives each page
its own six, which is what the one-stream-per-page rule was written
assuming.

`*.localhost' resolves to loopback in WebKit (RFC 6761), the daemon does
not check the Host header, and the page addresses the daemon through its
own origin, so nothing but this string changes.  The daemon's address
must be loopback: a `localhost' name for any other host would address
this machine instead."
  (let* ((address (agent-repl-connect-connection-address conn))
         (colon (and address (string-match ":\\([0-9]+\\)\\'" address)))
         (host (and colon (substring address 0 (match-beginning 0))))
         (port (and colon (match-string 1 address)))
         (ref (and (fboundp 'agent-repl-host-ref) (agent-repl-host-ref ws))))
    (unless (and host (member host '("127.0.0.1" "localhost")))
      (agent-repl--fatal ws "elisp.frontend.page-origin: the daemon address {address} is not a loopback host:port" :address (prin1-to-string address)))
    (unless ref
      (agent-repl--fatal ws "elisp.frontend.page-origin: no ref for ws={ws}" :ws ws))
    (format "http://ws-%s.localhost:%s"
            (agent-repl--frontend-page-host-label (plist-get ref :id)) port)))

(defun agent-repl-frontend-webview-url (ws)
  "Return the webapp URL WS's webview loads.

  http://ws-<id>.localhost:<daemon port>/?workspace=<id>&dir=<dir>&editor=<editor>&log_level=<level>

The host is the workspace's own (`agent-repl--frontend-page-origin' says
why); the port is the owning daemon's.

THE WORKSPACE VALUES COME FROM THE WorkspaceRef VERBATIM — the one the daemon
minted and handed back (RegisterWorkspace's answer, or the roster) —
URL-encoded and nothing else.  The id is opaque and compared byte-wise,
so it is echoed, never constructed from a path; the dir rides along for
display and for opening files, and is likewise never parsed.

THE LOG LEVEL IS THE ONE PIECE OF DAEMON CONFIGURATION THAT RIDES THE URL.
JavaScript cannot read the daemon process's environment, so the host carries
the effective `AGENT_REPL_LOG_LEVEL' into the page's boot address.  An unset
variable becomes the logging contract's explicit `info' default; an invalid
present value fails before the webview is created.  A level other than
`info' is a window, so it rides with `&log_level_until=<unix seconds>', its
end: a page reloaded from that address after the window ends boots at info.

THE EDITOR IS THIS EMACS PROCESS'S IDENTITY (`agent-repl-editor-instance'),
which the page states unchanged on its own stream
\(WorkspacePageDocument.editor), so the daemon counts the page's view
against this editor's own reports of it and never another editor's.  No
daemon knows which Emacs loaded a page, so only the URL can carry it.

Nothing else rides the URL.  There is no composer flag (the webapp runs
composer-less unless `&composer=1', which only dev mode and the webapp's
own tests use) and no parent_ws (the daemon resolves and draws
parentage).  A query parameter here would be a second, drifting channel
for facts the daemon already pushes.

The ADDRESS is the address of the connection that owns WS
\(`agent-repl-host-page-conn'), not a global one: during a daemon handover a
workspace's webview must load from whichever daemon currently owns it, and
a detached workspace's from the live daemon its walk is re-attaching it to.

Signals through `agent-repl--fatal' when WS has no ref or no connection:
a URL invented without either would address the wrong daemon or the
wrong workspace, and a webview pointed at the wrong workspace is worse
than no webview."
  (let ((ref (and (fboundp 'agent-repl-host-ref) (agent-repl-host-ref ws)))
        (conn (and (fboundp 'agent-repl-host-page-conn) (agent-repl-host-page-conn ws))))
    (unless ref
      (agent-repl--fatal ws "elisp.frontend.webview-url: no ref for ws={ws}" :ws ws))
    (unless conn
      (agent-repl--fatal ws "elisp.frontend.webview-url: no connection for ws={ws}" :ws ws))
    (let* ((level (agent-repl--frontend-log-level ws))
           (url (format "%s/?workspace=%s&dir=%s&editor=%s&log_level=%s%s"
                        (agent-repl--frontend-page-origin ws conn)
                        (url-hexify-string (plist-get ref :id))
                        (url-hexify-string (plist-get ref :dir))
                        (url-hexify-string (agent-repl-editor-instance))
                        (url-hexify-string (symbol-name (plist-get level :level)))
                        (if-let ((until (plist-get level :until)))
                            (format "&log_level_until=%d" until)
                          ""))))
      (agent-repl--log ws "elisp.frontend.webview-url: ws={ws} url={url}" :ws ws :url url)
      url)))

;; THERE IS NO WEBVIEW RETARGETING.  The URL addresses the WORKSPACE, so a
;; session rotating, being superseded or being re-created under this view
;; leaves the URL naming the same thing, and the page re-reads the change off
;; the daemon's pushed views on its own connection.  A webview is BOUND TO ITS
;; WORKSPACE BUFFER FOR LIFE.

(defun agent-repl-frontend-reload-webview (&optional ws)
  "Load WS's page again at its URL now, against the daemon that owns WS.

The reaction to a workspace moving daemons (a handover re-points its
page at the new address) and the interactive `SPC o l'.  The host
re-points the page when its URL moved and reloads it in place otherwise
\(`agent-repl-webhost-reload-page'); the slot is untouched.  A deploy's
`reload_webapp' push reloads the whole host instead
\(`agent-repl-frontend-reload-webapp').

WS defaults to the current workspace.  Returns WS's workspace id on
success and nil when WS has no live slot -- a workspace with no page has
nothing to reload, and its next open mounts fresh."
  (interactive)
  (let* ((ws (or ws (agent-repl--ws-current-name)))
         (buf (and ws (agent-repl--ws-get ws :frontend-buffer))))
    (cond
     ((null ws)
      (user-error "agent-repl: no current workspace"))
     ((not (buffer-live-p buf))
      (agent-repl--log ws "elisp.frontend.reload-webview: skipped ws={ws} reason=no-live-webview" :ws ws)
      nil)
     ;; AN UNLOADED PAGE IS NOT LOADED BY A RELOAD.  Its slot stands with no
     ;; page, and its next load reads the URL then, so there is nothing to
     ;; re-point.  Re-pointing it loaded it: a handover re-points every
     ;; workspace, and on 2026-11-10 21:43 that loaded 77 pages in ten seconds.
     ((not (agent-repl-webhost-has-page-p ws))
      (agent-repl--log ws "elisp.frontend.reload-webview: skipped ws={ws} reason=page-not-loaded" :ws ws)
      nil)
     (t
      (prog1 (agent-repl-webhost-reload-page ws)
        (agent-repl--info ws "elisp.frontend.reload-webview: reloaded ws={ws}" :ws ws))))))

(defun agent-repl-frontend-follow-dir-move (ws)
  "Re-point WS's held page at WS's URL now, after WS's directory moved.
A rename moves an open workspace's worktree (agentrepl.v1.SetWorkspaceName),
and the roster row that carries the new directory is what moves WS's ref
\(`agent-repl-host-take-ref').  The page's URL names the directory, and the
page echoes the ref it booted from on every call, so a page left at its
boot URL is refused `workspace_ref_mismatch' until something else reloads
it.  Regression, 2026-12-18 15:34Z: a renamed workspace's page kept the
old directory for eleven minutes, and the daemon refused all 272 of its
ClientLog records.

EVERY HELD PAGE IS RE-POINTED, SHOWN OR NOT: a page held without a slot
still makes calls, so this reads the webhost's hold rather than the slot
`agent-repl-frontend-reload-webview' reads.  A page not held has nothing
to re-point, and its next load reads the URL then.  Returns WS's page id
when it re-pointed one, and nil otherwise."
  (if (agent-repl-webhost-has-page-p ws)
      (prog1 (agent-repl-webhost-reload-page ws)
        (agent-repl--info ws "elisp.frontend.dir-move-followed: re-pointed ws={ws}" :ws ws))
    (agent-repl--log ws "elisp.frontend.dir-move-followed: skipped ws={ws} reason=page-not-loaded" :ws ws)
    nil))

(defun agent-repl-frontend-reload-webapp (ws build)
  "React to WS's `reload_webapp', which names BUILD or nil.
A deploy names the BUILD it brings, and tells every stale workspace in
one burst; the host reloads once onto it for all of them
\(`agent-repl-webhost-reload-onto'), which also brings the host page's own
code onto it.  A push naming no build reloads WS's page alone, on the
build it runs (a restart replaced its shim)."
  (agent-repl--info ws "elisp.frontend.reload-webapp ws={ws} build={build}" :ws ws :build build)
  (if build
      (agent-repl-webhost-reload-onto build)
    (agent-repl-frontend-reload-webview ws)))

;;;; ---- Rescuing a webview that navigated away --------------------------------

(defun agent-repl--frontend-host-current-uri ()
  "Return the URI the chrome view is displaying, or nil without one."
  (when-let ((xw (agent-repl-webhost-xwidget)))
    (agent-repl--frontend-webview-uri xw)))

(defun agent-repl--frontend-host-at-home-p (_ws uri)
  "Return non-nil when URI is the chrome view's page where it last loaded.
Home is the chrome page's ORIGIN at its last load (`agent-repl--webhost-url'),
not its full URL, and not the daemon that owns the workspace now: a
handover moves the workspaces without reloading it (webhost.el).  An
unknown or empty URI is not home: a web view that cannot say where it is
has no claim on being left alone, and neither does one never loaded."
  (and (stringp uri)
       (not (string-empty-p uri))
       agent-repl--webhost-url
       (progn
         (let ((there (url-generic-parse-url uri))
               (home (url-generic-parse-url agent-repl--webhost-url)))
           (and (equal (url-type there) (url-type home))
                (equal (url-host there) (url-host home))
                (equal (url-port there) (url-port home))
                t)))))

(defun agent-repl--frontend-webview-host (uri)
  "Return a short host label for URI, for user copy.
Falls back to the whole URI when it parses to no host, and to
\"an unknown page\" when there is no URI at all -- the echo line names
where the view went, and a hole in that sentence is worse than a
coarser answer."
  (or (and (stringp uri)
           (not (string-empty-p uri))
           (or (url-host (url-generic-parse-url uri)) uri))
      "an unknown page"))

;;;###autoload
(defun agent-repl-frontend-rescue-webview (&optional ws)
  "Bring a page that navigated away from the webapp back home.
Clicking an external hyperlink inside the webapp can navigate the view
itself, so the panel ends up rendering some other site with no way back.

When the webhost's CHROME VIEW has left its page, it is reloaded with
every view.  Otherwise WS's own page is loaded again at its URL
\(`agent-repl-frontend-reload-webview'), which brings it home: a page view
that commits an outward link is taken back at once
\(`agent-repl--webhost-take-page-back'), so one still astray needs its load
again.

WS defaults to the current workspace.  With a prefix argument the target
workspace is read interactively, and non-interactive callers may pass a
name directly.  Signals when the workspace has no webview open at all."
  (interactive
   (list (when current-prefix-arg
           (agent-repl--read-known-workspace "Rescue webview for workspace: "))))
  (let ((ws (or ws (agent-repl--ws-current-name))))
    (unless ws
      (user-error "agent-repl: no current workspace"))
    (unless (buffer-live-p (agent-repl--ws-get ws :frontend-buffer))
      (user-error "agent-repl: no webview open for workspace %s" ws))
    (let ((uri (agent-repl--frontend-host-current-uri)))
      (if (agent-repl--frontend-host-at-home-p ws uri)
          (progn
            (agent-repl--log ws "rescue-webview: outcome=page-reloaded")
            (prog1 (agent-repl-frontend-reload-webview ws)
              (agent-repl--user-message ws "webview reloaded" nil)))
        (agent-repl--log ws "rescue-webview: outcome=host-astray url={url}" :url uri)
        (agent-repl-webhost-reload)
        (agent-repl--user-message
         ws "webview brought home from %s"
         (list (agent-repl--frontend-webview-host uri))
         :detail (format "stray-uri=%s" uri))
        t))))

(defun agent-repl--gui-show (ws)
  "The gui frontend's show capability (registry `:show-fn').
Displays the live webview, or opens fresh when it died.

NOTHING IS WOKEN FIRST.  A park does not exist on the wire: a
parked workspace presents as live with `shim_attached' false, its
composer stays open, and typing revives it under the hood — so there is
no bring-up for a show to wait on, and the page connects and draws
whatever state the workspace is in."
  (agent-repl--open-progress-note ws :acked)
  (let ((buf (agent-repl--ws-get ws :frontend-buffer)))
    (if (buffer-live-p buf)
        (progn
          (agent-repl--frontend-display-webview ws buf)
          (agent-repl--open-progress-finish ws)
          (agent-repl--log ws "elisp.frontend.gui-show: displayed ws={ws}" :ws ws)
          buf)
      ;; The webview died under a workspace we believed running.  The open
      ;; path owns the placeholder from here — including its teardown — so
      ;; nothing is resolved on this branch.
      (agent-repl--log ws "elisp.frontend.gui-show: remounting ws={ws} reason=no-live-webview" :ws ws)
      (agent-repl--gui-open ws))))

(defun agent-repl--gui-hide (ws)
  "The gui frontend's hide capability (registry `:hide-fn').
Restores the pre-panel window layout saved at display time — restoring
is what removes BOTH gui windows, since the input window cannot be
deleted once it is the sole survivor.  Buffers and the daemon session
survive.  Falls back to closing the individual windows when no layout
was saved, resolving the input buffer by NAME too as a defensive
fallback since the plist key can go stale nil while the named buffer
stays displayed.

Window teardown is scoped to the workspace currently ON the frame.
When WS is NOT the active workspace — e.g. a background merge tearing
down a DIFFERENT workspace through `agent-repl--gui-kill' — its panels
are not displayed on the visible frame, so restoring its saved layout
via `set-window-configuration' (a frame-global operation that would
clobber the visible workspace's layout) or closing its buffer windows
must NOT run.  In that case the frame is left untouched and the
now-moot saved layout is dropped so a later reopen cannot restore a
stale configuration.  This is the window-isolation guarantee: merging
one workspace never disturbs another workspace's windows."
  (if (not (agent-repl--current-ws-p ws))
      (progn
        (agent-repl--log ws "gui-hide: outcome=background-drop-layout")
        (agent-repl--ws-put ws :fullscreen-config nil))
    (if (agent-repl--restore-fullscreen-config ws)
        (agent-repl--log ws "gui-hide: outcome=restored-layout")
      (agent-repl--log ws "gui-hide: outcome=close-buffer-windows")
      (agent-repl--close-buffer-windows
       (agent-repl--ws-get ws :frontend-buffer)
       (or (agent-repl--ws-get ws :input-buffer)
           (get-buffer (agent-repl--buffer-name "-input" ws)))))
    ;; THE SIDEBAR GOES WITH THE PANELS: a layout saved while it stood
    ;; brings it back with the restore, so it is taken off explicitly.
    (agent-repl-sidebar-view-hide)))

(defun agent-repl--gui-running-p (ws)
  "The gui frontend's liveness capability (registry `:running-p-fn').

Non-nil when WS has a MOUNTED WEBVIEW — a page that exists and can be
put back on the frame — which is exactly the question the toggle asks it
(`agent-repl--toggle'): a running frontend is SHOWN
\(`agent-repl--gui-show'), one that is not is OPENED
\(`agent-repl--gui-open').  A workspace whose panels were merely hidden
by the plain close still holds its buffer, so it is shown rather than
mounted a second time; one that was never opened, or whose webview was
killed, holds none and is opened.

IT IS NOT A QUESTION ABOUT THE DAEMON'S SESSION, and deliberately: a
parked workspace presents as live with `shim_attached' false and its
page draws whatever state it is in, so session liveness would answer a
question neither branch of the toggle asks."
  (and (buffer-live-p (agent-repl--ws-get ws :frontend-buffer)) t))

(defun agent-repl--gui-durable-session-id (ws)
  "The gui frontend's durable-session capability (`:durable-session-id-fn').

Answers the VENDOR conversation id — the claude session uuid a resume
replays — for WS, or nil.  The gui holds no session state of its own to
answer from: the daemon owns the session and publishes its vendor
identity on the host stream, so this reads
`agent-repl-host-vendor-session-id' and nothing else.  A second source
would be a second answer, and the two would disagree the moment a
session rotates.

Nil is an ANSWER, not a failure: a workspace with no live session, or
one whose vendor conversation has not started yet, durably identifies no
conversation."
  (agent-repl-host-vendor-session-id ws))

(defun agent-repl--gui-kill (ws)
  "The gui frontend's kill capability (registry `:kill-fn').
Tears down the LAYOUT first (webview + dedicated input windows), then
kills the webview.  The window teardown is contractual: the registry's
`:restart-fn' composes this kill immediately followed by
`agent-repl--gui-open', and a leftover dedicated input window aborts that
reopen mid-initialize (the observed \"webview buffer is null/dead\"
cascade).  The input buffer itself survives — it is workspace furniture,
not session state.

THE DAEMON SESSION IS LEFT ALONE, and that is the whole point of killing
only the layout: the daemon locates a session by cwd, so a reopened
workspace reattaches to the same record and the conversation comes back.
A teardown that ended the session would stamp its record with a death
reason `resume-resolve' reads as the user discarding the CONVERSATION,
which is not what closing a panel says."
  (agent-repl--log ws "gui-kill: ws={ws} kill-cause={kill_cause}" :ws ws :kill_cause (agent-repl--kill-cause-str))
  (agent-repl--gui-hide ws)
  (agent-repl--frontend-release-workspace-webview ws)
  (agent-repl--ws-put ws :frontend-buffer nil))

(agent-repl-register-frontend
 (agent-repl-frontend-create
  :name 'gui
  :open-fn #'agent-repl--gui-open
  :boot-fn #'agent-repl--gui-boot
  :kill-fn #'agent-repl--gui-kill
  ;; NO `:cancel-detached-fn'.  Stopping DETACHED work is the `Interrupt'
  ;; verb's `all_agents' and `detached' targets, and `Interrupt' is a FEED
  ;; verb: the `detached' target is named by `frontend.v1.FeedId',
  ;; vocabulary Emacs has no feed to hold, so the registry offers no
  ;; per-frontend cancel of detached work and the fan-wide stop stays the
  ;; webapp footer's, on the very page this frontend mounts.
  ;;
  ;; Emacs DOES call `Interrupt' for the `turn' target: `C-c C-k' in the
  ;; composer (`agent-repl-interrupt-turn', verbs.el) is the clean
  ;; turn stop, restored by owner order after the overhaul first routed the
  ;; whole gesture to the footer.  The turn target needs no feed vocabulary
  ;; — it names the running vendor query, not a bubble — so it reaches the
  ;; daemon where a detached-work interrupt from Emacs could not.
  :running-p-fn #'agent-repl--gui-running-p
  :show-fn #'agent-repl--gui-show
  :hide-fn #'agent-repl--gui-hide
  :restart-fn (lambda (ws)
                (agent-repl--gui-kill ws)
                (agent-repl--gui-open ws))
  ;; The gui drives sessions through the claude Agent SDK; a codex
  ;; shim does not exist (yet), so the pair validation fails loudly.
  :supported-backends '(claude)
  :supported-envs '(:bare-metal)
  :durable-session-id-fn #'agent-repl--gui-durable-session-id
  ;; NO `:adopt-session-fn'.  No verb in the post-overhaul contract binds a
  ;; workspace to a vendor session uuid a client names: the daemon owns
  ;; session identity and resumes a workspace's own conversation from its
  ;; own record, and the cross-frontend switch that used to hand a uuid
  ;; across is gone with frontend-client.el.  A frontend that could adopt
  ;; would fill the slot; the gui cannot, and says so by leaving it unset.
  ))

;;;###autoload
(defun agent-repl-frontend-open-panel ()
  "Open the web frontend for the current workspace's session.
Dispatches the gui open capability and, once it is accepted, records
`gui' as the workspace's DELIBERATE frontend choice (asking for the web
panel by name is a choice, so it outlives a restart).  The unified
command surface — `SPC o c' and friends — reaches the same place through
the frontend registry.

THE CHOICE IS PERSISTED ONLY BY AN OPEN THAT WAS ACCEPTED.  A refused
open leaves NO durable trace: `agent-repl--gui-open' signals a
`user-error' synchronously when the build has no xwidget support or the
frontend cannot drive this workspace, and persisting ahead of it would
pin a workspace to a frontend it was never able to show — silently, and
across restarts, with nothing in the workspace to explain why.
The open is synchronous now — there is no session to establish first —
so the write below lands only after a mount that actually happened."
  (interactive)
  (let ((ws (agent-repl--ws-current-name)))
    (unless ws
      (user-error "agent-repl: no current workspace"))
    (agent-repl--log ws "open-panel: selecting gui frontend")
    (agent-repl--frontend-validate-for-ws 'gui ws)
    (prog1 (agent-repl--gui-open ws)
      (agent-repl--ws-choose-frontend ws 'gui))))

;;;###autoload
(defun agent-repl-frontend-close-panel ()
  "Kill the current workspace's webview buffer (the session stays alive).
The daemon session is NOT deleted — reopening the panel reattaches to
it with full replayed history; session teardown belongs to the
workspace kill path (`agent-repl-ws-del-hook')."
  (interactive)
  (let* ((ws (agent-repl--ws-current-name))
         (_ (unless ws (user-error "agent-repl: no current workspace")))
         (buf (agent-repl--ws-get ws :frontend-buffer)))
    (unless (buffer-live-p buf)
      (agent-repl--log ws "close-panel: rejected=no-live-webview")
      (user-error "agent-repl: no webview open for workspace %s" ws))
    (agent-repl--log ws "close-panel: killing buf={buf}" :buf (buffer-name buf))
    ;; THE WORKSPACE STAYS OPEN, so the daemon is told before its page goes.
    (agent-repl-page-drop-announced
     ws
     (lambda () (eq (agent-repl--ws-get ws :frontend-buffer) buf))
     (lambda ()
       (agent-repl--frontend-detach-webview ws buf)
       (agent-repl--user-message ws "webview closed (session kept)" nil))
     (lambda (why)
       (agent-repl--info ws "elisp.frontend.close-panel-kept ws={ws} why={why}" :ws ws :why why)
       (agent-repl--user-message
        ws (pcase why
             ('not-reported "webview kept: the daemon was not told it was closing")
             ('changed "webview kept: it was remounted while closing")
             (_ (error "Unknown kept reason %S" why)))
        nil)))))

;;;; ---- Workspace teardown -----------------------------------------------------

(defun agent-repl--frontend-release-workspace-webview (ws)
  "Drop WS's page and kill its slot on kill (for `agent-repl-ws-del-hook').
Tombstoning only nils the plist keys — without this WS's page (a live
web view holding open streams) would outlive the workspace.
Runs pre-tombstone, while `:frontend-buffer' is still readable."
  (let ((buf (agent-repl--ws-get ws :frontend-buffer)))
    (when (agent-repl-webhost-remove ws)
      (agent-repl-page-report-unloaded ws 'released))
    (if (buffer-live-p buf)
        (progn
          (agent-repl--log ws "frontend webview released on kill: {kill}" :kill (buffer-name buf))
          (agent-repl--frontend-kill-webview buf))
      (agent-repl--log-verbose ws "frontend webview release: skipped=no-live-webview"))))

(add-hook 'agent-repl-ws-del-hook #'agent-repl--frontend-release-workspace-webview)

;;;; ---- Webview presence on a switch -----------------------------------

(defvar agent-repl-frontend--last-view-on-switch (make-hash-table :test #'equal)
  "WS -> the xwidget view that displayed WS's webview at its last switch.
Compared by identity on the next switch, so a record can say whether the
switch DISPLAYED THE SAME VIEW or a fresh one (a fresh view is a
re-attached WKWebView, which paints from blank).")

(defun agent-repl-frontend--view-presence (ws view-buffer)
  "Return a plist describing how WS's VIEW-BUFFER is displayed right now.
Keys: :windows (how many windows show it), :width / :height (the first
such window's body size in pixels), :xwidgets (1 while the slot displays
a live web view: its page, or the chrome view while it has none),
:view (`same', `new', `none' or `first' -- the first window's xwidget view
against the one recorded at WS's previous switch), :selected (whether
that window is the selected one).  Records the view for the next call."
  (let* ((windows (and (buffer-live-p view-buffer)
                       (get-buffer-window-list view-buffer nil t)))
         (win (car windows))
         (shown (and (buffer-live-p view-buffer)
                     (agent-repl--frontend-webview-live-widget view-buffer)))
         (xws (and shown (list shown)))
         (view (and win (car xws) (fboundp 'xwidget-view-lookup)
                    (xwidget-view-lookup (car xws) win)))
         (previous (gethash ws agent-repl-frontend--last-view-on-switch :unset))
         (verdict (cond ((null view) 'none)
                        ((eq previous :unset) 'first)
                        ((eq previous view) 'same)
                        (t 'new))))
    (puthash ws view agent-repl-frontend--last-view-on-switch)
    (list :windows (length windows)
          :window win
          :width (and win (window-body-width win t))
          :height (and win (window-body-height win t))
          :xwidgets (length xws)
          :view verdict
          :selected (and win (eq win (selected-window)) t))))

;; THE STARTUP RECORDS WHAT THIS EMACS LACKS TO HOST THE GUI at once, loudly
;; (`agent-repl--frontend-check-editor'); a batch test run has no pages.
(unless noninteractive
  (agent-repl--frontend-check-editor))

(provide 'frontend)

;;; frontend.el ends here
