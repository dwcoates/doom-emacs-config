;;; sidebar-view.el --- the sidebar's own web view, in a full-height window -*- lexical-binding: t; -*-

;;; Commentary:

;; THE SIDEBAR HAS A WINDOW OF ITS OWN (owner request, 2026-10-31).  Emacs
;; lays out three windows for Zettel: the sidebar at the frame's left
;; edge, running the frame's whole height, and beside it the feed's window
;; (the host, webhost.el) over the composer's.
;;
;;   +-----------+----------------------------------+
;;   | sidebar   | feed (the host's web view)       |
;;   | (this     |                                  |
;;   |  web view)+----------------------------------+
;;   |           | composer                         |
;;   +-----------+----------------------------------+
;;
;; WHY A SECOND WEB VIEW.  On the NS port one xwidget shows in one window
;; only: its one native view is re-parented into whichever window displayed
;; it last (src/nsxwidget.m).  So the sidebar cannot be part of the host,
;; which shows in the feed's window: it is the webapp's own bundle at
;; `?sidebar=1' (webapp/src/host/sidebar-page.ts), in a web view of its own.
;; It is always on screen while the panels are, so WebKit never suspends it.
;;
;; A SIDE WINDOW.  The sidebar is the same for every workspace, so it is one
;; global window, not a third panel of each workspace's: a left side window,
;; which spans the frame's whole height by construction and which the panel
;; machinery already leaves alone (`zettel-workspace-window--side-window-p').  The
;; workspace's own panels stay the pair they were (view over input).  It has
;; no mode line, as the feed and the composer have none.
;;
;; EMACS OWNS THE DESIRED STATE, THE PAGE APPLIES IT, as with the host: which
;; workspace's row is shown, which daemon the page dials, and the log level
;; window are recorded here and replayed whenever the page (re)loads.  The
;; page follows the host's every reload (`zettel-workspace-sidebar-view-navigate',
;; called by webhost.el's), so the two always run one build.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)

(declare-function zettel-workspace--panels-any-visible-p "panels" ())
(declare-function zettel-workspace-tabbar-apply-row-count "status" ())
(declare-function zettel-workspace-persistent-wifi-quiet-p "persistent-wifi" ())
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace--frontend-owned-widget "frontend" (buf))
(declare-function zettel-workspace--frontend-webview-execute-script-value "frontend" (xw script callback))
(declare-function zettel-workspace--frontend-webview-navigate-widget "frontend" (xwidget uri))
(declare-function zettel-workspace--frontend-kill-webview "frontend" (buf))
(declare-function zettel-workspace-webhost-origin "webhost" (conn))
(declare-function zettel-workspace-webhost-document-url "webhost" (url))
(declare-function zettel-workspace-webhost-daemon-conn "webhost" ())
(declare-function zettel-workspace--webview-answered "webhost" (raw prefix scope-of central predates))
(declare-function zettel-workspace--webview-script "webhost" (global pending method args))
(declare-function zettel-workspace--webview-on-commit "webhost" (status own-url uri take-back replay))
(declare-function zettel-workspace--webview-on-finish "webhost" (status own-url uri xw global callback))
(declare-function zettel-workspace--webview-record-boot "webhost" (scope view raw))
(declare-function zettel-workspace--webview-make-hidden "webhost" (url name refuse-kill kill what))
(declare-function zettel-workspace--webview-call-prior "webhost" (xwidget event-type))
(declare-function zettel-workspace--webview-watch-load "webhost" (xw callback))
(declare-function xwidget-webkit-uri "xwidget" (xwidget))
(declare-function zettel-workspace-webhost-set-sidebar-offset "webhost" (pixels))
(declare-function zettel-workspace-window--panel-window "window" (kind &optional ws frame))
(declare-function zettel-workspace--frontend-fit-webview-to-window "frontend" (window))
(declare-function zettel-workspace--ws-current-name "workspace" ())

(defvar zettel-workspace--webhost-log-level)
(defvar zettel-workspace--input-border-line-format)

(defgroup zettel-workspace-sidebar-view nil
  "The Zettel sidebar's own window."
  :group 'zettel-workspace)

(defcustom zettel-workspace-sidebar-view-width-fraction 0.177165
  "Fraction of the frame's width the sidebar's window takes when it opens.
The default is the size the owner had resized it to (owner ruling 2026-12-19).
Resizing the window, by its divider or a command, replaces this default
with the size the user gave it (window-sizes.el), across restarts."
  :type 'number
  :group 'zettel-workspace-sidebar-view)

(defconst zettel-workspace-sidebar-view-buffer-name " *agent-webview-sidebar*"
  "The sidebar's buffer.  The leading space hides it from buffer lists, and it
matches no workspace buffer pattern, so no panel machinery mistakes it for a
workspace's own.")

(defconst zettel-workspace--sidebar-view-central
  '(:zettel-workspace-central "the sidebar spans every workspace")
  "The log scope of a sidebar record.")

(defvar zettel-workspace-fullscreen-mode)
(declare-function zettel-workspace-window-sizes-get "window-sizes")
;; Defined in status.el, which reads it as it loads; this module, loaded
;; later, flips it (`zettel-workspace-toggle-fullscreen-mode').

(defvar zettel-workspace--sidebar-view-buffer nil
  "The sidebar's buffer, held by identity: the one this module created.")

(defvar zettel-workspace--sidebar-view-url nil
  "The URL the sidebar was last loaded at, which names the daemon it talks to.")

(defvar zettel-workspace--sidebar-view-killing nil
  "Non-nil only while this module itself kills the sidebar buffer.")

(defvar zettel-workspace--sidebar-view-shown nil
  "The workspace id whose row the sidebar should highlight, or nil.")

(defvar zettel-workspace--sidebar-view-daemon-origin nil
  "The daemon origin the sidebar's calls were last pointed at, or nil.
Nil until a handover first moves them; a load starts on the daemon that
served it.")

(defvar zettel-workspace--sidebar-view-reloaded-for-call nil
  "The sidebar URL a reload for an unknown call last loaded, or nil.
A sidebar loaded from that URL that still lacks a call is not stale: the
daemon serves a webapp older than this elisp, which no reload fixes.")

;;;; ---- The web view ----------------------------------------------------------

(defun zettel-workspace-sidebar-view-buffer ()
  "Return the live sidebar buffer, or nil."
  (and (buffer-live-p zettel-workspace--sidebar-view-buffer) zettel-workspace--sidebar-view-buffer))

(defun zettel-workspace-sidebar-view-xwidget ()
  "Return the sidebar's live xwidget, or nil when there is no sidebar."
  (when-let ((buf (zettel-workspace-sidebar-view-buffer)))
    (zettel-workspace--frontend-owned-widget buf)))

(defun zettel-workspace-sidebar-view-url (conn)
  "Return the sidebar page's URL on CONN's daemon.
  http://host.localhost:<daemon port>/?sidebar=1
On the host's own origin: the two are Emacs's own documents, and neither
owns a workspace."
  (concat (zettel-workspace-webhost-origin conn) "/?sidebar=1"))

(defun zettel-workspace--sidebar-view-refuse-kill ()
  "Keep the sidebar buffer alive against every kill but this module's own.
On `kill-buffer-query-functions' in the sidebar buffer only.  The refusal
is by design, so it is recorded at info: at warn every `kill-current-buffer'
in the sidebar read as a fault in each deploy check (2026-11-25)."
  (or zettel-workspace--sidebar-view-killing
      (progn
        (zettel-workspace--info zettel-workspace--sidebar-view-central
                          "elisp.sidebar-view.kill-refused command={command}" :command (prin1-to-string this-command))
        nil)))

(defun zettel-workspace--sidebar-view-kill-buffer (buf)
  "Kill BUF, the sidebar's buffer, as this module's own kill."
  (let ((zettel-workspace--sidebar-view-killing t))
    (zettel-workspace--frontend-kill-webview buf)))

(defun zettel-workspace-sidebar-view-ensure ()
  "Return the sidebar's live xwidget, creating it if needed.
Created on the daemon the host belongs on
(`zettel-workspace-webhost-daemon-conn'),
never on a workspace='s own: the sidebar is daemon-wide.  Created once and
kept for the session.  No window is touched."
  (or (zettel-workspace-sidebar-view-xwidget)
      (let* ((url (zettel-workspace-sidebar-view-url (zettel-workspace-webhost-daemon-conn)))
             (buf (zettel-workspace--webview-make-hidden
                   (zettel-workspace-webhost-document-url url) zettel-workspace-sidebar-view-buffer-name #'zettel-workspace--sidebar-view-refuse-kill
                   #'zettel-workspace--sidebar-view-kill-buffer "the sidebar's web view"))
             (xw (zettel-workspace--frontend-owned-widget buf)))
        (setq zettel-workspace--sidebar-view-buffer buf
              zettel-workspace--sidebar-view-url url
              zettel-workspace--sidebar-view-daemon-origin nil)
        (zettel-workspace--sidebar-view-draw-bottom-border buf)
        (zettel-workspace--sidebar-view-watch-load xw)
        (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.created url={url}" :url url)
        xw)))

(defun zettel-workspace--sidebar-view-draw-bottom-border (buf)
  "Draw the composer's border along the bottom of the sidebar BUF's window.
THE COMPOSER'S BOTTOM BORDER RUNS ON UNDER THE SIDEBAR (owner request,
2026-11-02): the sidebar's mode line is one pixel of the composer's
border, the composer's own line format
(`zettel-workspace--input-border-line-format',
input.el), so the color has the one source and the row falls where the
composer's mode line falls, both windows ending at the echo area.  Set
on the buffer, never the window, so a window configuration restored
without its parameters keeps it."
  (zettel-workspace--log zettel-workspace--sidebar-view-central
                   "elisp.sidebar-view.bottom-border buffer={buffer}" :buffer (buffer-name buf))
  (with-current-buffer buf
    (setq-local mode-line-format zettel-workspace--input-border-line-format)))

(defun zettel-workspace-sidebar-view-kill ()
  "Kill the sidebar's web view, and its window with it."
  (when-let ((buf (zettel-workspace-sidebar-view-buffer)))
    (zettel-workspace--sidebar-view-kill-buffer buf)
    (setq zettel-workspace--sidebar-view-buffer nil
          zettel-workspace--sidebar-view-url nil)
    (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.killed")))

;;;; ---- Loads -----------------------------------------------------------------

(defun zettel-workspace--sidebar-view-callback (xwidget event-type)
  "The sidebar XWIDGET's `callback': its prior handler, then the load handler.
INSTALLED BY NAME, never as a closure, so a hot reload reaches it (see
`zettel-workspace--webhost-callback')."
  (zettel-workspace--webview-call-prior xwidget event-type)
  (zettel-workspace--sidebar-view-on-load event-type))

(defun zettel-workspace--sidebar-view-watch-load (xw)
  "Make XW replay the desired state on every load, keeping its own handler."
  (zettel-workspace--webview-watch-load xw 'zettel-workspace--sidebar-view-callback))

(defun zettel-workspace--sidebar-view-on-load (event-type)
  "Replay the desired state when the sidebar's EVENT-TYPE commits a load.
At the load's finish the sidebar's boot is read
(`zettel-workspace--webview-on-finish').
One replay per document, at `load-committed', as the host replays
(`zettel-workspace--webhost-on-load').  A load that strayed off the sidebar's
own
origin is taken back instead."
  (when (eq event-type 'load-changed)
    (let ((status (nth 3 last-input-event))
          (uri (when-let ((xw (zettel-workspace-sidebar-view-xwidget))) (xwidget-webkit-uri xw))))
      (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.load-changed status={status}" :status status)
      (zettel-workspace--webview-on-commit status zettel-workspace--sidebar-view-url uri
                                     #'zettel-workspace--sidebar-view-take-back
                                     #'zettel-workspace--sidebar-view-replay)
      (zettel-workspace--webview-on-finish status zettel-workspace--sidebar-view-url uri (zettel-workspace-sidebar-view-xwidget)
                                     "zettelSidebar" 'zettel-workspace--sidebar-view-on-boot))))

(defun zettel-workspace--sidebar-view-on-boot (raw)
  "Record the sidebar's RAW boot answer (`zettel-workspace--webview-record-boot').
Called BY SYMBOL from the read channel
\(`zettel-workspace--frontend-webview-read-script')."
  (zettel-workspace--webview-record-boot zettel-workspace--sidebar-view-central "sidebar" raw))

(defun zettel-workspace--sidebar-view-take-back (uri)
  "Navigate the sidebar, which strayed to URI, back to its own page.
An outward link never opens in a web view (owner ruling, 2026-10-26); one
that reached the sidebar is a defect in the page, recorded at ERROR."
  (zettel-workspace--error zettel-workspace--sidebar-view-central
                     "elisp.sidebar-view.navigated-away uri={uri}: an outward link escaped the sidebar's routing; the sidebar is taken back and the link was not opened"
                     :uri uri)
  (zettel-workspace--frontend-webview-navigate-widget
   (zettel-workspace-sidebar-view-xwidget) (zettel-workspace-webhost-document-url zettel-workspace--sidebar-view-url)))

(defun zettel-workspace--sidebar-view-replay ()
  "Hand the sidebar everything it should know, after a load: it starts empty."
  (when zettel-workspace--sidebar-view-daemon-origin
    (zettel-workspace--sidebar-view-call "setDaemon" zettel-workspace--sidebar-view-daemon-origin))
  (when zettel-workspace--sidebar-view-shown
    (zettel-workspace--sidebar-view-call "markShown" zettel-workspace--sidebar-view-shown))
  (when (and zettel-workspace--webhost-log-level
             (> (cdr zettel-workspace--webhost-log-level) (zettel-workspace--now-unix-ms)))
    (zettel-workspace--sidebar-view-call "setLogLevel" (symbol-name (car zettel-workspace--webhost-log-level))
                                   (cdr zettel-workspace--webhost-log-level)))
  (when (zettel-workspace-persistent-wifi-quiet-p)
    (zettel-workspace--sidebar-view-call "setQuiet" t))
  (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.replayed shown={shown} daemon={daemon}"
                    :shown zettel-workspace--sidebar-view-shown :daemon zettel-workspace--sidebar-view-daemon-origin))

(defun zettel-workspace-sidebar-view-navigate (conn)
  "Load the sidebar again at its URL on CONN's daemon; its load replays the rest.
Called whenever the host reloads (`zettel-workspace--webhost-navigate'), so the
two documents always run the webapp build the daemon serves."
  (if-let ((xw (zettel-workspace-sidebar-view-xwidget)))
      (progn
        (setq zettel-workspace--sidebar-view-url (zettel-workspace-sidebar-view-url conn)
              zettel-workspace--sidebar-view-daemon-origin nil)
        (zettel-workspace--frontend-webview-navigate-widget
         xw (zettel-workspace-webhost-document-url zettel-workspace--sidebar-view-url))
        (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.reloaded url={url}"
                          :url zettel-workspace--sidebar-view-url))
    (zettel-workspace--log zettel-workspace--sidebar-view-central "elisp.sidebar-view.reload-skipped reason=no-sidebar")))

;;;; ---- Calls -----------------------------------------------------------------

(defun zettel-workspace--sidebar-view-script (method &rest args)
  "The script calling the sidebar page's METHOD with ARGS.
See `zettel-workspace--webview-script'."
  (zettel-workspace--webview-script "zettelSidebar" "__zettelSidebarPending" method args))

(defun zettel-workspace--sidebar-view-call (method &rest args)
  "Call the sidebar page's METHOD with ARGS; non-nil when the call was sent.
A call with no sidebar to send it to sends nothing: the desired state it
served is recorded by the caller and replayed when the sidebar loads."
  (if-let ((xw (zettel-workspace-sidebar-view-xwidget)))
      (progn
        (zettel-workspace--frontend-webview-execute-script-value
         xw (apply #'zettel-workspace--sidebar-view-script method args) 'zettel-workspace--sidebar-view-answered)
        t)
    (zettel-workspace--log zettel-workspace--sidebar-view-central
                     "elisp.sidebar-view.call-skipped method={method} reason=no-sidebar" :method method)
    nil))

(defun zettel-workspace--sidebar-view-answered (raw)
  "Record the sidebar page's RAW answer to a call, and every note it carries.
Called BY SYMBOL from the read channel.  A page that lacks the call was
loaded from an older build: it is reloaded once on its own URL, and a page
that still lacks it after that is a daemon serving an older webapp than this
elisp, an ERROR no reload heals."
  (zettel-workspace--webview-answered raw "elisp.sidebar-view"
                                (lambda (_answer) zettel-workspace--sidebar-view-central)
                                zettel-workspace--sidebar-view-central #'zettel-workspace--sidebar-view-predates-call))

(defun zettel-workspace--sidebar-view-predates-call (op)
  "The sidebar page has no OP: reload it on its own URL, once per URL."
  (let ((url zettel-workspace--sidebar-view-url))
    (if (equal url zettel-workspace--sidebar-view-reloaded-for-call)
        (zettel-workspace--error zettel-workspace--sidebar-view-central
                           "elisp.sidebar-view.predates-call op={op} action=none reason=served-webapp-predates-elisp url={url}"
                           :op op :url url)
      (setq zettel-workspace--sidebar-view-reloaded-for-call url)
      (zettel-workspace--info zettel-workspace--sidebar-view-central
                        "elisp.sidebar-view.predates-call op={op} action=reload url={url}" :op op :url url)
      (when-let ((xw (zettel-workspace-sidebar-view-xwidget)))
        (zettel-workspace--frontend-webview-navigate-widget xw (zettel-workspace-webhost-document-url url))))))

(defun zettel-workspace-sidebar-view-mark-shown (id)
  "Highlight workspace ID's row in the sidebar; kept for its reloads."
  (unless (equal id zettel-workspace--sidebar-view-shown)
    (setq zettel-workspace--sidebar-view-shown id)
    (zettel-workspace--sidebar-view-call "markShown" id)))

(defun zettel-workspace-sidebar-view-follow-daemon (origin)
  "Point the sidebar's calls at the daemon at ORIGIN; kept for its reloads."
  (unless (equal origin zettel-workspace--sidebar-view-daemon-origin)
    (setq zettel-workspace--sidebar-view-daemon-origin origin)
    (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.follows-daemon to={to}" :to origin)
    (zettel-workspace--sidebar-view-call "setDaemon" origin)))

(defun zettel-workspace-sidebar-view-set-log-level (level until-ms)
  "Raise the sidebar to LEVEL until UNTIL-MS; info with nil closes the window.
The window itself is kept by webhost.el (`zettel-workspace--webhost-log-level')."
  (zettel-workspace--sidebar-view-call "setLogLevel" (symbol-name level) until-ms))

(defun zettel-workspace-sidebar-view-set-quiet (quiet)
  "Tell the sidebar page whether the lid-closed QUIET state stands."
  (when (zettel-workspace-sidebar-view-xwidget)
    (zettel-workspace--sidebar-view-call "setQuiet" (if quiet t :json-false))))

(defun zettel-workspace-sidebar-view-focus-moved (cause)
  "Tell the sidebar page that Emacs moved its focus over CAUSE.
CAUSE is \"window\" or \"composer\" (`zettel-workspace--webhost-tell-focus-moved')."
  (when (zettel-workspace-sidebar-view-xwidget)
    (zettel-workspace--sidebar-view-call "focusMoved" cause)))

;;;; ---- The window ------------------------------------------------------------

(defun zettel-workspace-sidebar-view-window (&optional frame)
  "Return the window showing the sidebar on FRAME, or nil."
  (when-let ((buf (zettel-workspace-sidebar-view-buffer)))
    (get-buffer-window buf (or frame (selected-frame)))))

(defun zettel-workspace-sidebar-view-window-p (win)
  "Non-nil when WIN shows the sidebar."
  (and (window-live-p win)
       (eq (window-buffer win) (zettel-workspace-sidebar-view-buffer))
       (zettel-workspace-sidebar-view-buffer)
       t))

(defun zettel-workspace--sidebar-view-width (frame)
  "The sidebar's opening width on FRAME, in columns.
The fraction the user last resized it to (`zettel-workspace-window-sizes-get'),
else `zettel-workspace-sidebar-view-width-fraction'."
  (max window-min-width
       (round (* (or (zettel-workspace-window-sizes-get 'sidebar)
                     zettel-workspace-sidebar-view-width-fraction)
                 (frame-width frame)))))

(defun zettel-workspace--sidebar-view-apply-width (win)
  "Make WIN the width the user gave the sidebar, one for every workspace.
A workspace's saved window configuration restores the width it was saved at,
so each show and each layout change (`zettel-workspace-window-sizes-observe')
puts the shared one back, as the composer's height is.  A frame with no room
for the whole change gets as much of it as fits."
  (let ((delta (window-resizable win
                                 (- (zettel-workspace--sidebar-view-width (window-frame win))
                                    (window-total-width win))
                                 t t)))
    (unless (zerop delta)
      (window-resize win delta t t)
      (window-preserve-size win t t)
      (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.width-applied window={window} delta={delta} width={width}" :window (prin1-to-string win) :delta delta :width (window-total-width win)))))

(defun zettel-workspace-sidebar-view-show ()
  "Show the sidebar in its window at the frame's left edge.
A left side window: the frame's whole height, one for every workspace,
whose mode line is the composer's border run on under it
\(`zettel-workspace--sidebar-view-draw-bottom-border').  A standing one is
only put back to the shared width.  Either way the page is then fitted to the
window (`zettel-workspace--frontend-fit-webview-to-window').  Returns the
window, or nil in
fullscreen mode (`zettel-workspace-fullscreen-mode'), which keeps it off
the frame."
  (unless zettel-workspace-fullscreen-mode
    (zettel-workspace-sidebar-view-ensure)
    (or (when-let ((standing (zettel-workspace-sidebar-view-window)))
          (zettel-workspace--sidebar-view-apply-width standing)
          (zettel-workspace--frontend-fit-webview-to-window standing)
          standing)
        (let* ((buf (zettel-workspace-sidebar-view-buffer))
               (width (zettel-workspace--sidebar-view-width (selected-frame)))
               (win (display-buffer-in-side-window
                     buf `((side . left) (slot . -1) (window-width . ,width) (dedicated . t)
                           (window-parameters . ((no-delete-other-windows . t)
                                                 (no-other-window . t)))))))
          (unless (window-live-p win)
            (error "zettel: the sidebar's window could not be made (buffer=%S)" buf))
          (window-preserve-size win t t)
          (zettel-workspace--frontend-fit-webview-to-window win)
          (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.shown window={window} width={width}" :window (prin1-to-string win) :width width)
          (zettel-workspace-sidebar-view-tell-offset)
          win))))

(defun zettel-workspace--sidebar-view-offset (sidebar-win view-win)
  "How far below VIEW-WIN's content top SIDEBAR-WIN's content starts, in pixels."
  (- (nth 1 (window-inside-pixel-edges sidebar-win))
     (nth 1 (window-inside-pixel-edges view-win))))

(defun zettel-workspace-sidebar-view-tell-offset (&rest _)
  "Tell the host how far below its window the sidebar's window starts.
The host draws the sidebar's row panels at the row's height plus this
\(webapp/src/host/sidebar-popups.ts), so a row and its panel share a line
whatever stands above either window.  Measured from the sidebar's window and
the current workspace's view window, when both are on the selected frame; run
from `window-size-change-functions' too, so a layout change is told at once."
  (let* ((sidebar (zettel-workspace-sidebar-view-window))
         (ws (and (fboundp 'zettel-workspace--ws-current-name) (zettel-workspace--ws-current-name)))
         (view (and ws (zettel-workspace-window--panel-window :view ws))))
    (when (and (window-live-p sidebar) (window-live-p view))
      (zettel-workspace-webhost-set-sidebar-offset (zettel-workspace--sidebar-view-offset sidebar view)))))

(add-hook 'window-size-change-functions #'zettel-workspace-sidebar-view-tell-offset)

(defun zettel-workspace-sidebar-view-hide ()
  "Take the sidebar's window off the frame, keeping its web view.
Non-nil when a window was removed."
  (when-let ((win (zettel-workspace-sidebar-view-window)))
    (delete-window win)
    (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.hidden window={window}" :window (prin1-to-string win))
    t))

;; A reload finds the sidebar already made, by code that drew no border.
(when-let ((buf (zettel-workspace-sidebar-view-buffer)))
  (zettel-workspace--sidebar-view-draw-bottom-border buf))

;;;###autoload
(defun zettel-workspace-toggle-fullscreen-mode ()
  "Enter or leave fullscreen mode, bound to `SPC o f'.
In the mode the sidebar's window is off the frame and the tab bar shows, as
it does with no Zettel window open.  Leaving it brings the sidebar back
beside the panels when they are on screen."
  (interactive)
  (setq zettel-workspace-fullscreen-mode (not zettel-workspace-fullscreen-mode))
  (zettel-workspace--info zettel-workspace--sidebar-view-central "elisp.sidebar-view.fullscreen-mode on={on}" :on (if zettel-workspace-fullscreen-mode "yes" "no"))
  (if zettel-workspace-fullscreen-mode
      (zettel-workspace-sidebar-view-hide)
    (when (zettel-workspace--panels-any-visible-p)
      (zettel-workspace-sidebar-view-show)))
  (zettel-workspace-tabbar-apply-row-count)
  (message "[zettel] Fullscreen mode %s" (if zettel-workspace-fullscreen-mode "on" "off")))

(provide 'sidebar-view)

;;; sidebar-view.el ends here
