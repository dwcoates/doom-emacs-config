;;; close-panels-on-open.el --- Close Claude panels when opening a buffer/file -*- lexical-binding: t; -*-

;;; Commentary:

;; When the Zettel panels fill the frame and the user opens a
;; buffer or file by any of the usual means (`SPC ,', `SPC <', `SPC .',
;; `SPC f f', `SPC p f', `M-x switch-to-buffer', `M-x find-file', etc.),
;; the panels should first close — restoring the pre-panel layout — and
;; the buffer/file should then open in whatever window the close leaves
;; selected.
;;
;; "Any other means" is covered by advising the low-level primitives that
;; virtually every interactive buffer/file open funnels through rather
;; than enumerating each leader command:
;;
;;   - `switch-to-buffer'        — `SPC <', `M-x switch-to-buffer', and
;;                                 the consult/vertico workspace-buffer
;;                                 pickers behind `SPC ,' (their selection
;;                                 action calls it).
;;   - `pop-to-buffer-same-window' — the same-window display primitive
;;                                 `find-file' itself calls, plus other
;;                                 same-window opens.
;;   - `find-file'               — `SPC .', `SPC f f', and `SPC p f'
;;                                 (projectile) all route through it.
;;
;; The advice is a :before hook so the panels are gone before the wrapped
;; command picks the window it will display in.
;;
;; Three guards keep panel machinery itself unaffected:
;;
;;   1. No-op unless both panels are currently visible
;;      (`zettel-workspace--panels-visible-p').
;;   2. No-op when the open target is itself a Claude panel buffer — this
;;      is how the machinery places panels into their dedicated windows
;;      via `switch-to-buffer'/`pop-to-buffer-same-window' (see
;;      prevent-select.el's note on programmatic selection).
;;   3. A re-entrancy guard so the layout-restoring close — which itself
;;      switches buffers and so re-enters the advised primitives — does
;;      not recurse back into this advice.
;;
;; The close routes through `zettel-workspace--simple-hide-and-preserve-status'
;; — the same plain close bound to `SPC o c' — so the pre-panel layout is
;; restored (the panels fill the frame, so a bare window delete would
;; strand a panel) and `:repl-state' becomes :inactive.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--agent-panel-buffer-p "core")
(declare-function zettel-workspace--panels-visible-p "panels")
(declare-function zettel-workspace--simple-hide-and-preserve-status "panels")
(declare-function zettel-workspace--ws-current-name "workspace")

(require 'cl-lib)

(defcustom zettel-workspace-close-panels-on-open-fns
  '(switch-to-buffer
    pop-to-buffer-same-window
    find-file)
  "Functions that should close visible Claude panels before opening.
Each is advised :before with `zettel-workspace--close-panels-before-open'.
These three primitives are the funnel for essentially every
interactive buffer/file open — see the commentary at the top of
close-panels-on-open.el for the key-to-primitive mapping."
  :type '(repeat symbol)
  :group 'zettel-workspace)

(defvar zettel-workspace--closing-panels-for-open nil
  "Non-nil while `zettel-workspace--close-panels-before-open' is closing panels.
Prevents the layout-restoring close — which switches buffers and so
re-enters the advised primitives — from recursing back into the
advice.")

(defun zettel-workspace--open-target-is-panel-p (args &optional ws)
  "Return non-nil when ARGS's first element resolves to a live Claude panel buffer.
ARGS is the argument list passed to an advised open function.  Only a
buffer object or the name of an existing buffer counts as a target — a
filename string handed to `find-file' resolves to no buffer and so is
treated as a non-panel target, which is correct because files are
never panels.  This lets the advice skip the programmatic
`switch-to-buffer'/`pop-to-buffer-same-window' calls that panel
machinery uses to place panels into their own windows."
  (let* ((arg (car args))
         (arg-kind (cond ((bufferp arg) :buffer)
                         ((stringp arg) :string)
                         ((null arg) :nil)
                         (t (type-of arg))))
         (buf (cond ((bufferp arg) arg)
                    ((stringp arg) (get-buffer arg))))
         (live-p (and buf (buffer-live-p buf)))
         (panel-p (and live-p (zettel-workspace--agent-panel-buffer-p buf))))
    (zettel-workspace--log
     ws
     "close-panels-open: classified target arg={arg} kind={kind} resolved-buffer={resolved_buffer} live={live} panel={panel}"
     :arg (prin1-to-string arg) :kind (prin1-to-string arg-kind) :resolved_buffer (prin1-to-string (and live-p (buffer-name buf))) :live live-p :panel panel-p)
    panel-p))

(defun zettel-workspace--close-panels-before-open (&rest args)
  "Close Zettel panels before an interactive buffer/file open.
Installed as :before advice on `zettel-workspace-close-panels-on-open-fns'.
No-op unless both panels are currently visible and the open target is
not itself a Claude panel buffer (see
`zettel-workspace--open-target-is-panel-p').  Routes through
`zettel-workspace--simple-hide-and-preserve-status' (the `SPC o c' close)
so the pre-panel layout is restored and `:repl-state' becomes
:inactive; the wrapped open then displays in whatever window that
close leaves selected."
  (let ((ws (zettel-workspace--ws-current-name)))
    (if zettel-workspace--closing-panels-for-open
        (zettel-workspace--log ws
                         "close-panels-open: skipped re-entrant advice args={args}"
                         :args (prin1-to-string args))
      (let ((panels-visible-p (zettel-workspace--panels-visible-p)))
        (if (not panels-visible-p)
            (zettel-workspace--log ws
                             "close-panels-open: skipped hidden panels args={args} visible={visible}"
                             :args (prin1-to-string args) :visible panels-visible-p)
          (let ((target-is-panel-p (zettel-workspace--open-target-is-panel-p args ws)))
            (if target-is-panel-p
                (zettel-workspace--log
                 ws
                 "close-panels-open: skipped panel target args={args} visible={visible} panel-target={panel_target}"
                 :args (prin1-to-string args) :visible panels-visible-p :panel_target target-is-panel-p)
              (let ((zettel-workspace--closing-panels-for-open t))
                (zettel-workspace--log
                 ws
                 "close-panels-open: closing panels before target open args={args} visible={visible} panel-target={panel_target}"
                 :args (prin1-to-string args) :visible panels-visible-p :panel_target target-is-panel-p)
                (zettel-workspace--simple-hide-and-preserve-status)
                (zettel-workspace--log ws
                                 "close-panels-open: panel close completed args={args}"
                                 :args (prin1-to-string args))))))))))

(dolist (fn zettel-workspace-close-panels-on-open-fns)
  (advice-add fn :before #'zettel-workspace--close-panels-before-open))

(provide 'close-panels-on-open)

;;; close-panels-on-open.el ends here
