;;; frontends.el --- pluggable presentation-frontend registry -*- lexical-binding: t; -*-

;;; Commentary:

;; The FRONTEND axis, mirroring backend.el's session-status lifecycle: a backend
;; picks WHICH agent CLI runs (claude, codex), a frontend picks HOW the
;; session is presented and driven.  Today there is exactly one
;; registered frontend, the web GUI (daemon + SDK session + xwidget
;; webview over the classic input panel); the registry itself stays in
;; place as the seam a future second frontend would land in, and as
;; what makes selecting an unsupported pairing fail loudly rather than
;; silently (see the next paragraph).
;;
;; The two axes are orthogonal in the UX (`SPC o c' opens whatever the
;; workspace's frontend is, for whatever its backend is) but NOT in
;; implementation: the gui frontend drives sessions through the claude
;; Agent SDK, so it declares `supported-backends' and selection
;; validates the pair loudly instead of launching a broken hybrid.  This
;; is what makes the still-registered `codex' backend fail loudly when
;; resolved for presentation, rather than silently opening a session no
;; frontend can actually drive.
;;
;; Dispatch points that previously hand-branched on the gui (do-send,
;; the interrupt commands, and — via `zettel-workspace--frontend-boot-session'
;; — the paths that BIRTH a workspace) resolve through this registry.
;; A workspace carries its frontend in the `:frontend' plist key,
;; defaulting to `zettel-workspace-default-frontend' — which is the gui: the
;; web view is the out-of-the-box presentation for every workspace
;; (generated, hand-created, restored, or opened cold).
;;
;; `:frontend' is written DELIBERATELY, via
;; `zettel-workspace--ws-choose-frontend' (which also marks
;; `:frontend-explicit').  Only a deliberate choice is restored across a
;; restart; a workspace that never chose one re-resolves from the
;; default every time, via `zettel-workspace--frontend-default-for-ws' — so a
;; workspace that has only ever ridden the default follows the default
;; forward if it is ever changed, rather than being pinned to whatever
;; it happened to open under once.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.

(require 'cl-lib)

(declare-function zettel-workspace--ws-get "zettel-workspace-workspace" (ws key))
(declare-function zettel-workspace--ws-put "zettel-workspace-workspace" (ws key val))
(declare-function zettel-workspace--note-panels-shown "zettel-workspace-panels" (ws))
(defun zettel-workspace--ws-backend-name (_ws)
  "Return the backend WS runs under: `claude', always.

backend.el and codex.el are DEAD — a second vendor is a future shim, not
a second Emacs backend — so this axis has exactly one value.  It survives
as a function rather than being deleted because the frontend registry's
capability check is genuinely two-axis and the vendor oneof stays
extensible in the contract; the day a second vendor lands, the daemon
tells us which one a workspace runs and this reads it from there."
  'claude)

;;;; ---- Struct ---------------------------------------------------------------

(cl-defstruct (zettel-workspace-frontend
               (:constructor zettel-workspace-frontend-create)
               (:copier nil))
  "One presentation frontend for agent sessions.

NAME is the identifying symbol (e.g. `gui').

OPEN-FN (WS): open/start the frontend for WS — launch whatever the
frontend needs (daemon session + webview) and show it.
BOOT-FN (WS PROJECT-DIR-HINT ACTIVE-ENV-HINT): start WS's session
WITHOUT showing it — the headless half of OPEN-FN, used by the birth
and restore paths (worktree creation, snapshot restore), which run in
the CALLER's frame and must not mount the new workspace's view into
it.  The hints are `zettel-workspace--initialize-ws-env' hints (the creation
paths know the worktree path and environment before any state file
exists).  The view follows later, when the user actually switches to
WS (`:pending-show-panels').
KILL-FN (WS): destroy WS's session AND its view.
CANCEL-DETACHED-FN (WS): stop WS's DETACHED background agents — the
subagents and shells still working after the turn that launched them
ended.  Distinct from INTERRUPT-FN and never a variant of it: an
interrupt ends the TURN, and detached work has outlived its turn by
definition, so an interrupt aimed at it is a guaranteed no-op.
Returns non-nil when the cancel was dispatched, nil when it was not.
Optional: a frontend without it simply cannot reach detached work, and
`zettel-workspace--frontend-dispatch-cancel-detached' says so loudly rather
than quietly dispatching an interrupt that would do nothing.
RUNNING-P-FN (WS): non-nil when WS has a live session on this frontend.
SHOW-FN (WS): make an already-running session's view visible.
HIDE-FN (WS): hide the view without killing the session.
RESTART-FN (WS): hard-restart the session.

SUPPORTED-BACKENDS is the list of backend name symbols this frontend
can drive; selection validates the pair against it.  This is what
makes the still-registered `codex' backend fail loudly (via
`zettel-workspace--frontend-default-for-ws') rather than silently, since the
gui does not list it here.

SUPPORTED-ENVS is the same idea on the environment axis: the list of
`zettel-workspace--environment-keys' values this frontend can run a session
in.  Every registered frontend currently supports the sole surviving
environment (`:bare-metal'), so the axis rules nothing out today; it
remains the seam a containerized environment would be gated on.
Resolution (`zettel-workspace--frontend-default-for-ws') and validation
(`zettel-workspace--frontend-validate-pair') both honor it.

DURABLE-SESSION-ID-FN (WS): the DURABLE claude session uuid of WS's
live session on this frontend, or nil.  ADOPT-SESSION-FN (WS
CLAUDE-SESSION-ID ON-SUCCESS ON-FAILURE): asynchronously bind WS to a
session resuming that uuid, invoking exactly one continuation before
the next open continues the conversation.  Both optional: a frontend
without them simply cannot carry a conversation into an adopting
session.  Currently unexercised with a single registered frontend (the
cross-frontend switch that used to drive them is gone), but kept as
capabilities the registry offers any frontend that lands next to the
gui."
  name
  open-fn
  boot-fn
  kill-fn
  cancel-detached-fn
  running-p-fn
  show-fn
  hide-fn
  restart-fn
  supported-backends
  supported-envs
  durable-session-id-fn
  adopt-session-fn)

;;;; ---- Registry ---------------------------------------------------------------

(defvar zettel-workspace--frontends (make-hash-table :test #'eq)
  "Registry of known frontends, keyed by `zettel-workspace-frontend-name' symbol.")

(defun zettel-workspace-register-frontend (frontend)
  "Register FRONTEND in `zettel-workspace--frontends', replacing any same-named
one.
Signals when FRONTEND is not an `zettel-workspace-frontend' struct or a
required slot is missing — a partially-defined frontend is a bug, not
a configuration to cope with."
  (unless (zettel-workspace-frontend-p frontend)
    (zettel-workspace--log '(:zettel-workspace-central "frontend registration is process-wide") "frontend-register: rejected non-frontend value={value}" :value (prin1-to-string frontend))
    (error "zettel-workspace-register-frontend: not a frontend struct: %S" frontend))
  (dolist (slot '(name open-fn boot-fn kill-fn running-p-fn
                  supported-backends supported-envs))
    (unless (funcall (intern (format "zettel-workspace-frontend-%s" slot)) frontend)
      (zettel-workspace--log '(:zettel-workspace-central "frontend registration is process-wide") "frontend-register: rejected frontend={frontend} missing-slot={missing_slot}"
                       :frontend (prin1-to-string (zettel-workspace-frontend-name frontend)) :missing_slot slot)
      (error "zettel-workspace-register-frontend: frontend %S is missing slot %s"
             (zettel-workspace-frontend-name frontend) slot)))
  (puthash (zettel-workspace-frontend-name frontend) frontend zettel-workspace--frontends)
  (zettel-workspace--log '(:zettel-workspace-central "frontend registration is process-wide") "frontend-register: frontend={frontend} backends={backends} envs={envs}"
                   :frontend (zettel-workspace-frontend-name frontend)
                   :backends (prin1-to-string (zettel-workspace-frontend-supported-backends frontend))
                   :envs (prin1-to-string (zettel-workspace-frontend-supported-envs frontend))))

(defun zettel-workspace-frontend-get (name &optional ws)
  "Return the registered frontend named NAME (a symbol).
Signals when no such frontend is registered — callers must never
silently fall back to a different presentation."
  (let ((frontend (gethash name zettel-workspace--frontends))
        ;; A registry inspection with no workspace is deliberately process-wide.
        (scope (if ws ws '(:zettel-workspace-central "frontend registry lookup has no workspace subject"))))
    (if frontend
        (progn
          (zettel-workspace--log-decision (list 'frontend-get scope name) t
                                    scope "frontend-get: frontend={frontend} found=t" :frontend name)
          frontend)
      (zettel-workspace--log scope "frontend-get: frontend={frontend} found=nil -> error" :frontend name)
      (error "zettel-workspace-frontend-get: no frontend registered under `%s'" name))))

(defun zettel-workspace--frontend-names ()
  "Return the list of registered frontend name symbols."
  (let (names)
    (maphash (lambda (name _fe) (push name names)) zettel-workspace--frontends)
    (nreverse names)))

;;;; ---- Selection ---------------------------------------------------------------

(defcustom zettel-workspace-default-frontend 'gui
  "Name of the frontend used for workspaces without a `:frontend' override.

The web GUI is the out-of-the-box presentation for EVERY workspace,
however it comes into being: generated (the workspace-generation
dispatch), hand-created (`SPC TAB n'), restored from a snapshot or a
state file, or opened cold with `SPC o c'.  It is currently the ONLY
registered frontend.

The default is CAPABILITY-CONSTRAINED, not absolute: a workspace whose
backend the gui cannot drive (a codex workspace) resolves to whichever
registered frontend can — see `zettel-workspace--frontend-default-for-ws'.
With only the gui registered, and the gui unable to drive codex, a
codex workspace's resolution currently signals rather than resolving
to anything; this value becomes meaningful again once a second
frontend is registered."
  :type 'symbol
  :group 'zettel-workspace)

(defun zettel-workspace--frontend-supports-ws-p (fe backend env &optional ws)
  "Return non-nil when frontend FE can drive BACKEND in ENV.
ENV nil (the workspace's `:active-env' is not hydrated yet) constrains
nothing — the environment axis only rules a frontend out once the
workspace has actually declared one."
  (let* ((backend-supported (memq backend (zettel-workspace-frontend-supported-backends fe)))
         (env-unhydrated (null env))
         (env-supported (or env-unhydrated
                            (memq env (zettel-workspace-frontend-supported-envs fe))))
         (supported (and backend-supported env-supported)))
    ;; This runs once for every registry candidate during resolution.
    (zettel-workspace--log-decision
     (list 'frontend-supports ws (zettel-workspace-frontend-name fe))
     (list backend env supported)
     ws "frontend-supports: frontend={frontend} backend={backend} backend-supported={backend_supported} env={env} env-unhydrated={env_unhydrated} env-supported={env_supported} supported={supported}"
     :frontend (zettel-workspace-frontend-name fe) :backend backend :backend_supported backend-supported :env env :env_unhydrated env-unhydrated
     :env_supported env-supported :supported supported)
    supported))

(defun zettel-workspace--frontend-default-for-ws (ws)
  "Return the frontend name a workspace WS with no `:frontend' is presented under.

`zettel-workspace-default-frontend' when it can drive WS's backend and
environment; otherwise the first registered frontend that can.

The second clause is capability RESOLUTION, not a fallback that papers
over an error: a codex workspace has no gui to be presented under, so
for it the default names a presentation that does not exist.  Picking
the frontend that CAN present them is the only correct reading of
\"the default\"; there is no failure here to swallow.  When NO
registered frontend can drive the pair, that IS a failure, and it
signals."
  (let* ((backend (zettel-workspace--ws-backend-name ws))
         (env (zettel-workspace--ws-get ws :active-env))
         (default (zettel-workspace-frontend-get zettel-workspace-default-frontend ws)))
    (if (zettel-workspace--frontend-supports-ws-p default backend env ws)
        (let ((resolved (zettel-workspace-frontend-name default)))
          (zettel-workspace--log-decision
           (list 'default-for-ws ws) (list backend env zettel-workspace-default-frontend resolved)
           ws "default-for-ws: backend={backend} env={env} default={default} default-supported=t resolved={resolved}"
           :backend backend :env env :default zettel-workspace-default-frontend :resolved resolved)
          resolved)
      (let ((capable (seq-find (lambda (name)
                                 (zettel-workspace--frontend-supports-ws-p
                                  (zettel-workspace-frontend-get name ws) backend env ws))
                               (zettel-workspace--frontend-names))))
        (unless capable
          (zettel-workspace--log ws "default-for-ws: backend={backend} env={env} default={default} default-supported=nil capable=nil -> error"
                           :backend backend :env env :default zettel-workspace-default-frontend)
          (error "zettel: no registered frontend can drive backend `%s' in env `%s' (ws=%s)"
                 backend env ws))
        (zettel-workspace--log ws "default-for-ws: backend={backend} env={env} default={default} default-supported=nil resolved={resolved}"
                         :backend backend :env env :default zettel-workspace-default-frontend :resolved capable)
        capable))))

(defun zettel-workspace--ws-frontend-name (ws)
  "Return the frontend name symbol for workspace WS.
The workspace's `:frontend' property wins; otherwise the
capability-constrained default (`zettel-workspace--frontend-default-for-ws')."
  (or (zettel-workspace--ws-get ws :frontend)
      (zettel-workspace--frontend-default-for-ws ws)))

(defun zettel-workspace--ws-choose-frontend (ws name)
  "Record NAME as WS's DELIBERATE frontend choice.

Two writes, and the second is the point: `:frontend' is the resolution
key, while `:frontend-explicit' marks the value as CHOSEN rather than
merely resolved-to.  Only a chosen frontend is restored across an
Emacs restart (the daemon's pushed views); a workspace with no
`:frontend' of its own re-resolves from the default every time
\(`zettel-workspace--frontend-default-for-ws'), which is what lets a
workspace that only ever rode the default follow the default forward
if it is ever changed, instead of being pinned to whatever it happened
to open under once."
  (zettel-workspace--ws-put ws :frontend name)
  (zettel-workspace--ws-put ws :frontend-explicit t)
  (zettel-workspace--log ws "ws-choose-frontend: frontend={frontend} explicit=t" :frontend name))

(defun zettel-workspace--ws-frontend (ws)
  "Return the resolved frontend struct for workspace WS.
Signals via `zettel-workspace-frontend-get' when the named frontend is not
registered."
  (zettel-workspace-frontend-get (zettel-workspace--ws-frontend-name ws) ws))

(defun zettel-workspace--ws-gui-frontend-p (ws)
  "Return non-nil when WS's frontend is the web GUI."
  (let* ((frontend (zettel-workspace--ws-frontend-name ws))
         (gui-p (eq frontend 'gui)))
    (zettel-workspace--log-decision (list 'ws-gui-frontend-p ws) frontend
                              ws "ws-gui-frontend-p: frontend={frontend} gui-p={gui_p}" :frontend frontend :gui_p gui-p)
    gui-p))

(defun zettel-workspace--frontend-validate-pair (frontend-name backend-name &optional env ws)
  "Signal `user-error' unless FRONTEND-NAME can drive BACKEND-NAME in ENV.
ENV, when non-nil, is the workspace's `:active-env'.  Every registered
frontend supports the sole surviving environment, so today only the
BACKEND axis can rule a pair out; the ENV check is what a containerized
environment would be gated on.
Returns t when the combination is valid."
  (let ((fe (zettel-workspace-frontend-get frontend-name ws)))
    (unless (memq backend-name (zettel-workspace-frontend-supported-backends fe))
      (zettel-workspace--log ws "frontend-validate-pair: frontend={frontend} backend={backend} env={env} backend-supported=nil supported-backends={supported_backends} -> reject"
                       :frontend frontend-name :backend backend-name :env env
                       :supported_backends (prin1-to-string (zettel-workspace-frontend-supported-backends fe)))
      (user-error "zettel: the %s frontend cannot drive the %s backend (supported: %s)"
                  frontend-name backend-name
                  (mapconcat #'symbol-name
                             (zettel-workspace-frontend-supported-backends fe) ", ")))
    (when (and env (not (memq env (zettel-workspace-frontend-supported-envs fe))))
      (zettel-workspace--log ws "frontend-validate-pair: frontend={frontend} backend={backend} env={env} backend-supported=t env-supported=nil supported-envs={supported_envs} -> reject"
                       :frontend frontend-name :backend backend-name :env env
                       :supported_envs (prin1-to-string (zettel-workspace-frontend-supported-envs fe)))
      (user-error "zettel: the %s frontend cannot run a %s session (supported: %s)"
                  frontend-name env
                  (mapconcat #'symbol-name
                             (zettel-workspace-frontend-supported-envs fe) ", ")))
    (zettel-workspace--log ws "frontend-validate-pair: frontend={frontend} backend={backend} env={env} backend-supported=t env-supported={env_supported} -> accept"
                     :frontend frontend-name :backend backend-name :env env
                     :env_supported (or (null env) (memq env (zettel-workspace-frontend-supported-envs fe))))
    t))

(defun zettel-workspace--frontend-validate-for-ws (frontend-name ws)
  "Signal `user-error' unless FRONTEND-NAME can present workspace WS.
The ws-shaped form of `zettel-workspace--frontend-validate-pair': validates
both capability axes (WS's backend and its `:active-env')."
  (zettel-workspace--frontend-validate-pair frontend-name
                                      (zettel-workspace--ws-backend-name ws)
                                      (zettel-workspace--ws-get ws :active-env)
                                      ws))

;;;; ---- Dispatch helpers ----------------------------------------------------------

(defun zettel-workspace--frontend-dispatch-cancel-detached (ws)
  "Cancel WS\='s detached background agents through its frontend.
Returns the capability\='s own value: non-nil when the cancel was
dispatched, nil when it was not.

A frontend with NO such capability is a loud nil, never a silent
fallback to the interrupt.  The whole point of this command is that an
interrupt cannot reach detached work, so quietly sending one instead
would report a stop that provably did nothing."
  (let* ((fe (zettel-workspace--ws-frontend ws))
         (frontend (zettel-workspace-frontend-name fe))
         (cancel-fn (zettel-workspace-frontend-cancel-detached-fn fe)))
    (if (not cancel-fn)
        (progn
          (zettel-workspace--warn ws "frontend-dispatch-cancel-detached: frontend={frontend} has NO cancel capability; detached agents are unreachable from here"
                            :frontend frontend)
          nil)
      (let ((result (funcall cancel-fn ws)))
        (zettel-workspace--log ws "frontend-dispatch-cancel-detached: frontend={frontend} result={result}"
                         :frontend frontend :result (prin1-to-string result))
        result))))

(defun zettel-workspace--frontend-dispatch-view (ws operation accessor)
  "Run WS's frontend ACCESSOR for view OPERATION and record its outcome.
ACCESSOR receives the resolved `zettel-workspace-frontend' and returns the view
capability to invoke.  OPERATION is the diagnostic name (`show' or `hide')."
  (let* ((fe (zettel-workspace--ws-frontend ws))
         (frontend (zettel-workspace-frontend-name fe))
         (result (funcall (funcall accessor fe) ws)))
    (zettel-workspace--log ws "frontend-dispatch-{operation}: frontend={frontend} result={result}"
                     :operation operation :frontend frontend :result (prin1-to-string result))
    result))

(defun zettel-workspace--frontend-dispatch-show (ws)
  "Make WS's already-running session visible through its frontend.
Showing the panels clears any explicit-close preference
\(`zettel-workspace--note-panels-shown'): once they are back on screen the
panels-open default applies again, so a later switch re-shows them.  This
is the frontend-agnostic show choke every programmatic show reaches
\(the switch restore, the armed-landing drain, the frame reclaim, the
window-change layout repair, and `zettel-workspace-focus-input')."
  (zettel-workspace--note-panels-shown ws)
  (zettel-workspace--frontend-dispatch-view ws 'show #'zettel-workspace-frontend-show-fn))

(defun zettel-workspace--frontend-dispatch-hide (ws)
  "Put WS's view away through its frontend, leaving the session running.
Pure view teardown.  The `:repl-state' bookkeeping that goes with a close
is NOT a frontend concern — it belongs to the close command
\(`zettel-workspace--on-simple-close'), which owns it
once for every frontend rather than leaving each frontend to remember it.
Leaving that to the frontends is exactly how the gui came to close without
ever marking itself `:inactive', which in turn left the sidebar showing a
torn-down workspace as live."
  (zettel-workspace--frontend-dispatch-view ws 'hide #'zettel-workspace-frontend-hide-fn))

;; `zettel-workspace--frontend-boot-session' is DELETED.  It was the single boot
;; door for the paths that brought a workspace into existence from disk --
;; the snapshot restore and `zettel-workspace--establish-workspace' -- and both
;; are gone: THE DAEMON owns session lifecycle, CreateWorkspace creates and
;; registers, and Emacs opens tabs from the roster stream on connect.  There
;; is nothing left for Emacs to boot, so the door is removed rather than
;; kept as an unreachable entry point.

(provide 'frontends)

;;; frontends.el ends here
