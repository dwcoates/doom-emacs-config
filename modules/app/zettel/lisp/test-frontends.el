;;; test-frontends.el --- ERT tests for frontends.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the presentation-frontend registry: struct/registration
;; invariants, workspace resolution, pair validation, dispatch, and the
;; selection/switch commands (capability fns mocked via cl-letf).
;;
;; Run with:
;;   emacs -batch -Q -l ert -l test-frontends.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Helpers -------------------------------------------------------------

(defun zettel-workspace-test--make-frontend (name &rest overrides)
  "Return a fully-populated test frontend NAME with optional OVERRIDES.
Supports the sole surviving environment (`:bare-metal') by default.  A
frontend that must NOT be able to run it overrides `:supported-envs' with
`(:containerized)' — the stand-in for the containerized environment the
env axis remains the seam for, and the only way left to exercise an
env-axis REJECTION now that every registered frontend runs `:bare-metal'."
  (apply #'zettel-workspace-frontend-create
         (append overrides
                 (list :name name
                       :open-fn #'ignore
                       :boot-fn #'ignore
                       :kill-fn #'ignore
                       :running-p-fn #'ignore
                       :show-fn #'ignore
                       :hide-fn #'ignore
                       :supported-backends '(claude)
                       :supported-envs '(:bare-metal)))))

(defmacro zettel-workspace-test--with-frontend-registry (&rest body)
  "Run BODY against a scratch copy of the frontend registry.

Also scratch-binds `zettel-workspace-default-frontend', because the default and
the registry it indexes into must have the SAME lifetime: a BODY that
rebinds the default to a BODY-local scratch frontend must not leave that
name in the global once BODY's registry copy is gone — and every later
test whose workspace carries no `:frontend' resolves through that
global."
  `(let ((zettel-workspace--frontends (copy-hash-table zettel-workspace--frontends))
         (zettel-workspace-default-frontend zettel-workspace-default-frontend))
     ,@body))

;;;; ---- Registration ----------------------------------------------------------

(ert-deftest zettel-workspace-test-frontends-builtin-gui-registered ()
  "Module load registers the gui frontend."
  ;; Assert
  (should (zettel-workspace-frontend-get 'gui)))

(ert-deftest zettel-workspace-test-frontends-process-wide-get-uses-central-scope ()
  "A frontend registry lookup without a workspace is explicitly central."
  ;; Arrange
  (let (scope)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-decision)
               (lambda (_key _decision ws _fmt &rest _args) (setq scope ws))))
      ;; Act
      (zettel-workspace-frontend-get 'gui)
      ;; Assert
      (should (equal scope
                     '(:zettel-workspace-central
                       "frontend registry lookup has no workspace subject"))))))

(ert-deftest zettel-workspace-test-frontends-vterm-not-registered ()
  "vterm is no longer a registered frontend — the gui is the only one.
The vterm frontend was deleted from production; a name lookup for it
must signal rather than resolve to anything."
  ;; Act / Assert
  (should-error (zettel-workspace-frontend-get 'vterm)))

(ert-deftest zettel-workspace-test-frontends-register-rejects-non-struct ()
  "Registering a non-struct signals."
  ;; Act / Assert
  (should-error (zettel-workspace-register-frontend "not-a-frontend")))

(ert-deftest zettel-workspace-test-frontends-register-rejects-missing-slot ()
  "Registering a frontend without a required capability signals."
  ;; Arrange — no :running-p-fn.
  (zettel-workspace-test--with-frontend-registry
   (should-error
    (zettel-workspace-register-frontend
     (zettel-workspace-frontend-create
      :name 'broken
      :open-fn #'ignore
      :kill-fn #'ignore
      :supported-backends '(claude))))))

(ert-deftest zettel-workspace-test-frontends-register-rejects-missing-boot-fn ()
  "Registering a frontend without a boot capability signals.
Every birth and restore path boots through it, so a frontend lacking one
would detonate at the next workspace creation, not here."
  ;; Arrange — every slot but :boot-fn.
  (zettel-workspace-test--with-frontend-registry
   (should-error
    (zettel-workspace-register-frontend
     (zettel-workspace-frontend-create
      :name 'broken
      :open-fn #'ignore
      :kill-fn #'ignore
      :running-p-fn #'ignore
      :supported-backends '(claude)
      :supported-envs '(:bare-metal))))))

(ert-deftest zettel-workspace-test-frontends-register-rejects-missing-supported-envs ()
  "Registering a frontend that declares no supported environments signals."
  ;; Arrange — every slot but :supported-envs.
  (zettel-workspace-test--with-frontend-registry
   (should-error
    (zettel-workspace-register-frontend
     (zettel-workspace-frontend-create
      :name 'broken
      :open-fn #'ignore
      :boot-fn #'ignore
      :kill-fn #'ignore
      :running-p-fn #'ignore
      :supported-backends '(claude))))))

(ert-deftest zettel-workspace-test-frontends-get-unknown-signals ()
  "Resolving an unregistered frontend signals, never falls back."
  ;; Act / Assert
  (should-error (zettel-workspace-frontend-get 'holograph)))

;;;; ---- Resolution ---------------------------------------------------------------

(ert-deftest zettel-workspace-test-frontends-ws-resolution-prefers-plist ()
  "The workspace's :frontend key wins over the default."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (zettel-workspace-register-frontend (zettel-workspace-test--make-frontend 'scratch))
     (zettel-workspace--ws-put "ws1" :frontend 'gui)
     (let ((zettel-workspace-default-frontend 'scratch))
       ;; Act / Assert
       (should (eq (zettel-workspace--ws-frontend-name "ws1") 'gui))
       (should (zettel-workspace--ws-gui-frontend-p "ws1"))))))

(ert-deftest zettel-workspace-test-frontends-ws-resolution-defaults ()
  "A workspace without :frontend resolves to the default."
  ;; Arrange — a scratch frontend stands in for "some other frontend",
  ;; since gui is the only one actually registered today.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (zettel-workspace-register-frontend (zettel-workspace-test--make-frontend 'scratch))
     (let ((zettel-workspace-default-frontend 'scratch))
       ;; Act / Assert
       (should (eq (zettel-workspace--ws-frontend-name "ws1") 'scratch))
       (should-not (zettel-workspace--ws-gui-frontend-p "ws1"))))))

(ert-deftest zettel-workspace-test-frontends-shipped-default-is-gui ()
  "The frontend shipped as the default is the web gui, not the vterm TUI.
Reads the defcustom's STANDARD value, so a `setq' anywhere in load order
cannot make this pass by accident."
  ;; Act
  (let ((shipped (eval (car (get 'zettel-workspace-default-frontend 'standard-value)) t)))
    ;; Assert
    (should (eq shipped 'gui))))

(ert-deftest zettel-workspace-test-frontends-ws-resolution-defaults-to-gui-out-of-the-box ()
  "Under the shipped default a workspace with no :frontend is a gui workspace."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace-default-frontend
           (eval (car (get 'zettel-workspace-default-frontend 'standard-value)) t)))
      ;; Act / Assert
      (should (zettel-workspace--ws-gui-frontend-p "ws1")))))

;;;; ---- Capability-constrained default ----------------------------------------------

(ert-deftest zettel-workspace-test-frontends-default-for-ws-uses-the-default ()
  "A claude/bare-metal workspace resolves to the default frontend itself."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :active-env :bare-metal)
    ;; Act / Assert
    (should (eq (zettel-workspace--frontend-default-for-ws "ws1") 'gui))))

(ert-deftest zettel-workspace-test-frontends-default-for-ws-unhydrated-env-unconstrained ()
  "Before the env is hydrated (nil :active-env) the env axis constrains nothing."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act / Assert — no :active-env on the plist at all.
    (should (eq (zettel-workspace--frontend-default-for-ws "ws1") 'gui))))

(ert-deftest zettel-workspace-test-frontends-default-for-ws-env-rules-out-the-default ()
  "An environment the default frontend cannot run resolves to one that can.
The default is capability-constrained on `:active-env' exactly as it is on
the backend; both shipped frontends run the sole surviving environment, so
the rejection is staged with a frontend that declares it cannot."
  ;; Arrange — the default runs only a containerized env; the ws is bare-metal.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (let ((zettel-workspace--frontends (make-hash-table :test #'eq)))
       (zettel-workspace-register-frontend
        (zettel-workspace-test--make-frontend 'bare-metal-capable))
       (zettel-workspace-register-frontend
        (zettel-workspace-test--make-frontend 'containerized-only
                                        :supported-envs '(:containerized)))
       (setq zettel-workspace-default-frontend 'containerized-only)
       (zettel-workspace--ws-put "ws1" :active-env :bare-metal)
       ;; Act / Assert
       (should (eq (zettel-workspace--frontend-default-for-ws "ws1")
                   'bare-metal-capable))))))

(ert-deftest zettel-workspace-test-frontends-ws-resolution-explicit-beats-the-constraint ()
  "An explicit `:frontend' is honored even where the constrained default differs."
  ;; Arrange — a codex workspace would otherwise resolve to vterm.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace--ws-put "ws1" :backend 'codex)
    (zettel-workspace--ws-put "ws1" :frontend 'gui)
    ;; Act / Assert — resolution reports the choice; validation is what refuses it.
    (should (eq (zettel-workspace--ws-frontend-name "ws1") 'gui))))

;;;; ---- Deliberate choice -----------------------------------------------------------

(ert-deftest zettel-workspace-test-frontends-choose-marks-the-choice-explicit ()
  "Choosing a frontend records it AND marks it as deliberate."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    ;; Act
    (zettel-workspace--ws-choose-frontend "ws1" 'placeholder)
    ;; Assert
    (should (eq (zettel-workspace--ws-get "ws1" :frontend) 'placeholder))
    (should (zettel-workspace--ws-get "ws1" :frontend-explicit))))

(ert-deftest zettel-workspace-test-frontends-validate-pair-accepts-supported ()
  "A supported frontend/backend pair validates.
A scratch frontend stands in for a second example beyond gui+claude,
since gui is the only frontend actually registered today."
  ;; Arrange
  (zettel-workspace-test--with-frontend-registry
   (zettel-workspace-register-frontend
    (zettel-workspace-test--make-frontend 'scratch :supported-backends '(codex)))
   ;; Act / Assert
   (should (zettel-workspace--frontend-validate-pair 'gui 'claude))
   (should (zettel-workspace--frontend-validate-pair 'scratch 'codex))))

(ert-deftest zettel-workspace-test-frontends-validate-pair-rejects-unsupported ()
  "gui+codex fails loudly until a codex shim exists."
  ;; Act / Assert
  (should-error (zettel-workspace--frontend-validate-pair 'gui 'codex)
                :type 'user-error))

(ert-deftest zettel-workspace-test-frontends-validate-pair-accepts-supported-env ()
  "A frontend that supports the environment validates against it.
The gui runs the sole surviving environment, so the env axis rules
nothing out today — but it is still checked, on both this and a
second (scratch) example."
  ;; Arrange
  (zettel-workspace-test--with-frontend-registry
   (zettel-workspace-register-frontend
    (zettel-workspace-test--make-frontend 'scratch :supported-backends '(codex)))
   ;; Act / Assert
   (should (zettel-workspace--frontend-validate-pair 'gui 'claude :bare-metal))
   (should (zettel-workspace--frontend-validate-pair 'scratch 'codex :bare-metal))))

(ert-deftest zettel-workspace-test-frontends-validate-pair-rejects-unsupported-env ()
  "An environment the frontend cannot run fails loudly, even on a valid backend.
Staged with a containerized-only frontend: the env axis is what a
containerized environment would be gated on, and it must still bite."
  ;; Arrange
  (zettel-workspace-test--with-frontend-registry
   (zettel-workspace-register-frontend
    (zettel-workspace-test--make-frontend 'containerized-only
                                    :supported-envs '(:containerized)))
   ;; Act / Assert — the backend axis passes; the env axis is what refuses.
   (should-error (zettel-workspace--frontend-validate-pair
                  'containerized-only 'claude :bare-metal)
                 :type 'user-error)))

(ert-deftest zettel-workspace-test-frontends-validate-pair-nil-env-skips-the-env-axis ()
  "A nil ENV validates the backend axis only."
  ;; Act / Assert
  (should (zettel-workspace--frontend-validate-pair 'gui 'claude nil)))

(ert-deftest zettel-workspace-test-frontends-validate-for-ws-reads-the-ws-env ()
  "The ws-shaped validator reads the workspace's env and refuses on it.
The backend axis alone would have let this pair through, so a validator
that forgot to pass `:active-env' would silently accept it."
  ;; Arrange — a bare-metal workspace, and a frontend that cannot run one.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (zettel-workspace-register-frontend
      (zettel-workspace-test--make-frontend 'containerized-only
                                      :supported-envs '(:containerized)))
     (zettel-workspace--ws-put "ws1" :active-env :bare-metal)
     ;; Act / Assert
     (should-error (zettel-workspace--frontend-validate-for-ws 'containerized-only "ws1")
                   :type 'user-error))))

;;;; ---- Dispatch ---------------------------------------------------------------------

(ert-deftest zettel-workspace-test-frontends-dispatch-cancel-detached-routes-by-ws ()
  "Detached-agent cancel dispatch reaches the workspace's own capability."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (let ((got nil))
       (zettel-workspace-register-frontend
        (zettel-workspace-test--make-frontend
         'probe :cancel-detached-fn (lambda (ws) (setq got ws) t)))
       (zettel-workspace--ws-put "ws1" :frontend 'probe)
       ;; Act / Assert
       (should (zettel-workspace--frontend-dispatch-cancel-detached "ws1"))
       (should (equal got "ws1"))))))

(ert-deftest zettel-workspace-test-frontends-dispatch-cancel-detached-without-capability-is-nil ()
  "A frontend with NO cancel capability answers nil rather than falling back."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (zettel-workspace-register-frontend (zettel-workspace-test--make-frontend 'probe))
     (zettel-workspace--ws-put "ws1" :frontend 'probe)
     ;; Act / Assert
     (should-not (zettel-workspace--frontend-dispatch-cancel-detached "ws1")))))

(ert-deftest zettel-workspace-test-frontends-register-accepts-a-frontend-without-cancel-detached ()
  "The cancel capability is OPTIONAL: registration does not require it.
It is a capability a frontend may not have, unlike the interrupt every
frontend must implement."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     ;; Act
     (zettel-workspace-register-frontend (zettel-workspace-test--make-frontend 'probe))
     ;; Assert
     (should (zettel-workspace-frontend-get 'probe)))))

(ert-deftest zettel-workspace-test-frontends-dispatch-show-routes-by-ws ()
  "Show dispatch reaches the workspace's frontend capability."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (let ((got nil))
       (zettel-workspace-register-frontend
        (zettel-workspace-test--make-frontend
         'probe :show-fn (lambda (ws) (setq got ws))))
       (zettel-workspace--ws-put "ws1" :frontend 'probe)
       ;; Act
       (zettel-workspace--frontend-dispatch-show "ws1")
       ;; Assert
       (should (equal got "ws1"))))))

;;;; ---- Headless boot ---------------------------------------------------------------

(ert-deftest zettel-workspace-test-frontends-dispatch-show-clears-explicit-close ()
  "Show dispatch clears the explicit-close preference so panels default
open again on a later switch."
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test--with-frontend-registry
     (zettel-workspace-register-frontend
      (zettel-workspace-test--make-frontend 'probe :show-fn #'ignore))
     (zettel-workspace--ws-put "ws1" :frontend 'probe)
     (zettel-workspace--ws-put "ws1" :panels-closed-by-user t)
     (zettel-workspace--frontend-dispatch-show "ws1")
     (should-not (zettel-workspace--ws-get "ws1" :panels-closed-by-user)))))
