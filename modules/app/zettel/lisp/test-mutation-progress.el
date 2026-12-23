;;; test-mutation-progress.el --- ERT tests for mutation-progress.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-mutation-progress.el -f ert-run-tests-batch-and-exit
;;
;; The correlation seat matches a decoded WorkspaceMutationProgress push to the
;; command that minted its op id, dispatches its step to the registered
;; callbacks, and drops a terminal op.  These tests drive it with decoded
;; plists — the wire codec is covered by test-wire-host.el — and reset the
;; pending table so each case starts clean.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defun zettel-workspace-test-mp--reset ()
  "Empty the pending-ops table so a test starts with no registrations."
  (clrhash zettel-workspace-mutation-progress--pending))

(defun zettel-workspace-test-mp--progress (op-id step-arm step-value)
  "Build a decoded WorkspaceMutationProgress for OP-ID's create STEP-ARM."
  (list :op-id op-id
        :event (list :arm :create
                     :value (list :arm step-arm :value step-value))))

(ert-deftest zettel-workspace-test-mp-stage-dispatches-to-on-stage ()
  "A stage step calls the op's on-stage callback with the stage keyword."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register "op-1" :on-stage (lambda (s) (setq got s)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--progress "op-1" :entered-stage :deriving-name))
    ;; Assert.
    (should (eq got :deriving-name))))

(ert-deftest zettel-workspace-test-mp-waiting-for-network-dispatches-and-keeps-the-op ()
  "A create held for the network is told to its callback and is NOT terminal:
its creation arrives later on the same op."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register
     "op-w" :on-waiting-for-network (lambda (v) (setq got v)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--progress "op-w" :waiting-for-network '(:create (:id "create-1"))))
    ;; Assert.
    (should (equal got '(:create (:id "create-1"))))
    (should (gethash "op-w" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-waiting-for-requester-turn-dispatches-and-keeps-the-op ()
  "A create held for its requester's first turn is told to its callback and
is NOT terminal: its creation arrives later on the same op."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register
     "op-t" :on-waiting-for-requester-turn (lambda (v) (setq got v)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--progress "op-t" :waiting-for-requester-turn '(:create (:id "create-1"))))
    ;; Assert.
    (should (equal got '(:create (:id "create-1"))))
    (should (gethash "op-t" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-create-words-the-wait-and-the-join ()
  "A held create and a joined one each have a sentence, and neither is FAILED."
  ;; Arrange / Act / Assert.
  (dolist (phase '(:waiting-for-network :joined))
    (let ((template (alist-get phase (alist-get :create zettel-workspace-workspace-progress-phases))))
      (should template)
      (should-not (string-match-p "FAILED" template)))))

(ert-deftest zettel-workspace-test-mp-succeeded-dispatches-and-forgets ()
  "A succeeded step calls on-succeeded with the value and drops the op."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register "op-2" :on-succeeded (lambda (v) (setq got v)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--progress
      "op-2" :succeeded (list :workspace '(:id "w" :dir "/d") :name "minted")))
    ;; Assert.
    (should (equal (plist-get got :name) "minted"))
    (should-not (gethash "op-2" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-failed-dispatches-arm-and-detail-and-forgets ()
  "A failed step calls on-failed with the failure arm and detail, then forgets."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got-arm got-detail)
    (zettel-workspace-mutation-progress-register
     "op-3" :on-failed (lambda (arm detail) (setq got-arm arm got-detail detail)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--progress "op-3" :failed (list :arm :internal :value "boom")))
    ;; Assert.
    (should (eq got-arm :internal))
    (should (equal got-detail "boom"))
    (should-not (gethash "op-3" zettel-workspace-mutation-progress--pending))))

;;;; ---- The shared step dispatch ----

(ert-deftest zettel-workspace-test-mp-dispatch-steps-words-a-failure-through-its-mapper ()
  "A failed step reaches on-failed as the list its FAILURE mapper answers."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register "op-s" :on-failed (lambda (&rest args) (setq got args)))
    ;; Act.
    (zettel-workspace-mutation-progress--dispatch-steps
     "op-s" (gethash "op-s" zettel-workspace-mutation-progress--pending)
     '(:arm :failed :value (:internal "no"))
     (lambda (value) (list :internal (plist-get value :internal))))
    ;; Assert.
    (should (equal got '(:internal "no")))
    (should-not (gethash "op-s" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-dispatch-steps-records-an-unknown-step ()
  "A step the dispatch does not know is recorded at ERROR, and the op stays."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (zettel-workspace-mutation-progress-register "op-u" :on-stage #'ignore)
  (let (errors)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into errors)))
      ;; Act.
      (zettel-workspace-mutation-progress--dispatch-steps
       "op-u" (gethash "op-u" zettel-workspace-mutation-progress--pending)
       '(:arm :sideways :value nil) #'zettel-workspace-mutation-progress--arm-failure))
    ;; Assert.
    (should (string-match-p "elisp.mutation-progress.unknown-step op-id=op-u" (car errors)))
    (should (gethash "op-u" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-arm-failure-splits-an-arm-shaped-value ()
  "An arm-shaped failed value becomes the (ARM VALUE) on-failed takes."
  (should (equal (zettel-workspace-mutation-progress--arm-failure '(:arm :internal :value "x"))
                 '(:internal "x"))))

;;;; ---- Kill ----

(ert-deftest zettel-workspace-test-mp-kill-success-dispatches-and-forgets ()
  "An accepted kill's success calls on-succeeded and drops the op."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (called)
    (zettel-workspace-mutation-progress-register "op-t" :on-succeeded (lambda (_) (setq called t)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (list :op-id "op-t" :event (list :arm :kill :value '(:arm :succeeded :value nil))))
    ;; Assert.
    (should called)
    (should-not (gethash "op-t" zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-test-mp-a-kill-failure-is-its-internal-sentence ()
  "A failed kill reaches on-failed as the internal arm with its sentence."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register "op-k" :on-failed (lambda (&rest args) (setq got args)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     '(:op-id "op-k" :event (:arm :kill :value (:arm :failed :value (:internal "could not stop")))))
    ;; Assert.
    (should (equal got '(:internal "could not stop")))))

(ert-deftest zettel-workspace-test-mp-unknown-op-is-dropped-quietly ()
  "A progress event for an op this Emacs never registered is dropped, not erred."
  ;; Arrange: nothing registered.
  (zettel-workspace-test-mp--reset)
  ;; Act / Assert: handling does not signal, and registers nothing.
  (zettel-workspace-mutation-progress-handle
   (zettel-workspace-test-mp--progress "op-x" :entered-stage :deriving-name))
  (should-not (gethash "op-x" zettel-workspace-mutation-progress--pending)))

(ert-deftest zettel-workspace-test-mp-new-op-id-is-unique ()
  "Two minted op ids differ, so two concurrent creates never collide."
  ;; Act.
  (let ((a (zettel-workspace-mutation-progress-new-op-id))
        (b (zettel-workspace-mutation-progress-new-op-id)))
    ;; Assert.
    (should-not (equal a b))))

;;;; ---- The open arm -----------------------------------------------------

(defun zettel-workspace-test-mp--open-progress (op-id stage)
  "Build a decoded WorkspaceMutationProgress for OP-ID's open STAGE."
  (list :op-id op-id :event (list :arm :open :value (list :stage stage))))

(ert-deftest zettel-workspace-test-mp-open-stage-dispatches-to-on-stage ()
  "An open stage calls the op's on-stage callback with the stage keyword."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (got)
    (zettel-workspace-mutation-progress-register "op-o1" :on-stage (lambda (s) (setq got s)))
    ;; Act.
    (zettel-workspace-mutation-progress-handle
     (zettel-workspace-test-mp--open-progress "op-o1" :starting-session))
    ;; Assert.
    (should (eq got :starting-session))))

(ert-deftest zettel-workspace-test-mp-open-stage-keeps-the-op-registered ()
  "An open has no terminal step on this channel, so a stage never drops it."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (zettel-workspace-mutation-progress-register "op-o2" :on-stage #'ignore)
  ;; Act.
  (zettel-workspace-mutation-progress-handle
   (zettel-workspace-test-mp--open-progress "op-o2" :checking-build))
  ;; Assert.
  (should (gethash "op-o2" zettel-workspace-mutation-progress--pending)))

(ert-deftest zettel-workspace-test-mp-open-without-a-stage-is-reported ()
  "An open event carrying no stage is a contract breach, not a silent drop."
  ;; Arrange.
  (zettel-workspace-test-mp--reset)
  (let (errors)
    (zettel-workspace-mutation-progress-register "op-o3" :on-stage #'ignore)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) errors))))
      ;; Act.
      (zettel-workspace-mutation-progress-handle
       (zettel-workspace-test-mp--open-progress "op-o3" nil)))
    ;; Assert.
    (should errors)))

;;;; ---- The one reporting function ---------------------------------------

(defun zettel-workspace-test-mp--echoed (thunk)
  "Return the sentences `zettel-workspace--backend-phase' echoed while THUNK ran."
  (let (said)
    (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase)
               (zettel-workspace-test--record-into said)))
      (funcall thunk))
    (nreverse said)))

(ert-deftest zettel-workspace-test-mp-report-echoes-a-phase-with-no-detail ()
  "A template with no hole is echoed as written."
  ;; Arrange / Act.
  (let ((said (zettel-workspace-test-mp--echoed
               (lambda () (zettel-workspace-workspace-progress-report :open :starting-session)))))
    ;; Assert.
    (should (equal said '("starting the workspace's session…")))))

(ert-deftest zettel-workspace-test-mp-report-fills-the-template-hole ()
  "A template's hole is filled by the caller's detail."
  ;; Arrange / Act.
  (let ((said (zettel-workspace-test-mp--echoed
               (lambda ()
                 (zettel-workspace-workspace-progress-report
                  :create :completed "fix-the-login-test")))))
    ;; Assert.
    (should (equal said '("workspace created: fix-the-login-test")))))

(ert-deftest zettel-workspace-test-mp-report-passes-details-as-format-arguments ()
  "The phase's TEMPLATE reaches the log as its site's template, each hole a
named value, so no runtime value can become part of an operation name."
  ;; Arrange.
  (let (templates)
    (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) templates))))
      ;; Act.
      (zettel-workspace-workspace-progress-report :create :completed "minted"))
    ;; Assert.
    (should (equal templates '("workspace created: {detail_1}")))))

(ert-deftest zettel-workspace-test-mp-report-records-a-failure-at-error ()
  "A failed phase is in the durable record at the level a failure deserves."
  ;; Arrange.
  (let (errors)
    (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--emit-error)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) errors))))
      ;; Act.
      (zettel-workspace-workspace-progress-report :create :failed "the worktree add failed"))
    ;; Assert.
    (should errors)))

(ert-deftest zettel-workspace-test-mp-report-refuses-an-unknown-phase ()
  "A phase with no template is reported as the caller bug it is, not invented."
  ;; Arrange.
  (let (errors said)
    (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) said)))
              ((symbol-function 'zettel-workspace--emit-error)
               (lambda (_ws fmt &rest _args) (push (zettel-workspace-log-site-template fmt) errors))))
      ;; Act / Assert.
      (should-not (zettel-workspace-workspace-progress-report :open :teleporting))
      (should errors)
      (should-not said))))

(ert-deftest zettel-workspace-test-mp-report-refuses-an-unknown-kind ()
  "A kind with no phases is refused for the same reason an unknown phase is."
  ;; Arrange.
  (cl-letf (((symbol-function 'zettel-workspace--emit-backend-phase) (lambda (&rest _) nil))
            ((symbol-function 'zettel-workspace--emit-error) (lambda (&rest _) nil)))
    ;; Act / Assert.
    (should-not (zettel-workspace-workspace-progress-report :teleport :requested))))

(ert-deftest zettel-workspace-test-mp-every-kind-states-the-three-universal-phases ()
  "Every way of making or restoring a workspace can say it asked, it landed,
and it failed -- that is what makes the vocabulary one vocabulary."
  ;; Arrange / Act / Assert.
  (dolist (kind '(:create :open :register :register-repository))
    (dolist (phase '(:requested :completed :failed))
      (should (alist-get phase (alist-get kind zettel-workspace-workspace-progress-phases))))))

(ert-deftest zettel-workspace-test-mp-open-states-every-daemon-stage ()
  "Every stage the daemon's WorkspaceOpenStage oneof can push has a sentence.
A stage with none would reach the user as the caller bug report instead of
as progress."
  ;; Arrange / Act / Assert.
  (dolist (stage '(:checking-worktree :restoring-worktree :starting-session
                   :clearing-finished :checking-build))
    (should (alist-get stage (alist-get :open zettel-workspace-workspace-progress-phases)))))

(ert-deftest zettel-workspace-test-mp-create-states-every-daemon-stage ()
  "Every stage the daemon's WorkspaceCreateStage oneof can push has a sentence."
  ;; Arrange / Act / Assert.
  (dolist (stage '(:deriving-name :creating-worktree :starting-session))
    (should (alist-get stage (alist-get :create zettel-workspace-workspace-progress-phases)))))

(ert-deftest zettel-workspace-test-mp-create-states-the-daemon-s-acceptance ()
  "A create's option-B ack has a sentence, so the whole sequence -- accepted,
the daemon's stages, created or FAILED -- reaches the minibuffer."
  ;; Arrange / Act.
  (let ((said (zettel-workspace-test-mp--echoed
               (lambda () (zettel-workspace-workspace-progress-report :create :accepted)))))
    ;; Assert.
    (should (equal said '("creating workspace: request accepted…")))))

(ert-deftest zettel-workspace-test-mp-create-echoes-starting-the-session ()
  "A create's starting_session stage reaches the minibuffer in its own words."
  ;; Arrange / Act.
  (let ((said (zettel-workspace-test-mp--echoed
               (lambda () (zettel-workspace-workspace-progress-report :create :starting-session)))))
    ;; Assert.
    (should (equal said '("creating workspace: starting its session…")))))

(ert-deftest zettel-workspace-test-mp-create-in-flight-lines-say-creating-workspace ()
  "Every in-flight create line opens with \"creating workspace\": the first
daemon stage replaces Emacs's own line within milliseconds, so a stage line
without the denotation would hide that a workspace is being created."
  ;; Arrange.
  (let ((in-flight (cl-remove-if (lambda (entry) (memq (car entry) '(:completed :failed)))
                                 (alist-get :create zettel-workspace-workspace-progress-phases))))
    ;; Act / Assert.
    (should in-flight)
    (dolist (entry in-flight)
      (should (string-prefix-p "creating workspace" (cdr entry))))))

(ert-deftest zettel-workspace-test-mp-create-lines-never-name-the-daemon ()
  "No create line names the daemon: which process does the work is not the
user's concern."
  ;; Arrange / Act / Assert.
  (dolist (entry (alist-get :create zettel-workspace-workspace-progress-phases))
    (should-not (string-match-p "daemon" (cdr entry)))))

(provide 'test-mutation-progress)

;;; test-mutation-progress.el ends here
