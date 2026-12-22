;;; test-held-edit.el --- ERT tests for Zettel held-edit.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-held-edit.el -f ert-run-tests-batch-and-exit
;;
;; The composer is a REAL `zettel-workspace-input-mode' buffer, because the edit
;; state, the attachments and the history ring are buffer-local; the wire is
;; the one stub, `zettel-workspace-rpc-edit-held-prompt', which records each
;; request and answers with the scripted response.  The host push is driven
;; by calling the hook function directly: it is state, and a push is a call.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-he--buffer nil
  "The composer buffer for the workspace under test, or nil for none.")

(defvar zettel-workspace-test-he--requests nil
  "EditHeldPrompt requests sent, newest first.")

(defvar zettel-workspace-test-he--answer '(:response (:arm :success :value nil))
  "The scripted answer: `(:response PLIST)' or `(:failure PLIST)'.")

(defvar zettel-workspace-test-he--messages nil
  "Strings passed to `message', newest first.")

(defvar zettel-workspace-test-he--info nil
  "Formatted `zettel-workspace--info' records, newest first.")

(defvar zettel-workspace-test-he--handovers nil
  "Refusal arms handed to host.el's handover path.")

(defconst zettel-workspace-test-he--ref '(:id "ws-id-1" :dir "/tmp/zettel-workspace-test/ws-1")
  "The decoded `WorkspaceRef' the requests echo.")

(defun zettel-workspace-test-he--edit (text &optional id)
  "Return a host view carrying a standing edit of turn t-1 with TEXT and ID."
  (list :held-prompt-edit (list :turn '(:value "t-1")
                                :said (zettel-workspace-test--user-said text)
                                :edit (or id 1))))

(defmacro zettel-workspace-test-he--with (&rest body)
  "Run BODY against a live composer with the edit wire stubbed."
  (declare (indent 0))
  `(let ((zettel-workspace-test-he--requests nil)
         (zettel-workspace-test-he--answer '(:response (:arm :success :value nil)))
         (zettel-workspace-test-he--messages nil)
         (zettel-workspace-test-he--info nil)
         (zettel-workspace-test-he--handovers nil)
         (zettel-workspace-test-he--buffer (generate-new-buffer " *zettel-workspace-test-held-edit*")))
     (unwind-protect
         (progn
           (with-current-buffer zettel-workspace-test-he--buffer
             (zettel-workspace-input-mode)
             (setq-local zettel-workspace--owning-workspace "ws-one"))
           (cl-letf* (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                      ((symbol-function 'zettel-workspace--ws-get)
                       (lambda (_ws key)
                         (pcase key
                           (:input-buffer zettel-workspace-test-he--buffer)
                           (:project-dir "/tmp/zettel-workspace-test/ws-1")
                           (_ nil))))
                      ((symbol-function 'zettel-workspace--history-save) (lambda (&optional _ws) nil))
                      ((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) zettel-workspace-test-he--ref))
                      ((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'test-conn))
                      ((symbol-function 'zettel-workspace-host-handle-refusal)
                       (lambda (_ws arm) (push arm zettel-workspace-test-he--handovers)))
                      ((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into zettel-workspace-test-he--info))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (if args (apply #'format fmt args) fmt) zettel-workspace-test-he--messages)
                         nil))
                      ((symbol-function 'zettel-workspace-rpc-edit-held-prompt)
                       (lambda (_conn request &rest keys)
                         (push request zettel-workspace-test-he--requests)
                         (let ((failure (plist-get zettel-workspace-test-he--answer :failure)))
                           (if failure
                               (funcall (plist-get keys :on-failure) failure)
                             (funcall (plist-get keys :on-response)
                                      (plist-get zettel-workspace-test-he--answer :response)))))))
             ,@body))
       (when (buffer-live-p zettel-workspace-test-he--buffer)
         (kill-buffer zettel-workspace-test-he--buffer)))))

(defun zettel-workspace-test-he--type (text)
  "Put TEXT into the composer."
  (with-current-buffer zettel-workspace-test-he--buffer
    (erase-buffer)
    (insert text)))

(defun zettel-workspace-test-he--text ()
  "Return the composer's contents."
  (with-current-buffer zettel-workspace-test-he--buffer (buffer-string)))

(defun zettel-workspace-test-he--history ()
  "Return the composer's history ring."
  (buffer-local-value 'zettel-workspace--input-history zettel-workspace-test-he--buffer))

(defun zettel-workspace-test-he--step ()
  "Return the newest request's step keyword."
  (plist-get (plist-get (car zettel-workspace-test-he--requests) :action) :arm))

(defun zettel-workspace-test-he--logged-p (prefix)
  "Return non-nil when an info record starts with PREFIX."
  (and (cl-find-if (lambda (m) (string-prefix-p prefix m)) zettel-workspace-test-he--info) t))

(defun zettel-workspace-test-he--refusal (arm)
  "Return a scripted EditHeldPrompt refusal of ARM."
  (list :response (list :arm :error :value (list :cause (list :arm arm :value nil)))))

;;;; ---- Beginning: the composer takes the edit ----

(ert-deftest zettel-workspace-held-edit-a-new-edit-replaces-the-composer ()
  "A new standing edit puts the held prompt's words into the composer."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-test-he--type "a draft")
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "the held words"))
    ;; Assert
    (should (equal (zettel-workspace-test-he--text) "the held words"))))

(ert-deftest zettel-workspace-held-edit-a-non-blank-draft-is-saved-to-history ()
  "The words the user had typed are saved as a send would save them."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-test-he--type "a draft")
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "the held words"))
    ;; Assert
    (should (equal (zettel-workspace-test-he--history) '("a draft")))))

(ert-deftest zettel-workspace-held-edit-a-whitespace-draft-is-not-saved ()
  "A blank draft is not a prompt, so history gains nothing."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-test-he--type "  \n\t ")
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "the held words"))
    ;; Assert
    (should (null (zettel-workspace-test-he--history)))))

(ert-deftest zettel-workspace-held-edit-a-new-edit-marks-the-edit-mode ()
  "The composer is in edit mode, naming the turn it echoes."
  (zettel-workspace-test-he--with
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w" 4))
    ;; Assert
    (should (equal (zettel-workspace-held-edit-state "ws-one") '(:turn (:value "t-1") :edit 4)))))

(ert-deftest zettel-workspace-held-edit-the-edit-begin-raises-no-page-notice ()
  "The edit beginning went as asked, so the page is told nothing of it."
  (zettel-workspace-test-he--with
    (let ((sent nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-show-editor-notice)
                 (lambda (ws text) (push (list ws text) sent) t)))
        ;; Act
        (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
        ;; Assert
        (should (null sent))))))

(ert-deftest zettel-workspace-held-edit-the-begin-is-logged-at-info ()
  "Taking an edit is recorded on the info rung."
  (zettel-workspace-test-he--with
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Assert
    (should (zettel-workspace-test-he--logged-p "elisp.held-edit.began ws=ws-one turn=t-1"))))

(ert-deftest zettel-workspace-held-edit-the-same-edit-is-taken-once ()
  "A re-push of the edit already taken leaves the user's typing alone."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w" 2))
    (zettel-workspace-test-he--type "my revision")
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w" 2))
    ;; Assert
    (should (equal (zettel-workspace-test-he--text) "my revision"))))

(ert-deftest zettel-workspace-held-edit-a-path-image-returns-in-its-place ()
  "An image the held prompt carries by path returns to the composer after its
words."
  (zettel-workspace-test-he--with
    ;; Arrange
    (let ((host (list :held-prompt-edit
                      (list :turn '(:value "t-1") :edit 1
                            :said (list :content
                                        (list :blocks
                                              (list (list :arm :text :value '(:text "see"))
                                                    (list :arm :image
                                                          :value '(:location (:arm :path :value (:path "/tmp/i.png"))
                                                                   :media-type "image/png")))))))))
      ;; Act
      (zettel-workspace-held-edit-on-host-update "ws-one" host)
      ;; Assert
      (should (equal (with-current-buffer zettel-workspace-test-he--buffer (zettel-workspace--input-parts))
                     '("see" (:path "/tmp/i.png" :media-type "image/png")))))))

(ert-deftest zettel-workspace-held-edit-a-url-image-cancels-the-edit ()
  "Content no composer can hold is not half-taken: the edit is cancelled."
  (zettel-workspace-test-he--with
    ;; Arrange
    (let ((host (list :held-prompt-edit
                      (list :turn '(:value "t-1") :edit 1
                            :said (list :content
                                        (list :blocks
                                              (list (list :arm :image
                                                          :value '(:location (:arm :url :value (:url "https://x"))
                                                                   :media-type "image/png")))))))))
      ;; Act
      (zettel-workspace-held-edit-on-host-update "ws-one" host)
      ;; Assert
      (should (eq (zettel-workspace-test-he--step) :cancel))
      (should (null (zettel-workspace-held-edit-state "ws-one"))))))

(ert-deftest zettel-workspace-held-edit-with-no-composer-the-edit-is-cancelled ()
  "With no composer to edit in, the edit is cancelled and said."
  (zettel-workspace-test-he--with
    ;; Arrange
    (kill-buffer zettel-workspace-test-he--buffer)
    (setq zettel-workspace-test-he--buffer nil)
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Assert
    (should (eq (zettel-workspace-test-he--step) :cancel))
    (should (string-prefix-p "zettel: no composer is open" (car zettel-workspace-test-he--messages)))))

;;;; ---- Leaving ----

(ert-deftest zettel-workspace-held-edit-an-absent-edit-ends-the-edit-mode ()
  "The daemon stating no edit stands ends the edit mode."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (list :held-prompt-edit nil))
    ;; Assert
    (should (null (zettel-workspace-held-edit-state "ws-one")))))

(ert-deftest zettel-workspace-held-edit-ending-the-edit-mode-keeps-the-composer ()
  "The composer is never erased on the edit's end."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (zettel-workspace-test-he--type "unsent revision")
    ;; Act
    (zettel-workspace-held-edit-on-host-update "ws-one" (list :held-prompt-edit nil))
    ;; Assert
    (should (equal (zettel-workspace-test-he--text) "unsent revision"))))

;;;; ---- Commit ----

(ert-deftest zettel-workspace-held-edit-commit-sends-the-new-content-on-the-edited-turn ()
  "A commit echoes the edit's turn and carries the new content whole."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Act
    (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") nil)
    ;; Assert
    (should (equal (car zettel-workspace-test-he--requests)
                   (list :workspace zettel-workspace-test-he--ref :turn '(:value "t-1")
                         :action (list :arm :commit
                                       :value (list :said (zettel-workspace-test--user-said "revised"))))))))

(ert-deftest zettel-workspace-held-edit-a-refused-commit-restores-the-composer ()
  "A refused commit gives the user their words back."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (zettel-workspace-test-he--type "revised")
    (setq zettel-workspace-test-he--answer (zettel-workspace-test-he--refusal :already-delivered))
    (let ((snapshot (zettel-workspace--input-optimistic-clear "ws-one" "revised")))
      ;; Act
      (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") snapshot))
    ;; Assert
    (should (equal (zettel-workspace-test-he--text) "revised"))))

(ert-deftest zettel-workspace-held-edit-a-refusal-is-said-in-the-echo-area ()
  "The refusal's arm reaches the user."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (setq zettel-workspace-test-he--answer (zettel-workspace-test-he--refusal :not-held))
    ;; Act
    (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") nil)
    ;; Assert
    (should (equal (car zettel-workspace-test-he--messages)
                   "zettel: editing the held prompt was refused -- not-held"))))

(ert-deftest zettel-workspace-held-edit-a-refusal-is-logged-at-info ()
  "The refusal is recorded with its step and its arm."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (setq zettel-workspace-test-he--answer (zettel-workspace-test-he--refusal :already-delivered))
    ;; Act
    (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") nil)
    ;; Assert
    (should (zettel-workspace-test-he--logged-p
             "elisp.held-edit.refused ws=ws-one step=commit arm=:already-delivered"))))

(ert-deftest zettel-workspace-held-edit-a-refusal-mid-delivery-is-said-as-being-delivered ()
  "A commit refused while the prompt's delivery is in flight says so."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (setq zettel-workspace-test-he--answer (zettel-workspace-test-he--refusal :being-delivered))
    ;; Act
    (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") nil)
    ;; Assert
    (should (equal (car zettel-workspace-test-he--messages)
                   "zettel: editing the held prompt was refused -- being-delivered"))))

(ert-deftest zettel-workspace-held-edit-a-handover-refusal-goes-to-the-handover-path ()
  "A handover arm is the rollout's, not a refusal to show the user."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (setq zettel-workspace-test-he--answer (zettel-workspace-test-he--refusal :not-yet-adopted))
    ;; Act
    (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") nil)
    ;; Assert
    (should (equal zettel-workspace-test-he--handovers '((:arm :not-yet-adopted :value nil))))))

(ert-deftest zettel-workspace-held-edit-a-commit-the-daemon-never-answered-restores-the-composer ()
  "A transport failure is not a lost edit: the words come back."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    (zettel-workspace-test-he--type "revised")
    (setq zettel-workspace-test-he--answer '(:failure (:kind :transport :message "down")))
    (let ((snapshot (zettel-workspace--input-optimistic-clear "ws-one" "revised")))
      ;; Act
      (zettel-workspace-held-edit-commit "ws-one" (zettel-workspace-test--user-said "revised") snapshot))
    ;; Assert
    (should (equal (zettel-workspace-test-he--text) "revised"))))

;;;; ---- Cancel ----

(ert-deftest zettel-workspace-held-edit-cancel-sends-the-cancel-step ()
  "A cancel names the edited turn and carries no content."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Act
    (zettel-workspace-held-edit-cancel "ws-one")
    ;; Assert
    (should (equal (car zettel-workspace-test-he--requests)
                   (list :workspace zettel-workspace-test-he--ref :turn '(:value "t-1")
                         :action '(:arm :cancel :value nil))))))

(ert-deftest zettel-workspace-held-edit-cancel-is-logged-at-info ()
  "The cancel gesture is recorded on the info rung."
  (zettel-workspace-test-he--with
    ;; Arrange
    (zettel-workspace-held-edit-on-host-update "ws-one" (zettel-workspace-test-he--edit "w"))
    ;; Act
    (zettel-workspace-held-edit-cancel "ws-one")
    ;; Assert
    (should (zettel-workspace-test-he--logged-p "elisp.held-edit.cancel ws=ws-one turn=t-1"))))

;;;; ---- The retired Release label ----

(provide 'test-held-edit)

;;; test-held-edit.el ends here
