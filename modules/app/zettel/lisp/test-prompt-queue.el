;;; test-prompt-queue.el --- ERT tests for Zettel prompt-queue.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert \
;;     -l lisp/test-prompt-queue.el -f ert-run-tests-batch-and-exit
;;
;; The submit is stubbed and records what it was handed.  Nothing here uses
;; a timer or a sleep.
;;
;; The assertions that matter most: a deferral is SUBMITTED AT ONCE, deferred
;; (`SubmitPromptRequest.delivery = SUBMIT_PROMPT_DELIVERY_DEFERRED'), under
;; `:deferred-prompt' whatever origin it was composed under, so the DAEMON
;; holds it durably; and Emacs holds no prompt in memory at all -- neither
;; the retired outage queue nor the retired in-memory deferral queue, with
;; its finish-edge release and liveness gate.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-pq--submitted nil
  "Submissions the stubbed composer received, as plists, newest first.")

(defmacro zettel-workspace-test-pq--with-composer (text &rest body)
  "Run BODY with a live composer for ws-one holding TEXT and the submit stubbed."
  (declare (indent 1))
  `(let ((zettel-workspace-test-pq--submitted nil)
         (buf (generate-new-buffer " *zettel-workspace-test-composer*")))
     (unwind-protect
         (progn
           (with-current-buffer buf (zettel-workspace-input-mode) (insert ,text))
           (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                     ((symbol-function 'zettel-workspace--input-image-present-p) (lambda (_path) t))
                     ((symbol-function 'zettel-workspace--ws-get)
                      (lambda (_ws key) (when (eq key :input-buffer) buf)))
                     ((symbol-function 'zettel-workspace--history-push) (lambda (&optional _t) nil))
                     ((symbol-function 'zettel-workspace--history-reset) (lambda () nil))
                     ((symbol-function 'zettel-workspace--history-save) (lambda (_ws) nil))
                     ((symbol-function 'zettel-workspace--input-submit)
                      (lambda (ws said origin raw &optional key from-buffer snapshot delivery)
                        (push (list :ws ws :said said :origin origin :raw raw :key key
                                    :from-buffer from-buffer :snapshot snapshot
                                    :delivery delivery)
                              zettel-workspace-test-pq--submitted)
                        "key-1"))
                     ((symbol-function 'message) (lambda (&rest _) nil)))
             ,@body))
       (kill-buffer buf))))

(defun zettel-workspace-test-pq--said-text (submission)
  "Return the text of SUBMISSION's said."
  (plist-get (plist-get (car (plist-get (plist-get (plist-get submission :said) :content)
                                        :blocks))
                        :value)
             :text))

;;;; ---- The deferral command ----

(ert-deftest zettel-workspace-pq-defer-submits-once-at-once ()
  "Deferring submits the prompt NOW: the daemon, not Emacs, holds it."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (equal (length zettel-workspace-test-pq--submitted) 1))))

(ert-deftest zettel-workspace-pq-defer-asks-for-the-deferred-delivery ()
  "The submission asks to run as its own turn after the current one."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (eq (plist-get (car zettel-workspace-test-pq--submitted) :delivery) :deferred))))

(ert-deftest zettel-workspace-pq-defer-carries-the-deferred-origin ()
  "This command is `:deferred-prompt''s one production send site."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (eq (plist-get (car zettel-workspace-test-pq--submitted) :origin) :deferred-prompt))))

(ert-deftest zettel-workspace-pq-defer-mints-a-fresh-key ()
  "A deferral is a first attempt, so it passes no key and the composer mints one."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (null (plist-get (car zettel-workspace-test-pq--submitted) :key)))))

(ert-deftest zettel-workspace-pq-defer-submits-the-composed-text ()
  "What the user wrote is what is submitted."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (string-match-p "later please"
                            (zettel-workspace-test-pq--said-text (car zettel-workspace-test-pq--submitted))))))

(ert-deftest zettel-workspace-pq-defer-clears-the-composer ()
  "Deferring captures the text and clears the composer."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (equal (with-current-buffer buf (buffer-string)) ""))))

(ert-deftest zettel-workspace-pq-defer-carries-the-images-in-their-place ()
  "A deferred prompt's images travel where they stood among its words."
  (zettel-workspace-test-pq--with-composer "see "
    ;; Arrange
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace "ws-one")
      (zettel-workspace-input-attach-image "/tmp/a.png" "image/png")
      (insert " here"))
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (equal (mapcar (lambda (block) (plist-get block :arm))
                           (plist-get (plist-get (plist-get (car zettel-workspace-test-pq--submitted) :said)
                                                 :content)
                                      :blocks))
                   '(:text :image :text)))))

(ert-deftest zettel-workspace-pq-defer-of-an-image-alone-submits-it ()
  "An image with no words is something to defer."
  (zettel-workspace-test-pq--with-composer ""
    ;; Arrange
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace "ws-one")
      (zettel-workspace-input-attach-image "/tmp/a.png" "image/png"))
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (equal (length zettel-workspace-test-pq--submitted) 1))))

(ert-deftest zettel-workspace-pq-defer-is-a-from-buffer-submission ()
  "The deferral already cleared and recorded the composer, so the accept records
nothing."
  (zettel-workspace-test-pq--with-composer "later please"
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should (eq (plist-get (car zettel-workspace-test-pq--submitted) :from-buffer) t))))

(ert-deftest zettel-workspace-pq-defer-holding-a-missing-image-is-refused ()
  "A deferral holding an image whose file is gone submits nothing and keeps the
draft."
  (zettel-workspace-test-pq--with-composer "see "
    ;; Arrange
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace "ws-one")
      (zettel-workspace-input-attach-image "/tmp/gone.png" "image/png"))
    (cl-letf (((symbol-function 'zettel-workspace--input-image-present-p) (lambda (_path) nil)))
      ;; Act
      (should-error (zettel-workspace-queue-deferred-prompt) :type 'user-error))
    ;; Assert
    (should-not zettel-workspace-test-pq--submitted)
    (should (equal (length (with-current-buffer buf (zettel-workspace-input-attachments))) 1))))

(ert-deftest zettel-workspace-pq-defer-on-empty-input-submits-nothing ()
  "There is nothing to defer when nothing was written."
  (zettel-workspace-test-pq--with-composer ""
    ;; Act
    (zettel-workspace-queue-deferred-prompt)
    ;; Assert
    (should-not zettel-workspace-test-pq--submitted)))

;;;; ---- ONE path: Emacs holds no prompt in memory ----

(ert-deftest zettel-workspace-pq-nothing-rides-the-finish-edge-to-release-a-prompt ()
  "The roster's finish edge releases no prompt: the daemon delivers deferrals."
  (should-not (seq-some (lambda (fn) (and (symbolp fn)
                                          (string-prefix-p "zettel-workspace--prompt-queue"
                                                           (symbol-name fn))))
                        (default-value 'zettel-workspace-roster-finish-functions))))

(ert-deftest zettel-workspace-pq-no-release-edge-hangs-off-the-link-or-a-reattach ()
  "Nothing from this file is wired to link-up, a promotion or a reattach."
  (dolist (hook '(zettel-workspace-link-up-functions
                  zettel-workspace-link-promote-functions
                  zettel-workspace-host-reattached-functions))
    (should-not (seq-some (lambda (fn) (and (symbolp fn)
                                            (string-prefix-p "zettel-workspace--prompt-queue"
                                                             (symbol-name fn))))
                          (default-value hook)))))

(provide 'test-prompt-queue)

;;; test-prompt-queue.el ends here
