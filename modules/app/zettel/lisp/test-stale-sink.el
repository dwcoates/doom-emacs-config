;;; test-stale-sink.el --- ERT tests for Zettel stale-sink.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-stale-sink.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-stale-sink--asked nil "Every status ask, newest first, as its request plist.")
(defvar zettel-workspace-test-stale-sink--answer nil "How the stubbed rpc answers: (:response R), (:failure D) or nil for never.")
(defvar zettel-workspace-test-stale-sink--records nil "Every record, newest first, as (LEVEL TEXT).")
(defvar zettel-workspace-test-stale-sink--warnings nil "Every popup raised, newest first.")
(defvar zettel-workspace-test-stale-sink--link nil "What the stubbed `zettel-workspace-link-live' answers.")

(defconst zettel-workspace-test-stale-sink--ref '(:id "0123456789abcdef" :dir "/tmp/gone")
  "The ref the daemon named the workspace by.")

(defun zettel-workspace-test-stale-sink--standing (arm)
  "A daemon answer whose workspace stands ARM, `:open' or `:finished'."
  (list :response (list :arm :success :value (list :status (list :standing (list :arm arm :value nil))))))

(defmacro zettel-workspace-test-stale-sink--with (&rest body)
  "Run BODY with a live link, a recording rpc and captured records and popups."
  (declare (indent 0))
  `(let ((zettel-workspace-stale-sink--waiting nil)
         (zettel-workspace-test-stale-sink--asked nil)
         (zettel-workspace-test-stale-sink--records nil)
         (zettel-workspace-test-stale-sink--warnings nil)
         (zettel-workspace-test-stale-sink--answer (zettel-workspace-test-stale-sink--standing :finished))
         (zettel-workspace-test-stale-sink--link 'conn))
     (cl-letf (((symbol-function 'zettel-workspace-link-live) (lambda () zettel-workspace-test-stale-sink--link))
               ((symbol-function 'zettel-workspace--ws-get)
                (lambda (_ws key) (and (eq key :ref) zettel-workspace-test-stale-sink--ref)))
               ((symbol-function 'display-warning)
                (lambda (_type text &rest _) (push text zettel-workspace-test-stale-sink--warnings)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args) (push (list 'info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-stale-sink--records)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args) (push (list 'warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-stale-sink--records)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args) (push (list 'error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-stale-sink--records)))
               ((symbol-function 'zettel-workspace-rpc-get-workspace-status)
                (lambda (_conn request &rest keys)
                  (push request zettel-workspace-test-stale-sink--asked)
                  (pcase zettel-workspace-test-stale-sink--answer
                    (`(:response ,r) (funcall (plist-get keys :on-response) r))
                    (`(:failure ,d) (funcall (plist-get keys :on-failure) d))))))
       ,@body)))

(defun zettel-workspace-test-stale-sink--recorded-p (level pattern)
  "Non-nil when a LEVEL record matching PATTERN was written."
  (cl-some (lambda (r) (and (eq (car r) level) (string-match-p pattern (cadr r))))
           zettel-workspace-test-stale-sink--records))

(ert-deftest zettel-workspace-test-stale-sink-an-open-workspace-warns-with-a-popup ()
  "The daemon saying the workspace is open makes its gone directory a WARN and a
popup."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer (zettel-workspace-test-stale-sink--standing :open))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (equal zettel-workspace-test-stale-sink--asked (list (list :workspace zettel-workspace-test-stale-sink--ref))))
    (should (zettel-workspace-test-stale-sink--recorded-p 'warn "open-without-directory workspace=\"gone-ws\""))
    (should (= (length zettel-workspace-test-stale-sink--warnings) 1))
    (should (string-match-p "gone-ws" (car zettel-workspace-test-stale-sink--warnings)))))

(ert-deftest zettel-workspace-test-stale-sink-a-closed-workspace-departed-quietly ()
  "The daemon saying the workspace is closed records its departure at INFO, no
popup."
  (zettel-workspace-test-stale-sink--with
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (zettel-workspace-test-stale-sink--recorded-p 'info "departed workspace=\"gone-ws\".*closed"))
    (should-not zettel-workspace-test-stale-sink--warnings)
    (should-not (cl-some (lambda (r) (memq (car r) '(warn error))) zettel-workspace-test-stale-sink--records))))

(ert-deftest zettel-workspace-test-stale-sink-an-unknown-workspace-departed-quietly ()
  "A workspace the daemon no longer knows departed: INFO, no popup."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer
          '(:response (:arm :error :value (:arm :unknown-workspace :value nil))))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (zettel-workspace-test-stale-sink--recorded-p 'info "departed workspace=\"gone-ws\".*no longer knows"))
    (should-not zettel-workspace-test-stale-sink--warnings)))

(ert-deftest zettel-workspace-test-stale-sink-a-moved-workspace-is-recorded-at-info ()
  "A daemon holding the workspace at another directory records its move at INFO."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer
          '(:response (:arm :error :value (:arm :workspace-ref-mismatch :value (:registry-dir "/elsewhere")))))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (zettel-workspace-test-stale-sink--recorded-p
             'info "moved workspace=\"gone-ws\" registered-dir=/tmp/gone registry-dir=/elsewhere"))))

(ert-deftest zettel-workspace-test-stale-sink-a-moved-workspace-raises-no-error-and-no-popup ()
  "A moved workspace is explained: no warn or error record, no popup."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer
          '(:response (:arm :error :value (:arm :workspace-ref-mismatch :value (:registry-dir "/elsewhere")))))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should-not zettel-workspace-test-stale-sink--warnings)
    (should-not (cl-some (lambda (r) (memq (car r) '(warn error))) zettel-workspace-test-stale-sink--records))))

(ert-deftest zettel-workspace-test-stale-sink-a-refused-ask-is-an-error ()
  "A refusal of the ask leaves the gone directory unexplained: ERROR, no popup.
GetWorkspaceStatusError's two arms today are both explanations, so the
refusal here is an arm the contract may add later."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer
          '(:response (:arm :error :value (:arm :a-later-arm :value nil))))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (zettel-workspace-test-stale-sink--recorded-p 'error "refused workspace=\"gone-ws\".*a-later-arm"))
    (should-not zettel-workspace-test-stale-sink--warnings)))

(ert-deftest zettel-workspace-test-stale-sink-a-failed-ask-is-an-error ()
  "A transport failure of the ask is recorded at ERROR, with no popup."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--answer '(:failure (:kind timeout)))
    ;; Act
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    ;; Assert
    (should (zettel-workspace-test-stale-sink--recorded-p 'error "ask-failed workspace=\"gone-ws\""))
    (should-not zettel-workspace-test-stale-sink--warnings)))

(ert-deftest zettel-workspace-test-stale-sink-waits-for-the-link-then-asks ()
  "A workspace met before the link is up is asked once the link comes up."
  (zettel-workspace-test-stale-sink--with
    ;; Arrange
    (setq zettel-workspace-test-stale-sink--link nil)
    (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone")
    (should-not zettel-workspace-test-stale-sink--asked)
    ;; Act
    (zettel-workspace-stale-sink-flush 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-stale-sink--asked) 1))
    (should-not zettel-workspace-stale-sink--waiting)
    (should (zettel-workspace-test-stale-sink--recorded-p 'info "waiting workspace=\"gone-ws\""))))

(ert-deftest zettel-workspace-test-stale-sink-no-ref-is-never-asked ()
  "A workspace the daemon never named is not asked, and nothing is warned."
  (zettel-workspace-test-stale-sink--with
    ;; Act
    (cl-letf (((symbol-function 'zettel-workspace--ws-get) (lambda (_ws _key) nil)))
      (zettel-workspace-stale-sink-confirm "gone-ws" "/tmp/gone"))
    ;; Assert
    (should-not zettel-workspace-test-stale-sink--asked)
    (should (zettel-workspace-test-stale-sink--recorded-p 'info "no-ref workspace=\"gone-ws\""))
    (should-not zettel-workspace-test-stale-sink--warnings)))

(ert-deftest zettel-workspace-test-stale-sink-flushes-on-every-link-up ()
  "The flush is hung on the link's up edge."
  (should (memq #'zettel-workspace-stale-sink-flush zettel-workspace-link-up-functions)))

(provide 'test-stale-sink)
;;; test-stale-sink.el ends here
