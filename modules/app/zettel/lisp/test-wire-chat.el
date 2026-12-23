;;; test-wire-chat.el --- ERT tests for Zettel wire-chat.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-wire-chat.el -f ert-run-tests-batch-and-exit
;;
;; Fixtures are hand-written from `zettel/v1/endpoint_create_thread.proto'
;; in Go's protojson shape.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defmacro zettel-workspace-test-wire-chat--quiet (&rest body)
  "Run BODY with the logging ladder stubbed out."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace--emit-error) (lambda (&rest _) nil))
             ((symbol-function 'zettel-workspace--emit-log) (lambda (&rest _) nil)))
     ,@body))

(defun zettel-workspace-test-wire-chat--decode (decoder json)
  "Decode JSON with DECODER, quietly."
  (zettel-workspace-test-wire-chat--quiet
    (funcall decoder (json-parse-string json :object-type 'alist :array-type 'list
                                        :null-object :null :false-object :false))))

(ert-deftest zettel-workspace-test-wire-chat-encodes-the-first-question ()
  "A thread's request is its first question, as typed."
  (should (equal (zettel-workspace-test-wire-chat--quiet
                   (zettel-workspace-wire-encode-create-thread-request '(:question "why is the sky blue?")))
                 '((question . ((text . "why is the sky blue?")))))))

(ert-deftest zettel-workspace-test-wire-chat-refuses-a-blank-question ()
  "A thread starts from a question; a blank one is refused before the send."
  (dolist (question '("" "  \n" nil))
    (should-error (zettel-workspace-test-wire-chat--quiet
                    (zettel-workspace-wire-encode-create-thread-request (list :question question)))
                  :type 'zettel-workspace-wire-error)))

(ert-deftest zettel-workspace-test-wire-chat-decodes-the-answers ()
  "The success names the thread; the refusal carries its detail."
  (should (equal (zettel-workspace-test-wire-chat--decode
                  #'zettel-workspace-wire-decode-create-thread-response
                  "{\"success\":{\"thread\":{\"id\":\"t1\",\"dir\":\"/z/why\"}}}")
                 '(:arm :success :value (:thread (:id "t1" :dir "/z/why")))))
  (should (equal (zettel-workspace-test-wire-chat--decode
                  #'zettel-workspace-wire-decode-create-thread-response
                  "{\"error\":{\"creationFailed\":{\"detail\":\"no name\"}}}")
                 '(:arm :error :value (:cause (:arm :creation-failed :value (:detail "no name")))))))

(ert-deftest zettel-workspace-test-wire-chat-an-unknown-refusal-is-a-breach ()
  "A refusal arm this codec does not know is refused loudly."
  (should-error (zettel-workspace-test-wire-chat--decode
                 #'zettel-workspace-wire-decode-create-thread-response
                 "{\"error\":{\"mystery\":{}}}")
                :type 'zettel-workspace-wire-error))

(ert-deftest zettel-workspace-test-wire-chat-the-create-thread-arms-are-pinned ()
  "CreateThreadError's cause oneof has exactly the arms this codec decodes."
  (should (equal (zettel-workspace-test--generated-oneof-arms
                  "zettel/v1/endpoint_create_thread.pb.go" "CreateThreadError")
                 '("creationFailed"))))

(provide 'test-wire-chat)

;;; test-wire-chat.el ends here
