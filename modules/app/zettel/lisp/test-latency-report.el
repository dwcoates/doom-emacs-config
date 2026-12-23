;;; test-latency-report.el --- ERT tests for Zettel latency-report.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-latency-report.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-latency-report--sent nil "Every report sent, newest first, as its request plist.")
(defvar zettel-workspace-test-latency-report--answer nil "How the stubbed rpc answers: (:response R), (:failure D) or nil for never.")
(defvar zettel-workspace-test-latency-report--records nil "Every record, newest first, as (LEVEL TEXT).")
(defvar zettel-workspace-test-latency-report--link nil "What the stubbed `zettel-workspace-link-newest' answers.")
(defvar zettel-workspace-test-latency-report--timers nil "Every timer armed, as (SECS FUNCTION).")

(defconst zettel-workspace-test-latency-report--recorded
  '(:response (:arm :success :value (:arm :recorded :value (:recorded 0))))
  "A daemon answer that recorded the batch.")

(defmacro zettel-workspace-test-latency-report--with (&rest body)
  "Run BODY with empty queues, a live link, a recording rpc and captured timers."
  (declare (indent 0))
  `(let ((zettel-workspace-latency-report--startup nil)
         (zettel-workspace-latency-report--editor nil)
         (zettel-workspace-latency-report--in-flight nil)
         (zettel-workspace-latency-report--timer nil)
         (zettel-workspace-latency-report--dropped 0)
         (zettel-workspace-test-latency-report--sent nil)
         (zettel-workspace-test-latency-report--records nil)
         (zettel-workspace-test-latency-report--timers nil)
         (zettel-workspace-test-latency-report--answer zettel-workspace-test-latency-report--recorded)
         (zettel-workspace-test-latency-report--link 'conn))
     (cl-letf (((symbol-function 'zettel-workspace-link-newest) (lambda () zettel-workspace-test-latency-report--link))
               ((symbol-function 'run-at-time)
                (lambda (secs _repeat fn &rest _args)
                  (push (list secs fn) zettel-workspace-test-latency-report--timers)
                  'timer))
               ((symbol-function 'zettel-workspace--emit-log) #'ignore)
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args) (push (list 'info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-latency-report--records)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args) (push (list 'warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-latency-report--records)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args) (push (list 'error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-latency-report--records)))
               ((symbol-function 'zettel-workspace-rpc-report-latencies)
                (lambda (_conn request &rest keys)
                  (push request zettel-workspace-test-latency-report--sent)
                  (pcase zettel-workspace-test-latency-report--answer
                    (`(:response ,r) (funcall (plist-get keys :on-response) r))
                    (`(:failure ,d) (funcall (plist-get keys :on-failure) d))))))
       ,@body)))

(defun zettel-workspace-test-latency-report--recorded-p (level pattern)
  "Non-nil when a LEVEL record matching PATTERN was written."
  (cl-some (lambda (r) (and (eq (car r) level) (string-match-p pattern (cadr r))))
           zettel-workspace-test-latency-report--records))

(defconst zettel-workspace-test-latency-report--milestone
  '(:milestone :all-tabs :daemon :running :seconds 4.0)
  "One startup milestone as startup.el queues it.")

(ert-deftest zettel-workspace-test-latency-report-startup-milestones-are-sent-at-once ()
  "Queued startup milestones go out immediately, and the acknowledgment clears
them."
  (zettel-workspace-test-latency-report--with
    ;; Act
    (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-latency-report--sent) :editor-startup)
                   (list zettel-workspace-test-latency-report--milestone)))
    (should-not zettel-workspace-latency-report--startup)
    (should (zettel-workspace-test-latency-report--recorded-p 'info "elisp.latency-report.ok milestones=1 latencies=0 outcome=:recorded"))))

(ert-deftest zettel-workspace-test-latency-report-an-editor-latency-waits-for-the-delay ()
  "An editor latency schedules one send after the delay, rather than sending now."
  (zettel-workspace-test-latency-report--with
    ;; Act
    (zettel-workspace-latency-report-editor :stall 0.2)
    (zettel-workspace-latency-report-editor :stall 0.3)
    ;; Assert
    (should-not zettel-workspace-test-latency-report--sent)
    (should (equal zettel-workspace-test-latency-report--timers
                   (list (list zettel-workspace-latency-report-delay #'zettel-workspace-latency-report--scheduled))))))

(ert-deftest zettel-workspace-test-latency-report-the-scheduled-send-carries-every-queued-latency ()
  "The delay's send carries every editor latency queued meanwhile, oldest first."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (zettel-workspace-latency-report-editor :stall 0.2)
    (zettel-workspace-latency-report-editor :elisp-reload 0.3)
    ;; Act
    (zettel-workspace-latency-report--scheduled)
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-latency-report--sent) :editor-latencies)
                   '((:kind :stall :seconds 0.2) (:kind :elisp-reload :seconds 0.3))))
    (should-not zettel-workspace-latency-report--editor)
    (should-not zettel-workspace-latency-report--timer)))

(ert-deftest zettel-workspace-test-latency-report-a-stall-rides-the-editor-queue-with-its-culprit ()
  "A stall is queued in order beside the editor latencies, carrying its culprit,
and sent after the delay."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (zettel-workspace-latency-report-editor :elisp-reload 0.3)
    (zettel-workspace-latency-report-stall 0.2 '(:source unattributed))
    ;; Act
    (zettel-workspace-latency-report--scheduled)
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-latency-report--sent) :editor-latencies)
                   '((:kind :elisp-reload :seconds 0.3)
                     (:kind :attributed-stall :seconds 0.2 :culprit (:source unattributed)))))
    (should-not zettel-workspace-latency-report--editor)))

(ert-deftest zettel-workspace-test-latency-report-a-memory-window-rides-the-editor-queue ()
  "A memory window is queued in order beside the editor latencies, with its
figures, and sent after the delay."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (zettel-workspace-latency-report-editor :elisp-reload 0.3)
    (zettel-workspace-latency-report-memory 7 1.5 4096)
    ;; Act
    (zettel-workspace-latency-report--scheduled)
    ;; Assert
    (should (equal (plist-get (car zettel-workspace-test-latency-report--sent) :editor-latencies)
                   '((:kind :elisp-reload :seconds 0.3)
                     (:kind :memory :collections 7 :collection-seconds 1.5 :allocated-bytes 4096))))
    (should-not zettel-workspace-latency-report--editor)))

(ert-deftest zettel-workspace-test-latency-report-a-report-that-did-not-arrive-is-sent-at-the-next-link-up ()
  "A transport failure keeps the batch, and the link-up handler sends it again."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--answer '(:failure (:kind :transport)))
    (zettel-workspace-latency-report-editor :stall 0.2)
    (zettel-workspace-latency-report--scheduled)
    (should (= (length zettel-workspace-latency-report--editor) 1))
    ;; Act
    (setq zettel-workspace-test-latency-report--answer zettel-workspace-test-latency-report--recorded)
    (zettel-workspace-latency-report-flush 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-latency-report--sent) 2))
    (should-not zettel-workspace-latency-report--editor)
    (should (zettel-workspace-test-latency-report--recorded-p 'info "elisp.latency-report.deferred milestones=0 latencies=1"))))

(ert-deftest zettel-workspace-test-latency-report-a-refused-report-is-recorded-and-dropped ()
  "A refusal is a defect the same batch would repeat: recorded at ERROR, never
resent."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--answer
          '(:response (:arm :error :value (:arm :workspace-ref-mismatch :value nil))))
    ;; Act
    (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
    (zettel-workspace-latency-report-flush 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-latency-report--sent) 1))
    (should-not zettel-workspace-latency-report--startup)
    (should (zettel-workspace-test-latency-report--recorded-p 'error "elisp.latency-report.refused milestones=1 latencies=0"))))

(ert-deftest zettel-workspace-test-latency-report-an-unknown-answer-arm-is-an-error ()
  "An answer with neither arm is recorded at ERROR and the batch dropped."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--answer '(:response (:arm :other)))
    ;; Act
    (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
    ;; Assert
    (should-not zettel-workspace-latency-report--startup)
    (should (zettel-workspace-test-latency-report--recorded-p 'error "elisp.latency-report.unknown-arm milestones=1 latencies=0 arm=:other"))))

(ert-deftest zettel-workspace-test-latency-report-one-report-at-a-time ()
  "A flush while a report is unanswered sends nothing more."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--answer nil)
    (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
    ;; Act
    (zettel-workspace-latency-report-flush 'conn)
    ;; Assert
    (should (= (length zettel-workspace-test-latency-report--sent) 1))))

(ert-deftest zettel-workspace-test-latency-report-what-is-queued-meanwhile-goes-next ()
  "A latency queued while a report is out is kept by its answer and sent after it."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (let (answer)
      (cl-letf (((symbol-function 'zettel-workspace-rpc-report-latencies)
                 (lambda (_conn request &rest keys)
                   (push request zettel-workspace-test-latency-report--sent)
                   (unless answer (setq answer (plist-get keys :on-response))))))
        (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
        (zettel-workspace-latency-report-editor :stall 0.4)
        ;; Act
        (funcall answer (cadr zettel-workspace-test-latency-report--recorded))))
    ;; Assert
    (should (= (length zettel-workspace-test-latency-report--sent) 2))
    (should (equal (plist-get (car zettel-workspace-test-latency-report--sent) :editor-latencies)
                   '((:kind :stall :seconds 0.4))))
    (should-not (plist-get (car zettel-workspace-test-latency-report--sent) :editor-startup))))

(ert-deftest zettel-workspace-test-latency-report-no-link-keeps-the-queue ()
  "With no link standing nothing is sent, and the measurements wait."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--link nil)
    ;; Act
    (zettel-workspace-latency-report-startup (list (copy-sequence zettel-workspace-test-latency-report--milestone)))
    ;; Assert
    (should-not zettel-workspace-test-latency-report--sent)
    (should (= (length zettel-workspace-latency-report--startup) 1))))

(ert-deftest zettel-workspace-test-latency-report-nothing-queued-sends-nothing ()
  "A flush with empty queues makes no call."
  (zettel-workspace-test-latency-report--with
    ;; Act
    (zettel-workspace-latency-report-flush 'conn)
    ;; Assert
    (should-not zettel-workspace-test-latency-report--sent)))

(ert-deftest zettel-workspace-test-latency-report-the-queue-is-bounded-and-says-so ()
  "Past the bound the oldest editor latencies are dropped, at WARN, and counted."
  (zettel-workspace-test-latency-report--with
    ;; Arrange
    (setq zettel-workspace-test-latency-report--link nil)
    ;; Act
    (dotimes (i (+ zettel-workspace-latency-report-max-held 2))
      (zettel-workspace-latency-report-editor :stall (float i)))
    ;; Assert
    (should (= (length zettel-workspace-latency-report--editor) zettel-workspace-latency-report-max-held))
    (should (equal (car zettel-workspace-latency-report--editor) '(:kind :stall :seconds 2.0)))
    (should (= zettel-workspace-latency-report--dropped 2))
    (should (zettel-workspace-test-latency-report--recorded-p 'warn "elisp.latency-report.overflow dropped=2"))))

(ert-deftest zettel-workspace-test-latency-report-the-link-up-hook-flushes ()
  "A link that comes up sends what waited."
  (should (memq #'zettel-workspace-latency-report-flush zettel-workspace-link-up-functions)))

(ert-deftest zettel-workspace-test-latency-report-a-successors-acceptance-flushes ()
  "A successor accepted mid-handover is sent what waited while it was pending."
  (should (memq #'zettel-workspace-latency-report-flush zettel-workspace-link-handover-functions)))

(ert-deftest zettel-workspace-test-latency-report-a-promotion-flushes ()
  "A promoted successor is sent what waited."
  (should (memq #'zettel-workspace-latency-report-flush zettel-workspace-link-promote-functions)))


(provide 'test-latency-report)

;;; test-latency-report.el ends here
