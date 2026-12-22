;;; test-threads.el --- ERT tests for Zettel threads.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-threads.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-threads--sent nil "CreateThread requests, newest first.")
(defvar zettel-workspace-test-threads--switched nil "Workspaces switched to, newest first.")
(defvar zettel-workspace-test-threads--records nil "Log records, newest first.")
(defvar zettel-workspace-test-threads--answer nil "What CreateThread answers: (:response R) or (:failure F).")

(defmacro zettel-workspace-test-threads--with (threads &rest body)
  "Run BODY with a roster carrying THREADS, each `(ID NAME WS)'.
WS is the workspace a thread is open in, nil while it is still opening."
  (declare (indent 1))
  `(let ((zettel-workspace-test-threads--sent nil)
         (zettel-workspace-test-threads--switched nil)
         (zettel-workspace-test-threads--records nil)
         (zettel-workspace-roster-view
          (list :threads (list :rows (mapcar (lambda (thread)
                                               (list :thread (list :id (nth 0 thread)
                                                                   :dir (concat "/z/" (nth 1 thread)))
                                                     :name (nth 1 thread)
                                                     :standing (list :arm :open :value nil)))
                                             ,threads)))))
     (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () 'conn))
               ((symbol-function 'zettel-workspace-rpc-create-thread)
                (cl-function
                 (lambda (_conn request &key on-response on-failure &allow-other-keys)
                   (push request zettel-workspace-test-threads--sent)
                   (pcase zettel-workspace-test-threads--answer
                     (`(:response ,r) (funcall on-response r))
                     (`(:failure ,f) (funcall on-failure f))))))
               ((symbol-function 'zettel-workspace--ws-by-ref-id)
                (lambda (id) (nth 2 (cl-find id ,threads :key #'car :test #'equal))))
               ((symbol-function 'zettel-workspace-host-request-switch)
                (lambda (ref trigger &rest _) (push (cons (plist-get ref :id) trigger) zettel-workspace-test-threads--switched)))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-threads--records 'info))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-threads--records 'warn))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-threads--records 'error)))
       ,@body)))

(defun zettel-workspace-test-threads--recorded (level prefix)
  "Whether a record at LEVEL starting with PREFIX was made."
  (cl-some (lambda (r) (and (eq (car r) level) (string-prefix-p prefix (cdr r))))
           zettel-workspace-test-threads--records))

(ert-deftest zettel-workspace-test-threads-a-new-thread-sends-its-question ()
  "The question read is sent as the thread's first question."
  (zettel-workspace-test-threads--with nil
    (let ((zettel-workspace-test-threads--answer
           '(:response (:arm :success :value (:thread (:id "t1" :dir "/z/why-blue"))))))
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-required-prompt)
                 (lambda (&rest _) "why is the sky blue?")))
        (zettel-workspace-thread-new))
      (should (equal zettel-workspace-test-threads--sent '((:question "why is the sky blue?"))))
      (should (zettel-workspace-test-threads--recorded 'info "elisp.threads.created id=t1 name=why-blue"))
      (should (null zettel-workspace-test-threads--switched)))))

(defmacro zettel-workspace-test-threads--with-background-send (last-thread &rest body)
  "Run BODY with LAST-THREAD the thread viewed last, recording the sends.
Binds `sent' to the (ORIGIN PROMPT WS) list `zettel-workspace--send' received
and `said' to the last message."
  (declare (indent 1))
  `(zettel-workspace-test-threads--with nil
     (let ((sent nil) (said nil))
       (cl-letf (((symbol-function 'zettel-workspace--sidebar-app-last-thread) (lambda () ,last-thread))
                 ((symbol-function 'zettel-workspace-verbs--read-required-prompt)
                  (lambda (&rest _) "and the moon?"))
                 ((symbol-function 'zettel-workspace--send)
                  (lambda (origin &optional prompt ws _force) (setq sent (list origin prompt ws))))
                 ((symbol-function 'message)
                  (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
         ,@body))))

(ert-deftest zettel-workspace-test-threads-background-send-submits-to-the-last-thread ()
  "The question goes to the last thread under its own origin."
  (zettel-workspace-test-threads--with-background-send "chat/t"
    (zettel-workspace-thread-send-background)
    (should (equal sent '(:command-thread-background "and the moon?" "chat/t")))
    (should (equal said "[zettel] Asked chat/t"))
    (should (zettel-workspace-test-threads--recorded
             'info "elisp.threads.background-send thread=chat/t chars=13"))))

(ert-deftest zettel-workspace-test-threads-background-send-never-switches ()
  "The frame is not moved onto the thread."
  (zettel-workspace-test-threads--with-background-send "chat/t"
    (zettel-workspace-thread-send-background)
    (should (null zettel-workspace-test-threads--switched))))

(ert-deftest zettel-workspace-test-threads-background-send-without-a-thread-is-refused ()
  "With no thread nothing is read or sent: the user is told and the refusal logged."
  (zettel-workspace-test-threads--with-background-send nil
    (should-error (zettel-workspace-thread-send-background) :type 'user-error)
    (should (null sent))
    (should (zettel-workspace-test-threads--recorded
             'warn "elisp.threads.background-send-refused reason=no-thread"))))

(ert-deftest zettel-workspace-test-threads-a-refused-or-unsent-thread-is-reported ()
  "A refusal is recorded at WARN with its detail, a transport failure at ERROR."
  (dolist (case '(((:response (:arm :error :value (:cause (:arm :creation-failed :value (:detail "no name")))))
                   warn "elisp.threads.create-refused")
                  ((:failure (:code unavailable))
                   error "elisp.threads.create-failed")))
    (zettel-workspace-test-threads--with nil
      (let ((zettel-workspace-test-threads--answer (nth 0 case)))
        (zettel-workspace-threads--create "why?")
        (should (zettel-workspace-test-threads--recorded (nth 1 case) (nth 2 case)))))))

(ert-deftest zettel-workspace-test-threads-no-daemon-is-refused-loudly ()
  "With no daemon connected, nothing is sent and the user is told."
  (zettel-workspace-test-threads--with nil
    (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
      (should-error (zettel-workspace-threads--create "why?") :type 'user-error)
      (should (null zettel-workspace-test-threads--sent))
      (should (zettel-workspace-test-threads--recorded 'warn "elisp.threads.create-unsent")))))

(ert-deftest zettel-workspace-test-threads-recent-opens-the-newest-thread ()
  "`SPC TAB T' opens the thread last interacted with."
  (zettel-workspace-test-threads--with '(("t2" "newer" "chat/newer") ("t1" "older" "chat/older"))
    (zettel-workspace-thread-recent)
    (should (equal zettel-workspace-test-threads--switched '(("t2" . thread-recent))))))

(ert-deftest zettel-workspace-test-threads-a-thread-not-held-here-is-switched-to-by-its-ref ()
  "A thread with no workspace here (held only while selected) is switched to by its
ref."
  (zettel-workspace-test-threads--with '(("t1" "why" nil))
    (zettel-workspace-thread-recent)
    (should (equal zettel-workspace-test-threads--switched '(("t1" . thread-recent))))
    (should (zettel-workspace-test-threads--recorded 'info "elisp.threads.open id=t1"))))

(ert-deftest zettel-workspace-test-threads-pick-opens-the-named-thread ()
  "`SPC TAB .' opens the thread picked by name."
  (zettel-workspace-test-threads--with '(("t2" "newer" "chat/newer") ("t1" "older" "chat/older"))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "older")))
      (zettel-workspace-thread-pick))
    (should (equal zettel-workspace-test-threads--switched '(("t1" . thread-picker))))))

(ert-deftest zettel-workspace-test-threads-no-thread-yet-is-refused ()
  "With no thread at all, opening one is refused."
  (zettel-workspace-test-threads--with nil
    (should-error (zettel-workspace-thread-recent) :type 'user-error)
    (should-error (zettel-workspace-thread-pick) :type 'user-error)))

(ert-deftest zettel-workspace-test-threads-the-daemons-request-opens-the-prompt ()
  "The sidebar's button opens the new-thread prompt, off the process filter."
  (zettel-workspace-test-threads--with nil
    (let (opened)
      (cl-letf (((symbol-function 'run-at-time) (lambda (_ _ fn) (funcall fn)))
                ((symbol-function 'zettel-workspace--when-minibuffer-free)
                 (lambda (_scope _label _key fn) (funcall fn nil)))
                ((symbol-function 'call-interactively) (lambda (cmd) (setq opened cmd))))
        (zettel-workspace-thread-requested))
      (should (eq opened 'zettel-workspace-thread-new)))))

;;;; ---- Opening Chats from outside Emacs ----

(ert-deftest zettel-workspace-test-threads-a-launch-opens-the-newest-thread-at-once ()
  "With a roster in hand, a launch opens the most recent thread."
  (zettel-workspace-test-threads--with '(("t-2" "newer" "chat/newer") ("t-1" "older" "chat/older"))
    (let ((zettel-workspace-threads--recent-owed nil))
      ;; Act
      (zettel-workspace-thread-recent-when-ready)
      ;; Assert
      (should (equal zettel-workspace-test-threads--switched '(("t-2" . launch)))))))

(ert-deftest zettel-workspace-test-threads-a-launch-before-the-roster-waits-for-it ()
  "Before the first roster a launch opens nothing, and the roster's arrival opens
it once."
  (zettel-workspace-test-threads--with '(("t-1" "why" "chat/why"))
    (let ((roster zettel-workspace-roster-view)
          (zettel-workspace-threads--recent-owed nil))
      (let ((zettel-workspace-roster-view nil))
        ;; Act
        (zettel-workspace-thread-recent-when-ready)
        ;; Assert
        (should (null zettel-workspace-test-threads--switched))
        (should (zettel-workspace-test-threads--recorded 'info "elisp.threads.launch-deferred")))
      (zettel-workspace-threads--launch-on-roster roster)
      (zettel-workspace-threads--launch-on-roster roster)
      (should (equal zettel-workspace-test-threads--switched '(("t-1" . launch)))))))

(ert-deftest zettel-workspace-test-threads-a-launch-with-no-thread-says-so ()
  "A launch with no thread yet raises nothing, and records it."
  (zettel-workspace-test-threads--with '()
    (let ((zettel-workspace-threads--recent-owed nil))
      ;; Act
      (zettel-workspace-thread-recent-when-ready)
      ;; Assert
      (should (null zettel-workspace-test-threads--switched))
      (should (zettel-workspace-test-threads--recorded 'info "elisp.threads.launch-no-thread")))))

(ert-deftest zettel-workspace-test-threads-the-launch-file-opens-chats-and-closes ()
  "Visiting the launch file drops its buffer and opens the most recent thread."
  (zettel-workspace-test-threads--with '(("t-1" "why" "chat/why"))
    (let* ((zettel-workspace-threads--recent-owed nil)
           ;; A copy of the launch file Gippity.app opens, so its name is the
           ;; real one and the visit cannot touch the checked-in file.
           (file (let ((copy (make-temp-file "gippity" t)))
                   (copy-file (expand-file-name "open-chats.zettel-workspace-chats"
                                                (file-name-directory (symbol-file 'zettel-workspace-threads-launch-mode 'defun)))
                              (file-name-as-directory copy) t)
                   (expand-file-name "open-chats.zettel-workspace-chats" copy)))
           (before (copy-sequence timer-list))
           (buffer (find-file-noselect file))
           (scheduled (cl-set-difference timer-list before)))
      (unwind-protect
          (progn
            ;; Act: the deferred half, the one timer the visit scheduled.
            (should (= (length scheduled) 1))
            (timer-event-handler (car scheduled))
            ;; Assert
            (should-not (buffer-live-p buffer))
            (should (equal zettel-workspace-test-threads--switched '(("t-1" . launch)))))
        (delete-directory (file-name-directory file) t)))))

(provide 'test-threads)

;;; test-threads.el ends here

(ert-deftest zettel-workspace-test-threads-an-archived-thread-is-offered-to-no-command ()
  "The thread commands see only open threads: an archived one is the sidebar's to
restore."
  (let ((zettel-workspace-roster-view
         (list :threads (list :rows (list (list :thread '(:id "t2") :name "archived"
                                                :standing '(:arm :archived :value nil))
                                          (list :thread '(:id "t1") :name "open"
                                                :standing '(:arm :open :value nil)))))))
    (should (equal (mapcar (lambda (row) (plist-get row :name)) (zettel-workspace-roster-threads))
                   '("open")))))
