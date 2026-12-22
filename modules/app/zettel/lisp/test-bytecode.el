;;; test-bytecode.el --- ERT tests for Zettel bytecode.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run through the daemon: zettel test run -ert lisp/test-bytecode.el

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar zettel-workspace-test-bc--infos nil "Every info record, newest first.")
(defvar zettel-workspace-test-bc--errors nil "Every error record, newest first.")
(defvar zettel-workspace-test-bc--timers nil "Every timer key registered, newest first.")
(defvar zettel-workspace-test-bc--cancelled nil "Every timer key cancelled, newest first.")
(defvar zettel-workspace-test-bc--input-pending nil "What the stubbed `input-pending-p' answers.")

(defmacro zettel-workspace-test-bc--with-root (var &rest body)
  "Bind VAR to a fresh temp module root for BODY, deleted afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-dir ,var "zettel-workspace-bc-root" ,@body))

(defun zettel-workspace-test-bc--load-module (root module source)
  "Write SOURCE as MODULE's file under ROOT and load it as a reload does."
  (let ((file (zettel-workspace--elisp-module-file root module)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (insert ";;; -*- lexical-binding: t; -*-\n" source))
    (load file nil t t)
    file))

(defmacro zettel-workspace-test-bc--with (&rest body)
  "Run BODY with recorded logs and timers, a settable clock and no run."
  (declare (indent 0))
  `(let ((zettel-workspace-test-bc--infos nil)
         (zettel-workspace-test-bc--errors nil)
         (zettel-workspace-test-bc--timers nil)
         (zettel-workspace-test-bc--cancelled nil)
         (zettel-workspace-test-bc--input-pending nil)
         (zettel-workspace-bytecode--queue nil)
         (zettel-workspace-bytecode--run nil))
     (zettel-workspace-test--with-clock 100.0
       (cl-letf (((symbol-function 'input-pending-p)
                  (lambda (&rest _) zettel-workspace-test-bc--input-pending))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-into zettel-workspace-test-bc--infos))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (zettel-workspace-test--record-into zettel-workspace-test-bc--errors))
                 ((symbol-function 'run-with-timer) (lambda (&rest _) (timer-create)))
                 ((symbol-function 'zettel-workspace--register-timer)
                  (lambda (key timer) (push key zettel-workspace-test-bc--timers) timer))
                 ((symbol-function 'zettel-workspace--cancel-timer-key)
                  (lambda (key) (push key zettel-workspace-test-bc--cancelled) t)))
         ,@body))))

(defconst zettel-workspace-test-bc--source
  (concat "(defun zettel-workspace-test-bc-one (x) (let ((y (1+ x))) (* y 2)))\n"
          "(defun zettel-workspace-test-bc-two (x) (concat \"two-\" x))\n"
          "(let ((shared 0))\n"
          "  (defun zettel-workspace-test-bc-bump () (setq shared (1+ shared))))\n")
  "A module defining two top-level functions and one closure over a `let'.")

(defun zettel-workspace-test-bc--costed (fn &rest args)
  "Run FN on ARGS as `zettel-workspace-stall-culprit-cost' does, at a cost by
function.
`zettel-workspace-test-bc-one' costs 2.5ms and 5kb, any other 3.0ms and 7kb."
  (cons (apply fn args)
        (if (eq (car args) 'zettel-workspace-test-bc-one)
            '(:elapsed-ms 2.5 :allocated-kb 5)
          '(:elapsed-ms 3.0 :allocated-kb 7))))

;;;; ---- What a load defined ----

(ert-deftest zettel-workspace-test-bc-file-functions-lists-top-level-definitions-in-order ()
  "The interpreted top-level definitions of the file are listed in definition
order."
  (zettel-workspace-test-bc--with-root root
    ;; Arrange
    (let ((file (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
      ;; Act / Assert
      (should (equal (plist-get (zettel-workspace-bytecode-file-functions file) :functions)
                     '(zettel-workspace-test-bc-one zettel-workspace-test-bc-two))))))

(ert-deftest zettel-workspace-test-bc-file-functions-counts-a-closure-and-leaves-it-out ()
  "A function that closed over a `let' is counted, never listed."
  (zettel-workspace-test-bc--with-root root
    ;; Arrange
    (let ((file (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
      ;; Act / Assert
      (should (= (plist-get (zettel-workspace-bytecode-file-functions file) :closures) 1)))))

(ert-deftest zettel-workspace-test-bc-file-functions-lists-a-definition-under-a-file-special ()
  "A definition whose environment only declares a variable special is listed."
  (zettel-workspace-test-bc--with-root root
    ;; Arrange
    (let ((file (zettel-workspace-test-bc--load-module
                 root "gamma"
                 (concat "(defvar zettel-workspace-test-bc--local-special)\n"
                         "(defun zettel-workspace-test-bc-four () 4)\n"))))
      ;; Act / Assert
      (should (equal (aref (symbol-function 'zettel-workspace-test-bc-four) 2)
                     '(zettel-workspace-test-bc--local-special t)))
      (should (equal (plist-get (zettel-workspace-bytecode-file-functions file) :functions)
                     '(zettel-workspace-test-bc-four))))))

(ert-deftest zettel-workspace-test-bc-file-functions-leaves-out-a-compiled-definition ()
  "A definition no longer interpreted is not listed."
  (zettel-workspace-test-bc--with-root root
    ;; Arrange
    (let ((file (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
      (byte-compile 'zettel-workspace-test-bc-one)
      ;; Act / Assert
      (should (equal (plist-get (zettel-workspace-bytecode-file-functions file) :functions)
                     '(zettel-workspace-test-bc-two))))))

(ert-deftest zettel-workspace-test-bc-file-functions-answers-nil-for-a-file-never-loaded ()
  "A file with no `load-history' entry answers nil."
  ;; Act / Assert
  (should-not (zettel-workspace-bytecode-file-functions "/nowhere/lisp/never.el")))

;;;; ---- Scheduling ----

(ert-deftest zettel-workspace-test-bc-schedule-queues-every-module-in-order ()
  "The queue holds every module's functions, module by module, with its file."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source))
            (beta (zettel-workspace-test-bc--load-module
                   root "beta" "(defun zettel-workspace-test-bc-three () 3)\n")))
        ;; Act
        (zettel-workspace-bytecode-schedule root '("alpha" "beta"))
        ;; Assert
        (should (equal zettel-workspace-bytecode--queue
                       `((zettel-workspace-test-bc-one . ,alpha)
                         (zettel-workspace-test-bc-two . ,alpha)
                         (zettel-workspace-test-bc-three . ,beta))))))))

(ert-deftest zettel-workspace-test-bc-schedule-arms-the-compile-timer ()
  "Scheduling arms the slice timer under `:bytecode'."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      ;; Act
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Assert
      (should (equal zettel-workspace-test-bc--timers '(:bytecode))))))

(ert-deftest zettel-workspace-test-bc-schedule-records-what-it-queued ()
  "The scheduled record counts the functions, files and closures."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      ;; Act
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Assert
      (should (equal zettel-workspace-test-bc--infos
                     '("elisp.bytecode.scheduled functions=2 files=1 closures=1"))))))

(ert-deftest zettel-workspace-test-bc-schedule-errors-on-a-module-never-loaded ()
  "A module with no `load-history' entry is an ERROR naming it, and queues nothing."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Act
      (zettel-workspace-bytecode-schedule root '("ghost"))
      ;; Assert
      (should (equal zettel-workspace-test-bc--errors
                     (list (format "elisp.bytecode.module-not-loaded module=ghost file=%S"
                                   (zettel-workspace--elisp-module-file root "ghost")))))
      (should-not zettel-workspace-bytecode--queue))))

(ert-deftest zettel-workspace-test-bc-schedule-replaces-a-run-under-way ()
  "A later load's schedule drops what the earlier run had left."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((beta (zettel-workspace-test-bc--load-module
                   root "beta" "(defun zettel-workspace-test-bc-three () 3)\n")))
        (setq zettel-workspace-bytecode--queue '((zettel-workspace-test-bc-stale . "/old.el")))
        ;; Act
        (zettel-workspace-bytecode-schedule root '("beta"))
        ;; Assert
        (should (equal zettel-workspace-bytecode--queue `((zettel-workspace-test-bc-three . ,beta))))))))

;;;; ---- The slices ----

(ert-deftest zettel-workspace-test-bc-slice-installs-byte-code ()
  "A slice with time enough compiles every queued function to byte-code."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Act
      (zettel-workspace-bytecode--slice)
      ;; Assert
      (should (byte-code-function-p (symbol-function 'zettel-workspace-test-bc-one)))
      (should (byte-code-function-p (symbol-function 'zettel-workspace-test-bc-two))))))

(ert-deftest zettel-workspace-test-bc-slice-keeps-what-a-function-answers ()
  "A compiled function answers what its interpreted definition answered."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Act
      (zettel-workspace-bytecode--slice)
      ;; Assert
      (should (equal (list (zettel-workspace-test-bc-one 4) (zettel-workspace-test-bc-two "x"))
                     '(10 "two-x"))))))

(ert-deftest zettel-workspace-test-bc-slice-leaves-a-closure-interpreted ()
  "The closure over a `let' keeps its interpreted definition and its binding."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Act
      (zettel-workspace-bytecode--slice)
      ;; Assert
      (should (interpreted-function-p (symbol-function 'zettel-workspace-test-bc-bump)))
      (should (= (zettel-workspace-test-bc-bump) 1)))))

(ert-deftest zettel-workspace-test-bc-slice-yields-at-its-deadline ()
  "A slice stops after the function that crosses its time, leaving the rest queued."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (zettel-workspace-bytecode-schedule root '("alpha"))
        (advice-add 'zettel-workspace-bytecode--compile :after
                    (lambda (&rest _) (setq zettel-workspace-test--clock
                                            (+ zettel-workspace-test--clock 1.0)))
                    '((name . zettel-workspace-test-bc-tick)))
        (unwind-protect
            ;; Act
            (zettel-workspace-bytecode--slice)
          (advice-remove 'zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-tick))
        ;; Assert
        (should (equal zettel-workspace-bytecode--queue `((zettel-workspace-test-bc-two . ,alpha))))
        (should-not zettel-workspace-test-bc--cancelled)))))

(ert-deftest zettel-workspace-test-bc-slice-with-input-pending-compiles-nothing ()
  "Input already pending when a slice starts leaves the whole queue for the next."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (zettel-workspace-bytecode-schedule root '("alpha"))
        (setq zettel-workspace-test-bc--input-pending t)
        ;; Act
        (zettel-workspace-bytecode--slice)
        ;; Assert
        (should (equal (car zettel-workspace-bytecode--queue) `(zettel-workspace-test-bc-one . ,alpha)))
        (should (interpreted-function-p (symbol-function 'zettel-workspace-test-bc-one)))
        (should (= (plist-get zettel-workspace-bytecode--run :interrupted) 1))))))

(ert-deftest zettel-workspace-test-bc-slice-input-arriving-mid-compile-finishes-that-function ()
  "Input arriving during a compile ends the slice after that function, not inside
it."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (zettel-workspace-bytecode-schedule root '("alpha"))
        (advice-add 'zettel-workspace-bytecode--compile :after
                    (lambda (&rest _) (setq zettel-workspace-test-bc--input-pending t))
                    '((name . zettel-workspace-test-bc-input)))
        (unwind-protect
            ;; Act
            (zettel-workspace-bytecode--slice)
          (advice-remove 'zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-input))
        ;; Assert
        (should (byte-code-function-p (symbol-function 'zettel-workspace-test-bc-one)))
        (should (equal zettel-workspace-bytecode--queue `((zettel-workspace-test-bc-two . ,alpha))))
        (should (= (plist-get zettel-workspace-bytecode--run :interrupted) 1))))))

(ert-deftest zettel-workspace-test-bc-slice-never-binds-throw-on-input ()
  "A compile runs with `throw-on-input' unbound, so stored input can never throw."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      (let ((seen 'unset))
        (advice-add 'zettel-workspace-bytecode--compile :before
                    (lambda (&rest _) (setq seen throw-on-input))
                    '((name . zettel-workspace-test-bc-throw)))
        (unwind-protect
            ;; Act
            (zettel-workspace-bytecode--slice)
          (advice-remove 'zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-throw))
        ;; Assert
        (should (null seen))))))

(ert-deftest zettel-workspace-test-bc-last-slice-cancels-the-timer ()
  "The slice that empties the queue cancels the `:bytecode' timer."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Act
      (zettel-workspace-bytecode--slice)
      ;; Assert
      (should (equal zettel-workspace-test-bc--cancelled '(:bytecode)))
      (should-not zettel-workspace-bytecode--run))))

(ert-deftest zettel-workspace-test-bc-last-slice-records-the-run ()
  "The run's end is recorded with what it compiled and how long it took."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      ;; Act
      (cl-letf (((symbol-function 'zettel-workspace-stall-culprit-cost) #'zettel-workspace-test-bc--costed))
        (zettel-workspace-bytecode--slice))
      ;; Assert
      (should (equal (car zettel-workspace-test-bc--infos)
                     (concat "elisp.bytecode.compiled functions=2 failed=0 closures=1 files=1 slices=1 interrupted=0 cpu-ms=0 wall-ms=0"
                             " slowest=zettel-workspace-test-bc-two=3.0ms/7kb,zettel-workspace-test-bc-one=2.5ms/5kb"))))))

(ert-deftest zettel-workspace-test-bc-each-compile-is-measured-by-the-cost-helper ()
  "Every queued function's compile runs through
`zettel-workspace-stall-culprit-cost'."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      (let ((measured nil))
        ;; Act
        (cl-letf (((symbol-function 'zettel-workspace-stall-culprit-cost)
                   (lambda (fn &rest args)
                     (push (cons fn (car args)) measured)
                     (apply #'zettel-workspace-test-bc--costed fn args))))
          (zettel-workspace-bytecode--slice))
        ;; Assert
        (should (equal (nreverse measured)
                       '((zettel-workspace-bytecode--compile . zettel-workspace-test-bc-one)
                         (zettel-workspace-bytecode--compile . zettel-workspace-test-bc-two))))))))

(ert-deftest zettel-workspace-test-bc-keep-slowest-orders-slowest-first ()
  "A compile slower than those kept goes ahead of them."
  (should (equal (zettel-workspace-bytecode--keep-slowest
                  '((a :elapsed-ms 4.0 :allocated-kb 1)) 'b '(:elapsed-ms 9.0 :allocated-kb 2))
                 '((b :elapsed-ms 9.0 :allocated-kb 2) (a :elapsed-ms 4.0 :allocated-kb 1)))))

(ert-deftest zettel-workspace-test-bc-keep-slowest-drops-past-the-limit ()
  "Only the `zettel-workspace-bytecode-slowest-recorded' slowest are kept."
  (let ((zettel-workspace-bytecode-slowest-recorded 2))
    (should (equal (zettel-workspace-bytecode--keep-slowest
                    '((a :elapsed-ms 9.0 :allocated-kb 1) (b :elapsed-ms 4.0 :allocated-kb 1))
                    'c '(:elapsed-ms 1.0 :allocated-kb 1))
                   '((a :elapsed-ms 9.0 :allocated-kb 1) (b :elapsed-ms 4.0 :allocated-kb 1))))))

(ert-deftest zettel-workspace-test-bc-keep-slowest-leaves-its-list-alone ()
  "The list passed in is not changed by the sort."
  (let ((kept (list (cons 'a '(:elapsed-ms 1.0 :allocated-kb 1)))))
    (zettel-workspace-bytecode--keep-slowest kept 'b '(:elapsed-ms 9.0 :allocated-kb 1))
    (should (equal kept '((a :elapsed-ms 1.0 :allocated-kb 1))))))

;;;; ---- One function's compile ----

(ert-deftest zettel-workspace-test-bc-compile-failure-is-an-error-naming-the-function ()
  "A compile that signals is an ERROR naming the function, its file and the error."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (cl-letf (((symbol-function 'byte-compile) (lambda (_) (error "Boom"))))
          ;; Act
          (should (eq (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-one alpha) 'failed)))
        ;; Assert
        (should (equal zettel-workspace-test-bc--errors
                       (list (format "elisp.bytecode.compile-failed function=zettel-workspace-test-bc-one file=%S error=(error \"Boom\")"
                                     alpha))))))))

(ert-deftest zettel-workspace-test-bc-compile-keys-log-sites-by-the-function-compiled ()
  "A log macro the compile expands is keyed by the function being compiled."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source))
            (seen nil))
        (cl-letf (((symbol-function 'byte-compile)
                   (lambda (_) (setq seen zettel-workspace-log-site-function))))
          ;; Act
          (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-one alpha))
        ;; Assert
        (should (equal seen "zettel-workspace-test-bc-one"))))))

(ert-deftest zettel-workspace-test-bc-compile-has-the-compiler-signal-its-error ()
  "The compiler signals its error instead of drawing it on screen only."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source))
            (seen nil))
        (cl-letf (((symbol-function 'byte-compile)
                   (lambda (_) (setq seen byte-compile-debug))))
          ;; Act
          (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-one alpha))
        ;; Assert
        (should (eq seen t))))))

(ert-deftest zettel-workspace-test-bc-compile-failure-leaves-the-definition-working ()
  "A failed compile leaves the interpreted definition installed."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (cl-letf (((symbol-function 'byte-compile) (lambda (_) (error "Boom"))))
          ;; Act
          (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-one alpha))
        ;; Assert
        (should (interpreted-function-p (symbol-function 'zettel-workspace-test-bc-one)))
        (should (= (zettel-workspace-test-bc-one 4) 10))))))

(ert-deftest zettel-workspace-test-bc-compile-that-installs-nothing-is-an-error ()
  "A compile that leaves no byte-code installed is an ERROR, not a success."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (let ((alpha (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)))
        (cl-letf (((symbol-function 'byte-compile) #'ignore))
          ;; Act
          (should (eq (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-one alpha) 'failed)))
        ;; Assert
        (should (equal zettel-workspace-test-bc--errors
                       (list (format "elisp.bytecode.compile-failed function=zettel-workspace-test-bc-one file=%S error=the compile installed no byte-code"
                                     alpha))))))))

(ert-deftest zettel-workspace-test-bc-compile-skips-a-definition-replaced-since ()
  "A function redefined since it was queued is skipped, not compiled or failed."
  (zettel-workspace-test-bc--with
    ;; Arrange
    (defalias 'zettel-workspace-test-bc-replaced (byte-compile (lambda () 1)))
    ;; Act / Assert
    (should (eq (zettel-workspace-bytecode--compile 'zettel-workspace-test-bc-replaced "/x.el") 'skipped))
    (should-not zettel-workspace-test-bc--errors)))

(ert-deftest zettel-workspace-test-bc-a-failed-compile-is-counted-and-the-run-goes-on ()
  "A failed function counts as failed and the rest of the queue still compiles."
  (zettel-workspace-test-bc--with
    (zettel-workspace-test-bc--with-root root
      ;; Arrange
      (zettel-workspace-test-bc--load-module root "alpha" zettel-workspace-test-bc--source)
      (zettel-workspace-bytecode-schedule root '("alpha"))
      (let ((real (symbol-function 'byte-compile)))
        (cl-letf (((symbol-function 'byte-compile)
                   (lambda (form) (if (eq form 'zettel-workspace-test-bc-one) (error "Boom")
                                    (funcall real form)))))
          ;; Act
          (zettel-workspace-bytecode--slice)))
      ;; Assert
      (should (byte-code-function-p (symbol-function 'zettel-workspace-test-bc-two)))
      (should (string-match-p "functions=1 failed=1 " (car zettel-workspace-test-bc--infos))))))

(provide 'test-bytecode)

;;; test-bytecode.el ends here
