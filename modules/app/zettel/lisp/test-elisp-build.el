;;; test-elisp-build.el --- ERT tests for elisp-build.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs -batch -Q -l ert -l lisp/test-elisp-build.el -f ert-run-tests-batch-and-exit
;;
;; The elisp build is a CROSS-LANGUAGE contract: `proto/vocab/elisp-build.json'
;; is the vector the daemon's Go side asserts too, so both the pure build
;; function and the per-file hashing are held to every case in it.  The
;; pushed reload is driven with its external boundary (the `load') and the
;; heartbeat assertion stubbed, against a module root built in a temp dir.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(defconst zettel-workspace-test-eb--vector-file
  (expand-file-name "../proto/vocab/elisp-build.json"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The cross-language elisp-build vector.")

(defun zettel-workspace-test-eb--cases ()
  "Return the vector's cases, each an alist with `name', `modules' and `want'."
  (alist-get 'cases
             (json-parse-string
              (with-temp-buffer
                (insert-file-contents zettel-workspace-test-eb--vector-file)
                (buffer-string))
              :object-type 'alist :array-type 'list :null-object nil)))

(defun zettel-workspace-test-eb--utf8-sha256 (content)
  "Return the SHA-256 of CONTENT's UTF-8 bytes."
  (secure-hash 'sha256 (encode-coding-string content 'utf-8)))

(defun zettel-workspace-test-eb--write-bytes (file content)
  "Write CONTENT to FILE as its UTF-8 bytes, creating its directory."
  (make-directory (file-name-directory file) t)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (encode-coding-string content 'utf-8))
    (let ((coding-system-for-write 'no-conversion))
      (write-region (point-min) (point-max) file nil 'silent))))

(defmacro zettel-workspace-test-eb--with-root (var &rest body)
  "Bind VAR to a fresh temp module root for BODY, deleted afterwards."
  (declare (indent 1))
  `(zettel-workspace-test--with-temp-dir ,var "zettel-workspace-eb-root" ,@body))

(defun zettel-workspace-test-eb--write-root (root modules &optional absent)
  "Write a module root at ROOT: config.el naming MODULES, and their sources.
Every module in ABSENT is named by config.el but gets no file."
  (zettel-workspace-test-eb--write-bytes
   (expand-file-name "config.el" root)
   (concat ";;; config.el\n"
           (mapconcat (lambda (m) (format "(zettel-workspace--load-module \"%s\")\n" m))
                      modules "")))
  (dolist (m modules)
    (unless (member m absent)
      (zettel-workspace-test-eb--write-bytes
       (expand-file-name (format "lisp/%s.el" m) root)
       (format ";;; %s.el\n" m)))))

;;;; ---- Harness for the logger and the reload's boundaries ----

(defvar zettel-workspace-test-eb--logs nil
  "Log records captured by the harness, newest first: (LEVEL . TEXT).")

(defvar zettel-workspace-test-eb--messages nil
  "Echo-area messages captured by the harness, newest first.")

(defvar zettel-workspace-test-eb--loaded nil
  "Files the stubbed load boundary was asked to load, newest first.")

(defvar zettel-workspace-test-eb--heartbeat nil
  "What the stubbed heartbeat assertion answers.")

(defvar zettel-workspace-test-eb--heartbeat-ran nil
  "Non-nil once the stubbed heartbeat assertion ran.")

(defvar zettel-workspace-test-eb--timers nil
  "`run-at-time' calls captured by the harness, newest first: (SECS FN ARGS).")

(defvar zettel-workspace-test-eb--failing-loads nil
  "Base names whose load the stubbed boundary fails.")

(defun zettel-workspace-test-eb--logged-p (level substring)
  "Return non-nil when a LEVEL record containing SUBSTRING was captured."
  (and (seq-some (lambda (entry)
                   (and (eq (car entry) level) (string-search substring (cdr entry))))
                 zettel-workspace-test-eb--logs)
       t))

(defvar zettel-workspace-test-eb--compiles nil
  "Every compile the reload scheduled, newest first, as (ROOT MODULES).")

(defvar zettel-workspace-test-eb--reported nil
  "Every editor latency the reload reported, newest first, as (KIND SECONDS).")

(defconst zettel-workspace-test-eb--real-undefined-functions
  (symbol-function 'zettel-workspace--elisp-undefined-functions)
  "The real collector of Zettel functions no loaded file defines.")

(defvar zettel-workspace-test-eb--retirable []
  "The symbols a case lets the retirement reach.
The retirement walks the whole obarray of the batch Emacs, so every case
confines it to the symbols the case itself defines: the real collector
still decides, and its answer is narrowed to these, so no other definition
of the batch Emacs is ever retired.  A VECTOR, never a list: the retirement
clears every list variable holding a retired symbol, this one included.")

(defun zettel-workspace-test-eb--confined-undefined-functions ()
  "Answer the real collector's functions that are
`zettel-workspace-test-eb--retirable'."
  (seq-filter (lambda (symbol) (seq-contains-p zettel-workspace-test-eb--retirable symbol #'eq))
              (funcall zettel-workspace-test-eb--real-undefined-functions)))

(defmacro zettel-workspace-test-eb--with-retirable (symbols &rest body)
  "Run BODY with the retirement confined to SYMBOLS, each unbound afterwards."
  (declare (indent 1))
  `(let ((zettel-workspace-test-eb--retirable (vconcat ,symbols)))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace--elisp-undefined-functions)
                    #'zettel-workspace-test-eb--confined-undefined-functions))
           ,@body)
       (seq-do #'fmakunbound zettel-workspace-test-eb--retirable))))

(defmacro zettel-workspace-test-eb--with-harness (&rest body)
  "Run BODY with the logger, `message', the load and the assertion stubbed.
The retirement is confined to `zettel-workspace-test-eb--retirable', empty
unless
a case binds it."
  (declare (indent 0))
  `(let ((zettel-workspace-test-eb--logs nil)
         (zettel-workspace-test-eb--messages nil)
         (zettel-workspace-test-eb--loaded nil)
         (zettel-workspace-test-eb--heartbeat '(:armed (a) :rearmed nil :failed nil :unavailable nil))
         (zettel-workspace-test-eb--heartbeat-ran nil)
         (zettel-workspace-test-eb--timers nil)
         (zettel-workspace-test-eb--failing-loads nil)
         (zettel-workspace-test-eb--reported nil)
         (zettel-workspace-test-eb--compiles nil)
         (zettel-workspace--elisp-module-builds zettel-workspace--elisp-module-builds))
     (cl-letf (((symbol-function 'zettel-workspace--elisp-undefined-functions)
                #'zettel-workspace-test-eb--confined-undefined-functions)
               ((symbol-function 'zettel-workspace-bytecode-schedule)
                (lambda (root modules) (push (list root modules) zettel-workspace-test-eb--compiles)))
               ((symbol-function 'zettel-workspace-latency-report-editor)
                (lambda (kind seconds) (push (list kind seconds) zettel-workspace-test-eb--reported)))
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-eb--logs)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-eb--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-eb--logs)))
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) zettel-workspace-test-eb--messages)))
               ((symbol-function 'run-at-time)
                (lambda (secs _repeat fn &rest args)
                  (push (list secs fn args) zettel-workspace-test-eb--timers)
                  (timer-create)))
               ((symbol-function 'zettel-workspace--elisp-reload-load-file)
                (lambda (file)
                  (push file zettel-workspace-test-eb--loaded)
                  (when (member (file-name-base file) zettel-workspace-test-eb--failing-loads)
                    (error "Boom in %s" (file-name-base file)))))
               ((symbol-function 'zettel-workspace--assert-heartbeat-armed)
                (lambda ()
                  (setq zettel-workspace-test-eb--heartbeat-ran t)
                  zettel-workspace-test-eb--heartbeat)))
       ,@body)))

;;;; ---- The build: the cross-language vector ----

(ert-deftest zettel-workspace-test-eb-vector-pure-build ()
  "The pure build reproduces every case of the vector."
  (dolist (case (zettel-workspace-test-eb--cases))
    ;; Arrange
    (let ((entries (delq nil
                         (mapcar (lambda (m)
                                   (let ((content (alist-get 'content m)))
                                     (and content
                                          (cons (alist-get 'name m)
                                                (zettel-workspace-test-eb--utf8-sha256 content)))))
                                 (alist-get 'modules case)))))
      ;; Act / Assert
      (should (equal (list (alist-get 'name case)
                           (zettel-workspace-elisp-build-of entries))
                     (list (alist-get 'name case) (alist-get 'want case)))))))

(ert-deftest zettel-workspace-test-eb-vector-per-file-hashing ()
  "Hashing each case's files, written as UTF-8 bytes, reproduces the vector."
  (dolist (case (zettel-workspace-test-eb--cases))
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (let ((names (mapcar (lambda (m) (alist-get 'name m)) (alist-get 'modules case))))
        (dolist (m (alist-get 'modules case))
          (when (alist-get 'content m)
            (zettel-workspace-test-eb--write-bytes
             (expand-file-name (format "lisp/%s.el" (alist-get 'name m)) root)
             (alist-get 'content m))))
        ;; Act
        (let ((build (zettel-workspace-elisp-build-of
                      (zettel-workspace-elisp-build-entries root names))))
          ;; Assert
          (should (equal (list (alist-get 'name case) build)
                         (list (alist-get 'name case) (alist-get 'want case)))))))))

(ert-deftest zettel-workspace-test-eb-vector-is-not-empty ()
  "The vector the two suites above iterate actually carries cases."
  ;; Arrange / Act / Assert
  (should (>= (length (zettel-workspace-test-eb--cases)) 5)))

;;;; ---- The current build ----

(ert-deftest zettel-workspace-test-eb-current-build-is-the-recorded-modules-build ()
  "The running Emacs's build is the build of what config.el recorded."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace--elisp-module-builds '(("core" . "aa") ("status" . "bb")))
    ;; Act / Assert
    (should (equal (zettel-workspace-elisp-build)
                   (zettel-workspace-elisp-build-of '(("core" . "aa") ("status" . "bb")))))))

(ert-deftest zettel-workspace-test-eb-current-build-refuses-an-empty-record ()
  "No recorded module is a loud failure, never an empty build."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace--elisp-module-builds nil)
    ;; Act / Assert
    (should-error (zettel-workspace-elisp-build))))

(ert-deftest zettel-workspace-test-eb-harness-records-the-loaded-module-set ()
  "The batch load of config.el recorded one entry per module source, log-site
first.
config.el loads log-site.el as its first module: every later source's log
calls are log-site macros."
  ;; Arrange / Act / Assert
  (should (equal (caar zettel-workspace--elisp-module-builds) "log-site")))

;;;; ---- config.el's module list ----

(ert-deftest zettel-workspace-test-eb-config-modules-in-load-order ()
  "The module list is config.el's top-level load forms, in order."
  (zettel-workspace-test-eb--with-root root
    ;; Arrange
    (zettel-workspace-test-eb--write-root root '("core" "wire-common" "status"))
    ;; Act / Assert
    (should (equal (zettel-workspace--elisp-config-modules (expand-file-name "config.el" root))
                   '("core" "wire-common" "status")))))

(ert-deftest zettel-workspace-test-eb-config-modules-skip-indented-mentions ()
  "Only top-level lines count: an indented or commented mention is no module."
  (zettel-workspace-test-eb--with-root root
    ;; Arrange
    (zettel-workspace-test-eb--write-bytes
     (expand-file-name "config.el" root)
     (concat "(zettel-workspace--load-module \"core\")\n"
             "  (zettel-workspace--load-module \"nested\")\n"
             ";; (zettel-workspace--load-module \"commented\")\n"))
    ;; Act / Assert
    (should (equal (zettel-workspace--elisp-config-modules (expand-file-name "config.el" root))
                   '("core")))))

(ert-deftest zettel-workspace-test-eb-config-modules-match-the-real-loader ()
  "The reader finds exactly the modules the batch load of config.el recorded."
  ;; Arrange
  (let ((config (expand-file-name "../../config.el"
                                  (file-name-directory zettel-workspace-test-eb--vector-file))))
    ;; Act / Assert
    (should (equal (zettel-workspace--elisp-config-modules config)
                   (mapcar #'car zettel-workspace--elisp-module-builds)))))

;;;; ---- The pushed reload: the root check ----

(ert-deftest zettel-workspace-test-eb-reload-refused-on-a-root-mismatch ()
  "A reload naming another checkout is refused at ERROR with both roots."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/"))
      ;; Act
      (zettel-workspace-elisp-reload-handle '(:module-root "/theirs/zettel" :build "b1"))
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p
               :error "reload-refused reason=root-mismatch pushed-root=\"/theirs/zettel/\" running-root=\"/ours/zettel/\"")))))

(ert-deftest zettel-workspace-test-eb-reload-refusal-tells-the-user ()
  "A refused reload is a user-visible message naming both roots."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/"))
      ;; Act
      (zettel-workspace-elisp-reload-handle '(:module-root "/theirs/zettel" :build "b1"))
      ;; Assert
      (should (equal zettel-workspace-test-eb--messages
                     '("zettel: elisp reload REFUSED -- the deploy is for /theirs/zettel/, this Emacs runs /ours/zettel/"))))))

(ert-deftest zettel-workspace-test-eb-reload-refusal-loads-nothing ()
  "A refused reload schedules nothing and loads nothing."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/"))
      ;; Act
      (zettel-workspace-elisp-reload-handle '(:module-root "/theirs/zettel" :build "b1"))
      ;; Assert
      (should (equal (list zettel-workspace-test-eb--timers zettel-workspace-test-eb--loaded)
                     '(nil nil))))))

(ert-deftest zettel-workspace-test-eb-reload-root-compared-as-directory-names ()
  "The same root spelled without its trailing slash is still this Emacs's."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/"))
      ;; Act / Assert
      (should (zettel-workspace-elisp-reload-handle
               '(:module-root "/ours/zettel" :build "b1"))))))

(ert-deftest zettel-workspace-test-eb-reload-is-scheduled-out-of-the-filter ()
  "A reload for this root runs from a zero-delay timer, never in the filter."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/"))
      ;; Act
      (zettel-workspace-elisp-reload-handle '(:module-root "/ours/zettel/" :build "b1"))
      ;; Assert
      (should (equal zettel-workspace-test-eb--timers
                     '((0 zettel-workspace--elisp-reload-then ("/ours/zettel/" "b1" nil)))))
      (should (null zettel-workspace-test-eb--loaded)))))

(ert-deftest zettel-workspace-test-eb-reload-carries-its-completion-to-the-timer ()
  "A reload asked with ON-DONE hands it to the timer that runs the load."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-root "/ours/zettel/")
          (on-done #'ignore))
      ;; Act
      (zettel-workspace-elisp-reload-handle '(:module-root "/ours/zettel/" :build "b1") on-done)
      ;; Assert
      (should (equal zettel-workspace-test-eb--timers
                     `((0 zettel-workspace--elisp-reload-then ("/ours/zettel/" "b1" ,on-done))))))))

(ert-deftest zettel-workspace-test-eb-reload-then-reports-the-load-to-on-done ()
  "The completion is called with what the load answered."
  ;; Arrange
  (let (reported)
    (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-run) (lambda (_root _build) 'loaded)))
      ;; Act
      (zettel-workspace--elisp-reload-then "/r/" "b1" (lambda (ok) (setq reported (list ok)))))
    ;; Assert
    (should (equal reported '(loaded)))))

(ert-deftest zettel-workspace-test-eb-reload-then-reports-a-signalling-load-as-failed ()
  "A load that signals still calls the completion, with nil, and the signal
propagates."
  ;; Arrange
  (let (reported)
    (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-run)
               (lambda (_root _build) (error "boom"))))
      ;; Act
      (should-error (zettel-workspace--elisp-reload-then "/r/" "b1" (lambda (ok) (setq reported (list ok))))))
    ;; Assert
    (should (equal reported '(nil)))))

;;;; ---- The pushed reload: the load ----

(ert-deftest zettel-workspace-test-eb-reload-loads-the-module-set-in-config-order ()
  "Every module config.el names is loaded from ROOT, in config.el's order."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal (reverse zettel-workspace-test-eb--loaded)
                     (mapcar (lambda (m) (expand-file-name (format "lisp/%s.el" m) root))
                             '("core" "status" "autosave")))))))

(ert-deftest zettel-workspace-test-eb-reload-schedules-the-compile-of-what-it-loaded ()
  "The reload hands bytecode.el the root and the modules it loaded, in order."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal zettel-workspace-test-eb--compiles
                     (list (list root '("core" "status" "autosave"))))))))

(ert-deftest zettel-workspace-test-eb-reload-compiles-no-absent-module ()
  "An absent module contributes nothing to the compile the reload schedules."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status") '("status"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal zettel-workspace-test-eb--compiles (list (list root '("core"))))))))

(ert-deftest zettel-workspace-test-eb-reload-runs-the-heartbeat-assertion ()
  "The heartbeat assertion runs after the load."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should zettel-workspace-test-eb--heartbeat-ran))))

(ert-deftest zettel-workspace-test-eb-reload-reports-its-span-as-an-elisp-reload ()
  "The span from the first load to the heartbeat assertion is reported as
`elisp_reload'."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((clock '(10.0 10.25)))
        (cl-letf (((symbol-function 'zettel-workspace--now) (lambda () (pop clock))))
          ;; Act
          (zettel-workspace--elisp-reload-run root "any")))
      ;; Assert
      (should (equal zettel-workspace-test-eb--reported '((:elisp-reload 0.25)))))))

(ert-deftest zettel-workspace-test-eb-reload-of-no-module-reports-nothing ()
  "A reload whose config names no module loads nothing and reports no span."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root nil)
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should-not zettel-workspace-test-eb--reported))))

(ert-deftest zettel-workspace-test-eb-reload-logs-the-heartbeat-counts ()
  "The assertion's armed/rearmed/failed/unavailable counts are logged."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (setq zettel-workspace-test-eb--heartbeat '(:armed (a b) :rearmed nil :failed nil :unavailable nil))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p
               :info "reload-heartbeat armed=2 rearmed=0 failed=0 unavailable=0")))))

(ert-deftest zettel-workspace-test-eb-reload-failed-timers-are-an-error ()
  "A timer the assertion could not re-arm is an ERROR naming it."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (setq zettel-workspace-test-eb--heartbeat '(:armed nil :rearmed nil :failed (status) :unavailable nil))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p :error "reload-heartbeat-failed keys=(status)")))))

(ert-deftest zettel-workspace-test-eb-reload-failed-timers-tell-the-user ()
  "A timer the assertion could not re-arm is a user-visible message."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (setq zettel-workspace-test-eb--heartbeat '(:armed nil :rearmed nil :failed (status) :unavailable nil))
      ;; Act
      (zettel-workspace--elisp-reload-run root (zettel-workspace-elisp-build-of
                                          (zettel-workspace-elisp-build-entries root '("core"))))
      ;; Assert
      (should (equal zettel-workspace-test-eb--messages
                     '("zettel: elisp reload left required timers unarmed: status"))))))

(ert-deftest zettel-workspace-test-eb-reload-rearmed-timers-are-named-at-info ()
  "A timer the assertion re-armed is an INFO naming it, not an error."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (setq zettel-workspace-test-eb--heartbeat '(:armed nil :rearmed (heartbeat) :failed nil :unavailable nil))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p :info "reload-heartbeat-rearmed keys=(heartbeat)")))))

(ert-deftest zettel-workspace-test-eb-reload-failing-module-is-an-error ()
  "A module whose load signals is logged at ERROR with its error."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (setq zettel-workspace-test-eb--failing-loads '("status"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p :error "reload-module-failed module=status")))))

(ert-deftest zettel-workspace-test-eb-reload-continues-past-a-failing-module ()
  "The modules after a failing one still load, and the assertion still runs."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (setq zettel-workspace-test-eb--failing-loads '("status"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal (list (mapcar #'file-name-base (reverse zettel-workspace-test-eb--loaded))
                           zettel-workspace-test-eb--heartbeat-ran)
                     '(("core" "status" "autosave") t))))))

(ert-deftest zettel-workspace-test-eb-reload-reports-the-failures-together ()
  "Every failed module is reported in one ERROR and one user-visible line."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (setq zettel-workspace-test-eb--failing-loads '("core" "autosave"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p :error "reload-module-failures count=2"))
      (should (member "zettel: elisp reload: 2 module(s) failed to load: core, autosave"
                      zettel-workspace-test-eb--messages)))))

(ert-deftest zettel-workspace-test-eb-reload-absent-module-is-a-failure ()
  "A module config.el names without a file is reported and not loaded."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "ghost") '("ghost"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal (list (mapcar #'file-name-base zettel-workspace-test-eb--loaded)
                           (zettel-workspace-test-eb--logged-p :error "reload-module-absent module=ghost"))
                     (list '("core") t))))))

(ert-deftest zettel-workspace-test-eb-reload-never-loads-a-test-file ()
  "A `test-' module is refused at ERROR and never loaded."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "test-helpers"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal (list (mapcar #'file-name-base zettel-workspace-test-eb--loaded)
                           (zettel-workspace-test-eb--logged-p
                            :error "reload-test-module-refused module=test-helpers"))
                     (list '("core") t))))))

(ert-deftest zettel-workspace-test-eb-reload-unreadable-config-loads-nothing ()
  "A root with no readable config.el is an ERROR and loads nothing."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange: no config.el is written.
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal (list zettel-workspace-test-eb--loaded
                           (zettel-workspace-test-eb--logged-p :error "reload-config-unreadable"))
                     '(nil t))))))

(ert-deftest zettel-workspace-test-eb-reload-config-naming-no-module-is-an-error ()
  "A config.el naming no module is an ERROR, not a silent no-op."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '())
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p :error "reload-config-names-no-module")))))

;;;; ---- The pushed reload: the recorded build ----

(ert-deftest zettel-workspace-test-eb-reload-recomputes-the-recorded-builds ()
  "After the reload the recorded builds are those of the files just loaded."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "any")
      ;; Assert
      (should (equal zettel-workspace--elisp-module-builds
                     (zettel-workspace-elisp-build-entries root '("core" "status")))))))

(ert-deftest zettel-workspace-test-eb-reload-matching-build-is-no-error ()
  "A loaded build equal to the pushed one completes without an ERROR."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((build (zettel-workspace-elisp-build-of
                    (zettel-workspace-elisp-build-entries root '("core" "status")))))
        ;; Act
        (zettel-workspace--elisp-reload-run root build)
        ;; Assert
        (should-not (seq-some (lambda (e) (eq (car e) :error)) zettel-workspace-test-eb--logs))))))

(ert-deftest zettel-workspace-test-eb-reload-build-mismatch-is-an-error ()
  "A loaded build other than the pushed one means the files moved: ERROR."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      ;; Act
      (zettel-workspace--elisp-reload-run root "the-deploy-built-something-else")
      ;; Assert
      (should (zettel-workspace-test-eb--logged-p
               :error "reload-build-mismatch pushed=\"the-deploy-built-something-else\"")))))

;;;; ---- The hard bounce's reload of stale elisp ----

(ert-deftest zettel-workspace-test-eb-reload-if-stale-loads-nothing-when-current ()
  "An Emacs already on ROOT's elisp loads nothing."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((zettel-workspace--frontend-root root)
            (zettel-workspace--elisp-module-builds (zettel-workspace-elisp-build-entries root '("core" "status"))))
        ;; Act
        (let ((outcome (zettel-workspace-elisp-reload-if-stale root)))
          ;; Assert
          (should (and (equal outcome "current") (null zettel-workspace-test-eb--loaded))))))))

(ert-deftest zettel-workspace-test-eb-reload-if-stale-loads-the-set-when-stale ()
  "An Emacs on older elisp hot-loads ROOT's whole module set."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((zettel-workspace--frontend-root root)
            (zettel-workspace--elisp-module-builds '(("core" . "old") ("status" . "old"))))
        ;; Act
        (let ((outcome (zettel-workspace-elisp-reload-if-stale root)))
          ;; Assert
          (should (and (equal outcome "reloaded") (= (length zettel-workspace-test-eb--loaded) 2))))))))

(ert-deftest zettel-workspace-test-eb-reload-if-stale-reports-a-failed-load ()
  "A module that fails to load makes the outcome failed."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (setq zettel-workspace-test-eb--failing-loads '("status"))
      (let ((zettel-workspace--frontend-root root)
            (zettel-workspace--elisp-module-builds '(("core" . "old"))))
        ;; Act
        (let ((outcome (zettel-workspace-elisp-reload-if-stale root)))
          ;; Assert
          (should (equal outcome "failed")))))))

(ert-deftest zettel-workspace-test-eb-reload-if-stale-leaves-another-checkouts-emacs-alone ()
  "An Emacs running another checkout's elisp loads nothing from ROOT."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (let ((zettel-workspace--frontend-root "/elsewhere/zettel/")
            (zettel-workspace--elisp-module-builds '(("core" . "old"))))
        ;; Act
        (let ((outcome (zettel-workspace-elisp-reload-if-stale root)))
          ;; Assert
          (should (and (equal outcome "other-root") (null zettel-workspace-test-eb--loaded))))))))

;; The stale-elisp reload's own code is the replaced build's once the reload
;; ran, so it records that the elisp is stale BEFORE the reload and calls
;; nothing of Zettel's by name after it.

(ert-deftest zettel-workspace-test-eb-reload-if-stale-records-stale-before-the-reload ()
  "The stale record is written before the first module loads."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((zettel-workspace--frontend-root root)
            (zettel-workspace--elisp-module-builds '(("core" . "old") ("status" . "old")))
            (loads-at-record nil))
        (cl-letf* ((emit-info (symbol-function 'zettel-workspace--emit-info))
                   ((symbol-function 'zettel-workspace--emit-info)
                    (lambda (ws site &rest values)
                      (when (string-prefix-p "elisp.elisp-build.reload-if-stale outcome=stale"
                                             (zettel-workspace-log-site-render site values))
                        (push (length zettel-workspace-test-eb--loaded) loads-at-record))
                      (apply emit-info ws site values))))
          ;; Act
          (zettel-workspace-elisp-reload-if-stale root))
        ;; Assert
        (should (equal loads-at-record '(0)))))))

(ert-deftest zettel-workspace-test-eb-reload-if-stale-calls-nothing-by-name-after-the-reload ()
  "A reload that leaves every Zettel function broken still answers reloaded."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((zettel-workspace--frontend-root root)
            (zettel-workspace--elisp-module-builds '(("core" . "old") ("status" . "old")))
            (outcome nil)
            (saved nil))
        (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-run)
                   (lambda (_root _build)
                     (setq saved (zettel-workspace-test-eb--break-zettel))
                     t)))
          (unwind-protect
              ;; Act
              (setq outcome (zettel-workspace-elisp-reload-if-stale root))
            (dolist (entry saved)
              (fset (car entry) (cdr entry)))))
        ;; Assert
        (should (equal outcome "reloaded"))))))

;;;; ---- A reload's changed defaults ----
;;
;; Each case declares its own option: an UNINTERNED symbol for the apply
;; step, which only reads the symbol it is handed, and the one interned
;; `zettel-workspace-test-eb--option' for the snapshot, which walks the obarray.

(defun zettel-workspace-test-eb--option (value default &rest props)
  "Return a fresh uninterned option holding VALUE whose declared default is
DEFAULT.
PROPS are more (PROPERTY VALUE) pairs to put on it, as `saved-value'."
  (let ((symbol (make-symbol "zettel-workspace-test-eb-option")))
    (set-default symbol value)
    (put symbol 'standard-value (list (list 'quote default)))
    (while props
      (put symbol (pop props) (pop props)))
    symbol))

(defun zettel-workspace-test-eb--logged (kind prefix)
  "Return every record of KIND (:log :info :error) whose text starts with PREFIX."
  (seq-filter (lambda (record) (and (eq (car record) kind) (string-prefix-p prefix (cdr record))))
              zettel-workspace-test-eb--logs))

(ert-deftest zettel-workspace-test-eb-defaults-uncustomized-option-takes-the-new-default ()
  "An option still holding the old default, which no one customized, takes the new
one."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717")))
      ;; Act
      (let ((applied (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))))
        ;; Assert
        (should (equal (list applied (default-value option)) (list (list option) "#171717")))))))

(ert-deftest zettel-workspace-test-eb-defaults-new-default-goes-through-the-options-set ()
  "The new default is set through the option's `:set', so its owner repaints."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let* ((set nil)
           (option (zettel-workspace-test-eb--option "#1a1a1a" "#171717"
                                               'custom-set (lambda (symbol value)
                                                             (push value set)
                                                             (set-default symbol value)))))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal set '("#171717"))))))

(ert-deftest zettel-workspace-test-eb-defaults-new-default-is-logged ()
  "A default given is recorded at INFO with the option and both defaults."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717")))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal (zettel-workspace-test-eb--logged :info "elisp.elisp-build.default-applied")
                     '((:info . "elisp.elisp-build.default-applied symbol=zettel-workspace-test-eb-option from=\"#1a1a1a\" to=\"#171717\"")))))))

(ert-deftest zettel-workspace-test-eb-defaults-saved-option-keeps-its-value ()
  "An option with a saved value keeps it through a changed default."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717" 'saved-value '("#1a1a1a"))))
      ;; Act
      (let ((applied (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))))
        ;; Assert
        (should (equal (list applied (default-value option)) '(nil "#1a1a1a")))))))

(ert-deftest zettel-workspace-test-eb-defaults-customized-option-keeps-its-value ()
  "An option customized this session keeps its value through a changed default."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717" 'customized-value '("#1a1a1a"))))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal (default-value option) "#1a1a1a")))))

(ert-deftest zettel-workspace-test-eb-defaults-theme-set-option-keeps-its-value ()
  "An option a theme set keeps its value through a changed default."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717" 'theme-value '((user "#1a1a1a")))))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal (default-value option) "#1a1a1a")))))

(ert-deftest zettel-workspace-test-eb-defaults-customized-option-logs-the-kept-value ()
  "A customized option kept through a changed default is recorded with the reason."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" "#171717" 'customized-value '("#1a1a1a"))))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal (zettel-workspace-test-eb--logged :log "elisp.elisp-build.default-kept")
                     '((:log . "elisp.elisp-build.default-kept symbol=zettel-workspace-test-eb-option reason=customized default=\"#171717\"")))))))

(ert-deftest zettel-workspace-test-eb-defaults-option-set-outside-custom-keeps-its-value ()
  "An option no longer holding the old default (an `add-to-list' in an init file)
keeps its value."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option '(("repo" . ("a.el"))) '(("other")))))
      ;; Act
      (let ((applied (zettel-workspace--elisp-defaults-apply (list (cons option nil)))))
        ;; Assert
        (should (equal (list applied (default-value option)) '(nil (("repo" . ("a.el"))))))))))

(ert-deftest zettel-workspace-test-eb-defaults-option-set-outside-custom-logs-the-kept-value ()
  "An option set outside Custom kept through a changed default is recorded with the
reason."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#222222" "#171717")))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))
      ;; Assert
      (should (equal (zettel-workspace-test-eb--logged :log "elisp.elisp-build.default-kept")
                     '((:log . "elisp.elisp-build.default-kept symbol=zettel-workspace-test-eb-option reason=set-outside-custom value=\"#222222\" default=\"#171717\"")))))))

(ert-deftest zettel-workspace-test-eb-defaults-unchanged-default-is-left-alone ()
  "An option whose default did not change is neither set nor logged, whatever its
value."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let* ((set nil)
           (option (zettel-workspace-test-eb--option "#222222" "#171717"
                                               'custom-set (lambda (_symbol value) (push value set)))))
      ;; Act
      (zettel-workspace--elisp-defaults-apply (list (cons option "#171717")))
      ;; Assert
      (should (equal (list set (default-value option) zettel-workspace-test-eb--logs)
                     '(nil "#222222" nil))))))

(ert-deftest zettel-workspace-test-eb-defaults-unevaluable-default-is-an-error ()
  "A default that does not evaluate is an ERROR, and the option keeps its value."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((option (zettel-workspace-test-eb--option "#1a1a1a" nil)))
      (put option 'standard-value '((error "Broken default")))
      ;; Act
      (let ((applied (zettel-workspace--elisp-defaults-apply (list (cons option "#1a1a1a")))))
        ;; Assert
        (should (equal (list applied (default-value option)) '(nil "#1a1a1a")))
        (should (string-match-p
                 "\\`elisp\\.elisp-build\\.default-unevaluable symbol=zettel-workspace-test-eb-option form=(error \"Broken default\") error=(error \"Broken default\")"
                 (cdar (zettel-workspace-test-eb--logged :error "elisp.elisp-build.default-unevaluable"))))))))

(defcustom zettel-workspace-test-eb--option "old"
  "A Zettel option the snapshot cases change the default of."
  :type 'string
  :group 'zettel-workspace)

(defmacro zettel-workspace-test-eb--with-option (value &rest body)
  "Run BODY with `zettel-workspace-test-eb--option' holding VALUE, its default
\"old\".
Its value and declared default are restored afterwards."
  (declare (indent 1))
  `(let ((standard (get 'zettel-workspace-test-eb--option 'standard-value)))
     (unwind-protect
         (progn
           (put 'zettel-workspace-test-eb--option 'standard-value (list (list 'quote "old")))
           (set-default 'zettel-workspace-test-eb--option ,value)
           ,@body)
       (put 'zettel-workspace-test-eb--option 'standard-value standard)
       (set-default 'zettel-workspace-test-eb--option "old"))))

(defun zettel-workspace-test-eb--declare-default (default)
  "Re-declare `zettel-workspace-test-eb--option''s default as DEFAULT, as a reload
does."
  (put 'zettel-workspace-test-eb--option 'standard-value (list (list 'quote default))))

(ert-deftest zettel-workspace-test-eb-defaults-snapshot-holds-each-options-default ()
  "The snapshot holds every Zettel option with its declared default evaluated."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-option "set by hand"
      ;; Act
      (let ((snapshot (zettel-workspace--elisp-defaults-snapshot)))
        ;; Assert
        (should (equal (assq 'zettel-workspace-test-eb--option snapshot)
                       '(zettel-workspace-test-eb--option . "old")))))))

(ert-deftest zettel-workspace-test-eb-defaults-snapshot-holds-no-other-packages-option ()
  "An option outside Zettel is never in the snapshot."
  (zettel-workspace-test-eb--with-harness
    ;; Act
    (let ((snapshot (zettel-workspace--elisp-defaults-snapshot)))
      ;; Assert
      (should (and (custom-variable-p 'fill-column) (null (assq 'fill-column snapshot)))))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-loads-every-file-in-order ()
  "The runtime's hot load loads each file it is handed, in order, and answers t."
  (zettel-workspace-test-eb--with-harness
    ;; Act
    (let ((answer (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el"))))
      ;; Assert
      (should (equal (list answer (reverse zettel-workspace-test-eb--loaded))
                     '(t ("/m/lisp/a.el" "/m/lisp/b.el")))))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-logs-each-file ()
  "Each file the hot load loads is recorded at INFO."
  (zettel-workspace-test-eb--with-harness
    ;; Act
    (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el"))
    ;; Assert
    (should (equal (reverse (zettel-workspace-test-eb--logged :info "elisp.elisp-build.hot-load"))
                   '((:info . "elisp.elisp-build.hot-load file=\"/m/lisp/a.el\"")
                     (:info . "elisp.elisp-build.hot-load file=\"/m/lisp/b.el\""))))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-applies-a-changed-default ()
  "A default one of the hot-loaded files changed reaches the running editor."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-option "old"
      (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                 (lambda (_file) (zettel-workspace-test-eb--declare-default "new"))))
        ;; Act
        (zettel-workspace-elisp-hot-load '("/m/lisp/a.el"))
        ;; Assert
        (should (equal zettel-workspace-test-eb--option "new"))))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-failure-signals ()
  "A file that fails to load signals out of the hot load, so the verb fails loudly."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace-test-eb--failing-loads '("a"))
    ;; Act + Assert
    (should-error (zettel-workspace-elisp-hot-load '("/m/lisp/a.el")))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-continues-past-a-failing-file ()
  "The files after one that fails to load are still loaded before the hot load
signals."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace-test-eb--failing-loads '("a"))
    ;; Act
    (ignore-errors (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el")))
    ;; Assert
    (should (equal (reverse zettel-workspace-test-eb--loaded) '("/m/lisp/a.el" "/m/lisp/b.el")))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-failure-is-recorded-before-the-signal ()
  "A failing file's records are written before the hot load signals: every file at
INFO, the failure at ERROR."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace-test-eb--failing-loads '("a"))
    (let ((records-at-signal nil))
      ;; Act
      (condition-case nil
          (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el"))
        (error (setq records-at-signal (reverse zettel-workspace-test-eb--logs))))
      ;; Assert
      (should (equal (seq-filter (lambda (record) (string-prefix-p "elisp.elisp-build.hot-load" (cdr record)))
                                 records-at-signal)
                     '((:info . "elisp.elisp-build.hot-load file=\"/m/lisp/a.el\"")
                       (:error . "elisp.elisp-build.hot-load-failed file=\"/m/lisp/a.el\" error=(error \"Boom in a\")")
                       (:info . "elisp.elisp-build.hot-load file=\"/m/lisp/b.el\"")))))))

(ert-deftest zettel-workspace-test-eb-defaults-hot-load-failure-signal-names-the-file ()
  "The hot load's signal names each file that failed and its error's message."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace-test-eb--failing-loads '("a"))
    ;; Act
    (let ((err (should-error (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el")))))
      ;; Assert
      (should (equal (error-message-string err)
                     "zettel: hot load: 1 file(s) failed to load: /m/lisp/a.el: Boom in a")))))

;;;; ---- The shared load loop ----
;;
;; The loop is the replaced build's code, and every load may redefine any
;; Zettel symbol, so from the first load to the last it calls none of
;; them by name.  The breaking load proves it: its first load makes EVERY
;; fbound Zettel symbol signal when called, as a build that changed
;; their kinds or signatures would, and its last load restores them, as the
;; new build's definitions would stand.

(defun zettel-workspace-test-eb--break-zettel ()
  "Make every fbound Zettel symbol signal when called; answer what each held.
Answers ((SYMBOL . DEFINITION) ...) for restoring them."
  (let (saved)
    (mapatoms (lambda (symbol)
                (when (and (fboundp symbol)
                           (string-prefix-p "zettel" (symbol-name symbol)))
                  (push (cons symbol (symbol-function symbol)) saved))))
    (dolist (entry saved)
      (let ((name (car entry)))
        (fset name (lambda (&rest _) (error "%s was called by name between loads" name)))))
    saved))

(defmacro zettel-workspace-test-eb--with-breaking-load (first last &rest body)
  "Run BODY with a load stub breaking zettel at file FIRST and restoring it at
LAST.
Each load is recorded as the harness's stub records it.  The loop's own
code must not reach a broken symbol; whatever happens, BODY's end
restores every symbol still broken."
  (declare (indent 2))
  (let ((saved (make-symbol "saved"))
        (first-file (make-symbol "first-file"))
        (last-file (make-symbol "last-file")))
    `(let ((,saved nil)
           (,first-file ,first)
           (,last-file ,last))
       (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                  (lambda (file)
                    (push file zettel-workspace-test-eb--loaded)
                    (when (equal file ,first-file)
                      (setq ,saved (zettel-workspace-test-eb--break-zettel)))
                    (when (equal file ,last-file)
                      (dolist (entry ,saved) (fset (car entry) (cdr entry)))
                      (setq ,saved nil)))))
         (unwind-protect
             (progn ,@body)
           (dolist (entry ,saved) (fset (car entry) (cdr entry))))))))

(ert-deftest zettel-workspace-test-eb-reload-calls-nothing-by-name-between-loads ()
  "A reload whose first load breaks every zettel function still loads every module
and succeeds."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (let ((build (zettel-workspace-elisp-build-of
                    (zettel-workspace-elisp-build-entries root '("core" "status" "autosave"))))
            (file (lambda (m) (expand-file-name (format "lisp/%s.el" m) root))))
        (zettel-workspace-test-eb--with-breaking-load (funcall file "core") (funcall file "autosave")
          ;; Act
          (let ((answer (zettel-workspace--elisp-reload-run root build)))
            ;; Assert
            (should (equal (list answer (mapcar #'file-name-base (reverse zettel-workspace-test-eb--loaded)))
                           '(t ("core" "status" "autosave"))))))))))

(ert-deftest zettel-workspace-test-eb-reload-records-each-module-after-a-breaking-load ()
  "A reload whose first load breaks every zettel function still records each module
afterwards."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (let ((file (lambda (m) (expand-file-name (format "lisp/%s.el" m) root))))
        (zettel-workspace-test-eb--with-breaking-load (funcall file "core") (funcall file "autosave")
          ;; Act
          (zettel-workspace--elisp-reload-run root "any")
          ;; Assert
          (should (equal (mapcar (lambda (record) (car (split-string (cdr record) " sha256=")))
                                 (reverse (zettel-workspace-test-eb--logged :log "elisp.elisp-build.reload-module-loaded")))
                         '("elisp.elisp-build.reload-module-loaded module=core"
                           "elisp.elisp-build.reload-module-loaded module=status"
                           "elisp.elisp-build.reload-module-loaded module=autosave"))))))))

(ert-deftest zettel-workspace-test-eb-hot-load-calls-nothing-by-name-between-loads ()
  "A hot load whose first load breaks every zettel function still loads every file
and records each."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-breaking-load "/m/lisp/a.el" "/m/lisp/c.el"
      ;; Act
      (let ((answer (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el" "/m/lisp/c.el"))))
        ;; Assert
        (should (equal (list answer
                             (reverse zettel-workspace-test-eb--loaded)
                             (reverse (zettel-workspace-test-eb--logged :info "elisp.elisp-build.hot-load")))
                       '(t ("/m/lisp/a.el" "/m/lisp/b.el" "/m/lisp/c.el")
                           ((:info . "elisp.elisp-build.hot-load file=\"/m/lisp/a.el\"")
                            (:info . "elisp.elisp-build.hot-load file=\"/m/lisp/b.el\"")
                            (:info . "elisp.elisp-build.hot-load file=\"/m/lisp/c.el\"")))))))))

(ert-deftest zettel-workspace-test-eb-reload-failed-module-is-recorded-after-the-loads ()
  "A failed module's ERROR is written once every module has been tried, and the
rest still load."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status" "autosave"))
      (setq zettel-workspace-test-eb--failing-loads '("status"))
      (let ((loads-at-record nil))
        (cl-letf* ((emit-error (symbol-function 'zettel-workspace--emit-error))
                   ((symbol-function 'zettel-workspace--emit-error)
                    (lambda (ws site &rest values)
                      (when (string-prefix-p "elisp.elisp-build.reload-module-failed"
                                             (zettel-workspace-log-site-render site values))
                        (push (length zettel-workspace-test-eb--loaded) loads-at-record))
                      (apply emit-error ws site values))))
          ;; Act
          (zettel-workspace--elisp-reload-run root "any"))
        ;; Assert
        (should (equal loads-at-record '(3)))))))

(defun zettel-workspace-test-eb--shared-loop-stub (plans)
  "Answer a stand-in for the shared loop recording each plan in the cons PLANS.
It answers every item loaded without loading anything."
  (lambda (plan)
    (push plan (car plans))
    (mapcar (lambda (item)
              (list :module (plist-get item :module) :file (plist-get item :file)
                    :sha (plist-get item :sha) :outcome (or (plist-get item :skip) 'loaded)
                    :message nil :error nil))
            plan)))

(ert-deftest zettel-workspace-test-eb-reload-loads-only-through-the-shared-loop ()
  "A reload hands every module to the shared loop and loads nothing itself."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((plans (list nil)))
        (cl-letf (((symbol-function 'zettel-workspace--elisp-load-files)
                   (zettel-workspace-test-eb--shared-loop-stub plans)))
          ;; Act
          (zettel-workspace--elisp-reload-run root "any"))
        ;; Assert
        (should (equal (list (mapcar (lambda (plan) (mapcar (lambda (item) (plist-get item :module)) plan))
                                     (car plans))
                             zettel-workspace-test-eb--loaded)
                       '((("core" "status")) nil)))))))

(ert-deftest zettel-workspace-test-eb-hot-load-loads-only-through-the-shared-loop ()
  "A hot load hands every file to the shared loop and loads nothing itself."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((plans (list nil)))
      (cl-letf (((symbol-function 'zettel-workspace--elisp-load-files)
                 (zettel-workspace-test-eb--shared-loop-stub plans)))
        ;; Act
        (zettel-workspace-elisp-hot-load '("/m/lisp/a.el" "/m/lisp/b.el")))
      ;; Assert
      (should (equal (list (mapcar (lambda (plan) (mapcar (lambda (item) (plist-get item :file)) plan))
                                   (car plans))
                           zettel-workspace-test-eb--loaded)
                     '((("/m/lisp/a.el" "/m/lisp/b.el")) nil))))))

(ert-deftest zettel-workspace-test-eb-load-files-answers-a-skipped-item-unloaded ()
  "An item with a :skip is not loaded and answers its skip as its outcome."
  (zettel-workspace-test-eb--with-harness
    ;; Act
    (let ((outcomes (zettel-workspace--elisp-load-files
                     '((:module "ghost" :file "/m/lisp/ghost.el" :sha nil :skip absent)))))
      ;; Assert
      (should (equal (list outcomes zettel-workspace-test-eb--loaded)
                     '(((:module "ghost" :file "/m/lisp/ghost.el" :sha nil :outcome absent
                         :message nil :error nil))
                       nil))))))

(ert-deftest zettel-workspace-test-eb-load-files-answers-a-failed-loads-message-and-error ()
  "A load that signals answers `failed' with the error's message and its `prin1'
text."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (setq zettel-workspace-test-eb--failing-loads '("a"))
    ;; Act
    (let ((outcomes (zettel-workspace--elisp-load-files '((:module "a" :file "/m/lisp/a.el" :sha "aa")))))
      ;; Assert
      (should (equal outcomes
                     '((:module "a" :file "/m/lisp/a.el" :sha "aa" :outcome failed
                        :message "Boom in a" :error "(error \"Boom in a\")")))))))

;;;; ---- The finish is the loaded build's ----

(defconst zettel-workspace-test-eb--reload-finish-keys
  '(:root :build :outcomes :defaults-snapshot :started :kinds)
  "The keys `zettel-workspace--elisp-reload-finish''s docstring promises.")

(defconst zettel-workspace-test-eb--hot-load-finish-keys
  '(:outcomes :defaults-snapshot :kinds)
  "The keys `zettel-workspace--elisp-hot-load-finish''s docstring promises.")

(defmacro zettel-workspace-test-eb--with-finish-replaced-by-load (finish result &rest body)
  "Run BODY with a load stub that redefines FINISH to record its argument in
RESULT.
RESULT is a variable bound to a cons whose car receives the argument; the
redefined finish answers `new-finish'.  FINISH is restored afterwards."
  (declare (indent 2))
  `(cl-letf (((symbol-function ,finish) (symbol-function ,finish))
             ((symbol-function 'zettel-workspace--elisp-reload-load-file)
              (lambda (file)
                (push file zettel-workspace-test-eb--loaded)
                (fset ,finish (lambda (plist) (setcar ,result plist) 'new-finish)))))
     ,@body))

(defun zettel-workspace-test-eb--missing-keys (plist keys)
  "Return the KEYS PLIST does not hold."
  (seq-remove (lambda (key) (plist-member plist key)) keys))

(ert-deftest zettel-workspace-test-eb-reload-runs-the-loaded-builds-finish ()
  "The finish a reload runs is the one its loads defined, handed one plist of the
documented keys."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (let ((result (list nil)))
        (zettel-workspace-test-eb--with-finish-replaced-by-load 'zettel-workspace--elisp-reload-finish result
          ;; Act
          (let ((answer (zettel-workspace--elisp-reload-run root "b1")))
            ;; Assert
            (should (equal (list answer
                                 (zettel-workspace-test-eb--missing-keys (car result) zettel-workspace-test-eb--reload-finish-keys)
                                 (plist-get (car result) :build)
                                 (mapcar (lambda (o) (plist-get o :module)) (plist-get (car result) :outcomes)))
                           '(new-finish nil "b1" ("core" "status"))))))))))

(ert-deftest zettel-workspace-test-eb-hot-load-runs-the-loaded-builds-finish ()
  "The finish a hot load runs is the one its loads defined, handed one plist of the
documented keys."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((result (list nil)))
      (zettel-workspace-test-eb--with-finish-replaced-by-load 'zettel-workspace--elisp-hot-load-finish result
        ;; Act
        (let ((answer (zettel-workspace-elisp-hot-load '("/m/lisp/a.el"))))
          ;; Assert
          (should (equal (list answer
                               (zettel-workspace-test-eb--missing-keys (car result) zettel-workspace-test-eb--hot-load-finish-keys)
                               (mapcar (lambda (o) (plist-get o :file)) (plist-get (car result) :outcomes)))
                         '(new-finish nil ("/m/lisp/a.el")))))))))

;;;; ---- A symbol whose kind the load changed ----

(defmacro zettel-workspace-test-eb--with-kind-change (before after &rest body)
  "Run BODY with `zettel-workspace-test-eb--shape' defined as BEFORE, each load
defining it as AFTER.
BEFORE and AFTER are definitions for `fset'; the symbol is unbound afterwards."
  (declare (indent 2))
  `(unwind-protect
       (progn
         (fset 'zettel-workspace-test-eb--shape ,before)
         (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                    (lambda (file)
                      (push file zettel-workspace-test-eb--loaded)
                      (fset 'zettel-workspace-test-eb--shape ,after))))
           ,@body))
     (fmakunbound 'zettel-workspace-test-eb--shape)))

(defconst zettel-workspace-test-eb--a-function (lambda () 'function)
  "A definition whose kind is `function'.")

(defconst zettel-workspace-test-eb--a-macro (cons 'macro (lambda () ''macro))
  "A definition whose kind is `macro'.")

(ert-deftest zettel-workspace-test-eb-reload-names-a-function-that-became-a-macro ()
  "A function the reload turned into a macro is named in one ERROR."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (zettel-workspace-test-eb--with-kind-change zettel-workspace-test-eb--a-function zettel-workspace-test-eb--a-macro
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (equal (zettel-workspace-test-eb--logged :error "elisp.elisp-build.reload-kind-changed")
                       '((:error . "elisp.elisp-build.reload-kind-changed count=1 symbols=(zettel-workspace-test-eb--shape)"))))))))

(ert-deftest zettel-workspace-test-eb-reload-names-a-macro-that-became-a-function ()
  "A macro the reload turned into a function is named in one ERROR."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core" "status"))
      (zettel-workspace-test-eb--with-kind-change zettel-workspace-test-eb--a-macro zettel-workspace-test-eb--a-function
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (equal (zettel-workspace-test-eb--logged :error "elisp.elisp-build.reload-kind-changed")
                       '((:error . "elisp.elisp-build.reload-kind-changed count=1 symbols=(zettel-workspace-test-eb--shape)"))))))))

(ert-deftest zettel-workspace-test-eb-reload-with-no-kind-change-records-none ()
  "A reload whose loads redefine a function as a function writes no kind-change
record."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      ;; Arrange
      (zettel-workspace-test-eb--write-root root '("core"))
      (zettel-workspace-test-eb--with-kind-change zettel-workspace-test-eb--a-function (lambda () 'redefined)
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should-not (zettel-workspace-test-eb--logged :error "elisp.elisp-build.reload-kind-changed"))))))

(ert-deftest zettel-workspace-test-eb-hot-load-names-a-kind-change ()
  "A function a hot load turned into a macro is named in one ERROR."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-kind-change zettel-workspace-test-eb--a-function zettel-workspace-test-eb--a-macro
      ;; Act
      (zettel-workspace-elisp-hot-load '("/m/lisp/a.el"))
      ;; Assert
      (should (equal (zettel-workspace-test-eb--logged :error "elisp.elisp-build.reload-kind-changed")
                     '((:error . "elisp.elisp-build.reload-kind-changed count=1 symbols=(zettel-workspace-test-eb--shape)")))))))

(ert-deftest zettel-workspace-test-eb-load-files-uses-the-wrapper-captured-before-the-first-load ()
  "A load that redefines the load wrapper does not change what the loop loads with."
  (zettel-workspace-test-eb--with-harness
    ;; Arrange
    (let ((redefined-calls nil))
      (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                 (lambda (file)
                   (push file zettel-workspace-test-eb--loaded)
                   (fset 'zettel-workspace--elisp-reload-load-file
                         (lambda (other) (push other redefined-calls))))))
        ;; Act
        (zettel-workspace--elisp-load-files '((:file "/m/lisp/a.el") (:file "/m/lisp/b.el"))))
      ;; Assert
      (should (equal (list (reverse zettel-workspace-test-eb--loaded) redefined-calls)
                     '(("/m/lisp/a.el" "/m/lisp/b.el") nil))))))

(ert-deftest zettel-workspace-test-eb-defaults-reload-applies-a-changed-default ()
  "A pushed reload that changes an untouched option's default leaves the option on
the new one."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-option "old"
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core"))
        (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                   (lambda (_file) (zettel-workspace-test-eb--declare-default "new"))))
          ;; Act
          (zettel-workspace--elisp-reload-run root "any")
          ;; Assert
          (should (equal zettel-workspace-test-eb--option "new")))))))

(ert-deftest zettel-workspace-test-eb-defaults-reload-keeps-a-customized-option ()
  "A pushed reload leaves a customized option on its value through a changed
default."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-option "old"
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core"))
        (put 'zettel-workspace-test-eb--option 'customized-value '("old"))
        (unwind-protect
            (cl-letf (((symbol-function 'zettel-workspace--elisp-reload-load-file)
                       (lambda (_file) (zettel-workspace-test-eb--declare-default "new"))))
              ;; Act
              (zettel-workspace--elisp-reload-run root "any")
              ;; Assert
              (should (equal zettel-workspace-test-eb--option "old")))
          (put 'zettel-workspace-test-eb--option 'customized-value nil))))))

;;;; ---- A reload's retired definitions ----
;;
;; A retired definition is a function defined OUTSIDE any load, as the one
;; a reloaded file no longer defines is: `defalias' at run time leaves no
;; `load-history' entry, so `symbol-file' answers nil.  Every case confines
;; the retirement to its own symbols (`zettel-workspace-test-eb--with-retirable').

(defvar zettel-workspace-test-eb--hook nil
  "A hook the retirement cases put their functions on; each case let-binds it.")

(defun zettel-workspace-test-eb--define-orphan (symbol)
  "Define SYMBOL outside any load, so no loaded file defines it."
  (defalias symbol (lambda () 'orphan)))

(defun zettel-workspace-test-eb--timer-pending-p (timer)
  "Return non-nil when TIMER is still in `timer-list'."
  (and (memq timer timer-list) t))

(ert-deftest zettel-workspace-test-eb-retire-unbinds-a-function-no-file-defines ()
  "A Zettel function no loaded file defines is unbound by the retirement."
  (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
    ;; Arrange
    (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
    ;; Act
    (zettel-workspace--elisp-retire-undefined)
    ;; Assert
    (should-not (fboundp 'zettel-workspace-test-eb--orphan))))

(ert-deftest zettel-workspace-test-eb-retire-removes-it-from-a-hook-keeping-the-others ()
  "The retired function leaves every hook holding it; the hook's other functions
stay."
  (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
    ;; Arrange
    (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
    (let ((zettel-workspace-test-eb--hook (list #'ignore 'zettel-workspace-test-eb--orphan #'identity)))
      ;; Act
      (let ((result (zettel-workspace--elisp-retire-undefined)))
        ;; Assert
        (should (equal (list zettel-workspace-test-eb--hook (plist-get result :hooks))
                       '((ignore identity)
                         ((zettel-workspace-test-eb--hook . zettel-workspace-test-eb--orphan)))))))))

(ert-deftest zettel-workspace-test-eb-retire-cancels-a-timer-calling-it-keeping-the-others ()
  "A timer whose function is the retired one is cancelled; another timer stays."
  (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
    ;; Arrange
    (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
    (let ((retired (run-at-time 3600 nil 'zettel-workspace-test-eb--orphan))
          (kept (run-at-time 3600 nil #'ignore)))
      (unwind-protect
          ;; Act
          (let ((result (zettel-workspace--elisp-retire-undefined)))
            ;; Assert
            (should (equal (list (zettel-workspace-test-eb--timer-pending-p retired)
                                 (zettel-workspace-test-eb--timer-pending-p kept)
                                 (plist-get result :timers))
                           '(nil t (zettel-workspace-test-eb--orphan)))))
        (cancel-timer retired)
        (cancel-timer kept)))))

(ert-deftest zettel-workspace-test-eb-retire-keeps-a-function-a-loaded-file-defines ()
  "A Zettel function a loaded file defines stays defined and on its hook."
  (zettel-workspace-test-eb--with-root root
    (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--file-defined)
      ;; Arrange
      (let ((file (expand-file-name "defines.el" root)))
        (zettel-workspace-test-eb--write-bytes
         file ";;; -*- lexical-binding: t; -*-\n(defun zettel-workspace-test-eb--file-defined () 'defined)\n")
        (unwind-protect
            (progn
              (load file nil t t)
              (let ((zettel-workspace-test-eb--hook (list 'zettel-workspace-test-eb--file-defined)))
                ;; Act
                (zettel-workspace--elisp-retire-undefined)
                ;; Assert
                (should (equal (list (fboundp 'zettel-workspace-test-eb--file-defined)
                                     zettel-workspace-test-eb--hook)
                               '(t (zettel-workspace-test-eb--file-defined))))))
          (setq load-history (assoc-delete-all file load-history)))))))

(ert-deftest zettel-workspace-test-eb-retire-keeps-an-unprefixed-function-no-file-defines ()
  "A function outside the Zettel prefix is kept though no loaded file defines it."
  (zettel-workspace-test-eb--with-retirable '(test-eb-unprefixed--orphan)
    ;; Arrange
    (zettel-workspace-test-eb--define-orphan 'test-eb-unprefixed--orphan)
    ;; Act
    (zettel-workspace--elisp-retire-undefined)
    ;; Assert
    (should (fboundp 'test-eb-unprefixed--orphan))))

(ert-deftest zettel-workspace-test-eb-reload-retires-after-a-clean-load ()
  "A reload whose every module loaded retires the leftover and records it at INFO."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core" "status"))
        (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (equal (list (fboundp 'zettel-workspace-test-eb--orphan)
                             (zettel-workspace-test-eb--logged :info "elisp.elisp-build.retired"))
                       '(nil ((:info . "elisp.elisp-build.retired count=1 functions=(zettel-workspace-test-eb--orphan) hooks=nil timers=nil")))))))))

(ert-deftest zettel-workspace-test-eb-reload-with-a-failed-module-retires-nothing ()
  "A reload in which a module failed to load leaves the leftover defined."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core" "status"))
        (setq zettel-workspace-test-eb--failing-loads '("status"))
        (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (fboundp 'zettel-workspace-test-eb--orphan))))))

(ert-deftest zettel-workspace-test-eb-reload-with-a-failed-module-records-the-skip ()
  "A reload in which a module failed to load records at INFO that it retired
nothing, and why."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-retirable '(zettel-workspace-test-eb--orphan)
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core" "status"))
        (setq zettel-workspace-test-eb--failing-loads '("status"))
        (zettel-workspace-test-eb--define-orphan 'zettel-workspace-test-eb--orphan)
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (equal (list (zettel-workspace-test-eb--logged :info "elisp.elisp-build.retire")
                             (zettel-workspace-test-eb--logged :log "elisp.elisp-build.retire"))
                       '(((:info . "elisp.elisp-build.retire-skipped failed=1 reason=a module failed to load, so its functions may still be needed"))
                         nil)))))))

(ert-deftest zettel-workspace-test-eb-reload-with-nothing-to-retire-records-the-quiet-outcome ()
  "A clean reload that finds nothing to retire records so at the debug rung, not at
INFO."
  (zettel-workspace-test-eb--with-harness
    (zettel-workspace-test-eb--with-root root
      (zettel-workspace-test-eb--with-retirable nil
        ;; Arrange
        (zettel-workspace-test-eb--write-root root '("core"))
        ;; Act
        (zettel-workspace--elisp-reload-run root "any")
        ;; Assert
        (should (equal (list (zettel-workspace-test-eb--logged :log "elisp.elisp-build.retire")
                             (zettel-workspace-test-eb--logged :info "elisp.elisp-build.retire"))
                       '(((:log . "elisp.elisp-build.retired-none reason=every Zettel function is defined by a loaded file"))
                         nil)))))))

(provide 'test-elisp-build)

;;; test-elisp-build.el ends here
