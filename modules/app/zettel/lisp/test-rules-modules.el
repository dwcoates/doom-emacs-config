;;; test-rules-modules.el --- Rule tests: module-wide structure -*- lexical-binding: t; -*-

;;; Commentary:

;; Module-wide structural rules: what config.el and doctor.el load and in what
;; order, the one async runner, executable lookup, vocabulary reader, clock,
;; plural, serializer and keymap shapes, and every required timer's owner.
;;
;; A rule test reads the module's elisp sources as data and holds them to a
;; structural rule.  Rule tests are no one module's tests, so they live by
;; rule area in `test-rules-*.el', the `ert-rules' suite the merge gate
;; runs first (lisp/AGENTS.md, "Rule tests").

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- config.el ----

(ert-deftest zettel-workspace-config-test-load-resets-the-record ()
  "Every load of config.el starts the record over, like its load errors.
Read from the source rather than by re-loading config.el here: a real load
re-loads every module, which this suite has no business doing again.  The
reset must be a top-level `setq' that precedes the first module load."
  ;; Arrange
  (let ((forms (with-temp-buffer
                 (insert-file-contents
                  (expand-file-name "config.el" zettel-workspace-test--module-root))
                 (let (acc)
                   (condition-case nil
                       (while t (push (read (current-buffer)) acc))
                     (end-of-file nil))
                   (nreverse acc)))))
    ;; Act
    (let ((reset (cl-position '(setq zettel-workspace--elisp-module-builds nil) forms
                              :test #'equal))
          (first-load (cl-position-if
                       (lambda (form) (eq (car-safe form) 'zettel-workspace--load-module))
                       forms)))
      ;; Assert
      (should (and reset first-load (< reset first-load))))))

(defun zettel-workspace-config-test--top-level-forms ()
  "Every top-level form of config.el, in order."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "config.el" zettel-workspace-test--module-root))
    (let (acc)
      (condition-case nil
          (while t (push (read (current-buffer)) acc))
        (end-of-file nil))
      (nreverse acc))))

(ert-deftest zettel-workspace-config-test-every-load-in-config-names-its-source-with-no-suffix-search ()
  "Every `load' form in config.el names a `.el' file and passes NOSUFFIX.
The loader macro and the hand load of log-site.el both load a module
source; a `load' of a bare name would prefer a stray `.elc' beside it."
  ;; Arrange
  (let ((loads nil))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "config.el" zettel-workspace-test--module-root))
      (goto-char (point-min))
      (while (re-search-forward "([[:space:]]*load[[:space:]]" nil t)
        (let ((start (match-beginning 0)))
          (goto-char start)
          (push (read (current-buffer)) loads))))
    ;; Act
    (let ((bare (seq-remove
                 (lambda (form)
                   (and (>= (length form) 5)
                        (eq (nth 4 form) t)
                        (let ((file (nth 1 form)))
                          (or (and (consp file) (memq (car file) '(zettel-workspace--elisp-module-file)))
                              (and (consp file) (eq (car file) 'expand-file-name)
                                   (stringp (nth 1 file))
                                   (string-suffix-p ".el" (nth 1 file)))))))
                 loads)))
      ;; Assert
      (should (= (length loads) 2))
      (should-not bare))))

(ert-deftest zettel-workspace-config-test-lifecycle-is-registered-before-load-errors-signal ()
  "config.el registers the lifecycle hooks BEFORE it reports the load errors.
Regression, 2026-10-25: the report signalled first, and a cosmetic module
failing its load left Emacs with no daemon at all.  Read from the source:
a real load of config.el re-loads every module."
  ;; Arrange
  (let ((forms (zettel-workspace-config-test--top-level-forms)))
    ;; Act
    (let ((register (cl-position '(zettel-workspace--register-lifecycle-hooks noninteractive)
                                 forms :test #'equal))
          (report (cl-position-if
                   (lambda (form)
                     (and (eq (car-safe form) 'if)
                          (equal (nth 1 form) 'zettel-workspace--load-errors)))
                   forms))
          (last-load (cl-position-if
                      (lambda (form) (eq (car-safe form) 'zettel-workspace--load-module))
                      forms :from-end t)))
      ;; Assert
      (should (and register report last-load (< last-load register report))))))

(ert-deftest zettel-workspace-config-test-loads-verbs ()
  "verbs.el is in the load list: without it every workspace verb is unbound."
  (should (string-match-p "(zettel-workspace--load-module \"verbs\")"
                          (with-temp-buffer
                            (insert-file-contents
                             (expand-file-name "config.el"
                                               zettel-workspace-test--module-root))
                            (buffer-string)))))

(ert-deftest zettel-workspace-config-test-loads-no-deleted-module ()
  "config.el names no module this branch deleted.
A load of a missing module file is a load ERROR, which fails the whole
module, so this is the cheapest place to catch a stale load line."
  (let ((text (with-temp-buffer
                (insert-file-contents
                 (expand-file-name "config.el" zettel-workspace-test--module-root))
                (buffer-string))))
    (dolist (name '("merge-handlers" "workspace-create-client"))
      (should-not (string-match-p (format "(zettel-workspace--load-module \"%s\")" name)
                                  text)))))

(ert-deftest zettel-workspace-config-test-doctor-aggregates-the-requirements-provider ()
  "The aggregation names the requirements provider, so doom doctor runs it."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "doctor.el" zettel-workspace-test--module-root))
    (should (search-forward "zettel-workspace--doctor-requirements-issues\n" nil t))))

(ert-deftest zettel-workspace-config-test-doctor-aggregates-the-spotlight-provider ()
  "The aggregation names the Spotlight provider, so doom doctor runs it."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "doctor.el" zettel-workspace-test--module-root))
    (should (search-forward "zettel-workspace--doctor-spotlight-issues\n" nil t))))

;;;; ---- core.el ----

(defconst zettel-workspace-test-core--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory this suite and the sources it reads live in.")

(ert-deftest zettel-workspace-test-write-file-atomically-is-the-shared-write-path ()
  "Every atomic writer goes through the shared helper, never a hand-rolled rename."
  ;; Arrange.
  (let ((sources (mapcar (lambda (name)
                           (with-temp-buffer
                             (insert-file-contents
                              (expand-file-name name zettel-workspace-test-core--lisp-dir))
                             (buffer-string)))
                         '("history.el" "held-ingress.el" "clipboard-image.el"))))
    ;; Assert.
    (dolist (source sources)
      (should (string-match-p "(zettel-workspace--write-file-atomically" source))
      (should-not (string-match-p "(rename-file" source)))))

(ert-deftest zettel-workspace-test-async-command-is-the-only-async-start-process ()
  "Only the async runners call `start-process', so a new spawn reuses them."
  ;; Arrange
  (let ((offenders nil))
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        ;; Act
        (while (re-search-forward "#'start-process" nil t)
          (let ((defun-name (save-excursion
                              (beginning-of-defun)
                              (and (looking-at "(defun \\(\\_<.+?\\_>\\)")
                                   (match-string 1)))))
            (unless (member defun-name '("zettel-workspace--async-command"
                                         "zettel-workspace--async-git"))
              (push (cons (file-name-nondirectory file) defun-name) offenders))))))
    ;; Assert
    (should (equal offenders nil))))

(ert-deftest zettel-workspace-test-async-command-is-the-only-stdin-feed ()
  "Only `zettel-workspace--async-command' closes a program's stdin, so a fed spawn
reuses it."
  ;; Arrange
  (let ((offenders nil))
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        ;; Act
        (while (re-search-forward "(process-send-eof\\_>" nil t)
          (let ((defun-name (save-excursion
                              (beginning-of-defun)
                              (and (looking-at "(defun \\(\\_<.+?\\_>\\)")
                                   (match-string 1)))))
            (unless (equal defun-name "zettel-workspace--async-command")
              (push (cons (file-name-nondirectory file) defun-name) offenders))))))
    ;; Assert
    (should (equal offenders nil))))

(ert-deftest zettel-workspace-test-every-required-timer-key-names-a-loadable-owner ()
  "A required key whose owner file does not exist can never be satisfied.
`:readiness-poll' and `:workspace-status-export' outlived readiness.el
and workspace-status-export.el, so every cold start warned
`outcome=unavailable reason=owner-not-loaded' twice, a second after the
module loaded, about jobs nothing owns any more."
  ;; Arrange: the arm functions the production sources actually define.
  (let ((defined nil))
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^(defun \\([^ \t\n()]+\\)" nil t)
          (push (intern (match-string 1)) defined))))
    ;; Act / Assert: every required key's owner is one of them.  Read off
    ;; the SOURCES, never `fboundp', because the suite's own process has
    ;; loaded files a cold start would not have reached yet.
    (dolist (entry zettel-workspace--required-timer-keys)
      (should (memq (cdr entry) defined)))))

(defun zettel-workspace-test-modules--config-order ()
  "Every module config.el loads, in its load order."
  (zettel-workspace--elisp-config-modules
   (expand-file-name "config.el" zettel-workspace-test--module-root)))

(defun zettel-workspace-test-modules--defining-module (variable sources)
  "The module of SOURCES whose top-level `defvar' or `defconst' binds VARIABLE.
A forward `(defvar VARIABLE)' with no value binds nothing, so it does not
count.  SOURCES is `zettel-workspace-test--module-sources'."
  (cl-some (lambda (file)
             (and (cl-some (lambda (form)
                             (and (memq (car-safe form) '(defvar defconst))
                                  (eq (cadr form) variable)
                                  (cddr form)))
                           (zettel-workspace-test--file-forms file))
                  (file-name-base file)))
           sources))

(defun zettel-workspace-test-modules--load-time-readers ()
  "The modules that run zettel code as they load once the system is up.
A top-level `zettel-workspace--ws-after-system-load' form runs its thunk at once
when persp-mode is already loaded, which is every reload."
  (cl-remove-if-not
   (lambda (file)
     (cl-some (lambda (form) (eq (car-safe form) 'zettel-workspace--ws-after-system-load))
              (zettel-workspace-test--file-forms file)))
   (zettel-workspace-test--module-sources)))

(ert-deftest zettel-workspace-test-modules-load-time-readers-forward-declare-only-earlier-modules ()
  "A module that runs code as it loads forward-declares only earlier modules'
variables.
A forward `(defvar X)' declares X without binding it, so code the module
runs at its own load that reads X signals void-variable unless the module
that binds X loaded first.  On 2026-12-15 status.el's tab bar installer
read `zettel-workspace-fullscreen-mode', then bound by sidebar-view.el 28
modules later, and the reload of status.el failed."
  ;; Arrange
  (let* ((order (zettel-workspace-test-modules--config-order))
         (sources (zettel-workspace-test--module-sources))
         (readers (zettel-workspace-test-modules--load-time-readers))
         (late nil))
    (should readers)
    ;; Act
    (dolist (file readers)
      (let ((module (file-name-base file)))
        (dolist (form (zettel-workspace-test--file-forms file))
          (when (and (eq (car-safe form) 'defvar) (null (cddr form)))
            (let ((owner (zettel-workspace-test-modules--defining-module (cadr form) sources)))
              (when (and owner
                         (> (cl-position owner order :test #'equal)
                            (cl-position module order :test #'equal)))
                (push (list module (cadr form) owner) late)))))))
    ;; Assert
    (should (equal late nil))))

(ert-deftest zettel-workspace-test-modules-load-time-reader-rule-catches-a-late-owner ()
  "The rule's owner lookup sees a valued `defvar' and skips a forward one."
  ;; Arrange
  (let ((dir (make-temp-file "zettel-workspace-rules-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "early.el" dir)
            (insert "(defvar zettel-workspace-rules-test-x)\n"))
          (with-temp-file (expand-file-name "late.el" dir)
            (insert "(defvar zettel-workspace-rules-test-x nil \"doc\")\n"))
          ;; Act / Assert
          (should (equal "late"
                         (zettel-workspace-test-modules--defining-module
                          'zettel-workspace-rules-test-x
                          (list (expand-file-name "early.el" dir)
                                (expand-file-name "late.el" dir)))))
          (should-not (zettel-workspace-test-modules--defining-module
                       'zettel-workspace-rules-test-y
                       (list (expand-file-name "early.el" dir)))))
      (delete-directory dir t))))

(ert-deftest zettel-workspace-test-modules-status-binds-fullscreen-mode ()
  "status.el binds `zettel-workspace-fullscreen-mode' itself, off by default.
Its tab bar installer reads the variable as status.el loads, before
sidebar-view.el, so a definition there is void at that read."
  (should (cl-some (lambda (form)
                     (and (eq (car-safe form) 'defvar)
                          (eq (cadr form) 'zettel-workspace-fullscreen-mode)
                          (cddr form)
                          (null (nth 2 form))))
                   (zettel-workspace-test--file-forms
                    (expand-file-name "status.el" zettel-workspace-test--module-dir)))))

(defun zettel-workspace-test-core--defvar-keymaps-built-inline ()
  "Return (FILE . VAR) for each top-level keymap `defvar' in lisp/ built inline.
A `-map' `defvar' whose initializer is anything but `(make-sparse-keymap)'
builds its bindings once per Emacs, so a reload never updates it."
  (let (found)
    (dolist (file (zettel-workspace-test--module-sources))
      (dolist (form (zettel-workspace-test--file-forms file))
        (when (and (eq (car-safe form) 'defvar)
                   (string-suffix-p "-map" (symbol-name (cadr form)))
                   (cddr form)
                   (not (equal (nth 2 form) '(make-sparse-keymap))))
          (push (cons (file-name-nondirectory file) (cadr form)) found))))
    found))

(ert-deftest zettel-workspace-test-refill-keymap-every-module-keymap-starts-empty ()
  "Every module keymap `defvar' starts empty and is filled by a reloadable form.
Shared shape with `zettel-workspace-refill-keymap': a keymap built inside its
`defvar' silently keeps the first load's bindings across every reload."
  (should-not (zettel-workspace-test-core--defvar-keymaps-built-inline)))

(ert-deftest zettel-workspace-test-core-every-registered-boundary-is-defined ()
  "Every external-boundary registry entry names a function some source defines.
A stale entry guards nothing and hides that the wrapper it named is gone."
  ;; Arrange
  (let ((sources (append (zettel-workspace-test--production-lisp-files)
                         (list (expand-file-name "../config.el" zettel-workspace-test--module-dir))))
        (defined nil))
    (dolist (file sources)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (re-search-forward "^(defun \\([^ \n]+\\) " nil t)
          (push (intern (match-string 1)) defined))))
    ;; Act
    (let ((stale (seq-remove (lambda (name) (memq name defined))
                             zettel-workspace--external-boundary-functions)))
      ;; Assert
      (should (equal stale nil)))))

(ert-deftest zettel-workspace-test-core-no-module-looks-up-path-itself ()
  "Only core.el's wrapper calls `executable-find'; every module calls the wrapper.
A module with a PATH lookup of its own is a boundary the harness cannot guard."
  ;; Arrange
  (let ((offenders nil))
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (unless (equal (file-name-nondirectory file) "core.el")
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          ;; Act
          (when (re-search-forward "(executable-find " nil t)
            (push (file-name-nondirectory file) offenders)))))
    ;; Assert
    (should (equal offenders nil))))

(ert-deftest zettel-workspace-test-core-every-vocab-file-is-read-through-the-reader ()
  "No source outside core.el resolves a proto/vocab path by hand."
  ;; Arrange
  (let* ((dir (file-name-directory (symbol-file 'zettel-workspace-vocab-read)))
         (sources (seq-remove (lambda (f) (string-prefix-p "test-" (file-name-nondirectory f)))
                              (directory-files dir t "\\.el\\'"))))
    ;; Act
    (let ((hand-rolled
           (seq-filter (lambda (f)
                         (and (not (equal (file-name-nondirectory f) "core.el"))
                              (with-temp-buffer
                                (insert-file-contents f)
                                (re-search-forward "\"\\.\\./proto/vocab/" nil t))))
                       sources)))
      ;; Assert
      (should-not hand-rolled))))

(ert-deftest zettel-workspace-test-core-no-source-hand-rolls-the-plural ()
  "No source file spells the singular-or-s rule itself: every count's noun
goes through `zettel-workspace-plural-noun'."
  ;; Arrange.
  (let* ((dir zettel-workspace-test-core--lisp-dir)
         (sources (seq-remove (lambda (f) (string-prefix-p "test-" (file-name-nondirectory f)))
                              (directory-files dir t "\\.el\\'")))
         (hand-rolled (rx " 1) \"\" \"s\")")))
    ;; Act.
    (let ((offenders (seq-filter (lambda (f)
                                   (with-temp-buffer
                                     (insert-file-contents f)
                                     (re-search-forward hand-rolled nil t)))
                                 sources)))
      ;; Assert.
      (should (null (mapcar #'file-name-nondirectory offenders))))))

(ert-deftest zettel-workspace-test-core-every-unasked-kill-goes-through-the-shared-helper ()
  "No source but core.el binds the kill query list away itself: every kill
zettel means to make goes through `zettel-workspace--kill-buffer-unasked'."
  ;; Arrange.
  (let* ((dir zettel-workspace-test-core--lisp-dir)
         (sources (seq-remove (lambda (f)
                                (let ((name (file-name-nondirectory f)))
                                  (or (string-prefix-p "test-" name) (equal name "core.el"))))
                              (directory-files dir t "\\.el\\'")))
         (hand-rolled (rx "(kill-buffer-query-functions nil)")))
    ;; Act.
    (let ((offenders (seq-filter (lambda (f)
                                   (with-temp-buffer
                                     (insert-file-contents f)
                                     (re-search-forward hand-rolled nil t)))
                                 sources)))
      ;; Assert.
      (should (null (mapcar #'file-name-nondirectory offenders)))
      (dolist (name '("frontend.el" "worktree.el" "panels.el"))
        (with-temp-buffer
          (insert-file-contents (expand-file-name name dir))
          (should (search-forward "(zettel-workspace--kill-buffer-unasked" nil t)))))))

(ert-deftest zettel-workspace-test-core-display-width-is-the-tab-bars-measure ()
  "The tab bar's packer measures its entries through
`zettel-workspace-display-width'."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "status.el" zettel-workspace-test-core--lisp-dir))
    (goto-char (point-min))
    (emacs-lisp-mode)
    (should (search-forward "(defun zettel-workspace--tabline-entry-width (entry)" nil t))
    (goto-char (match-beginning 0))
    (should (search-forward "(zettel-workspace-display-width entry)"
                            (save-excursion (forward-sexp 1) (point)) t))))

(ert-deftest zettel-workspace-test-core-annotation-column-callers-share-the-measure ()
  "Every completion list aligning a column past its names measures it through
the helper, never a hand-rolled widest-name measure."
  (dolist (file '("commands.el" "workspace-completion.el"))
    (with-temp-buffer
      (insert-file-contents (expand-file-name file zettel-workspace-test-core--lisp-dir))
      (should (search-forward "(zettel-workspace-annotation-column " nil t))
      (goto-char (point-min))
      (should-not (re-search-forward "(apply #'max 0 (mapcar (lambda ([a-z]+) (string-width" nil t)))))

(ert-deftest zettel-workspace-test-core-no-source-wraps-the-wall-clock-by-hand ()
  "No source but core.el defines a function whose body is `(float-time)'.
A measurement reads its clock through `zettel-workspace--now', so a test steps
every measurement's clock the same way."
  (let (offenders)
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (unless (equal (file-name-nondirectory file) "core.el")
        (with-temp-buffer
          (insert-file-contents file)
          (when (re-search-forward "(defun [^ ]+ ()\n\\(?:  \".*\n\\(?:.*\n\\)*?\\)?  (float-time))" nil t)
            (push (file-name-nondirectory file) offenders)))))
    (should-not offenders)))

(ert-deftest zettel-workspace-test-core-every-unix-ms-instant-reads-the-one-helper ()
  "No source but core.el converts the wall clock to milliseconds by hand.
Every instant Emacs stamps or compares in Unix milliseconds goes through
`zettel-workspace--now-unix-ms', so none can drift from the clock the daemon and
the page read."
  (let (offenders)
    (dolist (file (zettel-workspace-test--production-lisp-files))
      (unless (equal (file-name-nondirectory file) "core.el")
        (with-temp-buffer
          (insert-file-contents file)
          (when (re-search-forward "(\\* 1000 (float-time))" nil t)
            (push (file-name-nondirectory file) offenders)))))
    (should-not offenders)))

(ert-deftest zettel-workspace-test-core-every-serialized-report-goes-through-the-serializer ()
  "The focus report and the composer's entries report run through
`zettel-workspace-serial-send'."
  (let ((dir (file-name-directory (symbol-file 'zettel-workspace-serial-send 'defun))))
    (dolist (file '("notifications.el" "prompt-entries.el"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name file dir))
        (should (save-excursion (search-forward "(zettel-workspace-serial-send" nil t)))
        (should-not (re-search-forward "in-flight nil$" nil t))))))

(ert-deftest zettel-workspace-test-core-ivy-tuned-reads-share-the-helper ()
  "Every read that tunes an ivy alist goes through the one helper.
A hand-rolled `let' of an ivy alist around a read would drift from it."
  (let ((dir (file-name-directory (symbol-file 'zettel-workspace--completing-read-under-ivy 'defun))))
    (dolist (file '("commands.el" "input.el"))
      (with-temp-buffer
        (insert-file-contents (expand-file-name file dir))
        (should (save-excursion (search-forward "(zettel-workspace--completing-read-under-ivy" nil t)))
        (should-not (re-search-forward "(let\\*? ((ivy-[a-z-]+-alist" nil t))))))

;;;; ---- webhost.el ----

(ert-deftest zettel-workspace-test-webhost-ws-of-is-the-one-id-lookup ()
  "Every id-to-workspace lookup in webhost.el goes through
`zettel-workspace--webhost-ws-of'."
  ;; Arrange
  (let ((source (with-temp-buffer
                  (insert-file-contents (expand-file-name "webhost.el" zettel-workspace-test-core--lisp-dir))
                  (buffer-string)))
        (hits 0)
        (start 0))
    ;; Act
    (while (string-match "(zettel-workspace--ws-by-ref-id " source start)
      (setq hits (1+ hits) start (match-end 0)))
    ;; Assert: the helper's own call is the one.
    (should (= hits 1))))

(ert-deftest zettel-workspace-test-webhost-current-view-is-the-one-replacement-else-view-lookup ()
  "No source in webhost.el reads a page's replacement-else-view by hand: each calls
`zettel-workspace--webhost-current-view'."
  ;; Arrange
  (with-temp-buffer
    (insert-file-contents (expand-file-name "webhost.el" zettel-workspace-test-core--lisp-dir))
    ;; Act / Assert: the helper's own body is the one.
    (should (= 1 (how-many "(or (gethash id zettel-workspace--webhost-incoming)[[:space:]]*(gethash id zettel-workspace--webhost-views)"
                           (point-min) (point-max))))))

(ert-deftest zettel-workspace-verbs-ref-labels-is-the-one-join-of-ref-labels ()
  "No sentence in verbs.el joins ref labels by hand: they read through
`zettel-workspace-verbs--ref-labels'."
  ;; Arrange
  (with-temp-buffer
    (insert-file-contents (expand-file-name "verbs.el" zettel-workspace-test-core--lisp-dir))
    ;; Act / Assert: the helper's own body is the one.
    (should (= (how-many (regexp-quote "mapconcat #'zettel-workspace-verbs--ref-label") (point-min) (point-max)) 1))))

(ert-deftest zettel-workspace-test-every-relayed-prompt-opens-through-the-helper ()
  "Every daemon-relayed prompt opens through
`zettel-workspace--open-requested-prompt'.
A handler that hand-rolls its timer and hold would drift from the shared one."
  (dolist (spec '(("threads.el" . "zettel-workspace-thread-requested")
                  ("verbs.el" . "zettel-workspace-verbs-add-repository-requested")))
    (with-temp-buffer
      ;; Arrange
      (insert-file-contents (expand-file-name (car spec) zettel-workspace-test--module-dir))
      (emacs-lisp-mode)
      (goto-char (point-min))
      (re-search-forward (concat "^(defun " (regexp-quote (cdr spec)) " "))
      (beginning-of-defun)
      ;; Act
      (let ((body (buffer-substring (point) (progn (end-of-defun) (point)))))
        ;; Assert
        (should (string-match-p "(zettel-workspace--open-requested-prompt" body))
        (should-not (string-match-p "(run-at-time" body))))))

;;; test-rules-modules.el ends here
