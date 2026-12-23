;;; test-splash.el --- ERT tests for Zettel splash.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-splash.el -f ert-run-tests-batch-and-exit
;;
;; splash.el dresses Doom's dashboard as LEARN.  These tests pin the
;; banner and how it is drawn, the shortcuts, the mode name with and
;; without a release, and what installing sets and redraws.  Doom's
;; dashboard module is absent under `emacs -Q', so its two helpers are
;; stubbed at this boundary.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(defvar +doom-dashboard-name)
(defvar +doom-dashboard--width)
(defvar +doom-dashboard-ascii-banner-fn)
(defvar +doom-dashboard-menu-sections)
(defvar +doom-dashboard-mode-hook)
(defvar +doom-dashboard-functions)

(defconst zettel-workspace-test-splash--doom-widgets
  '(doom-dashboard-widget-banner doom-dashboard-widget-shortmenu
    doom-dashboard-widget-loaded doom-dashboard-widget-footer)
  "Doom's own dashboard widgets, in its order.")
(defvar doom-version)

(defmacro zettel-workspace-test-splash--with-dashboard (name &rest body)
  "Run BODY with Doom's dashboard named NAME, its helpers stubbed.
Redraws are recorded in `reloads'; centering pads to the width as Doom's does."
  (declare (indent 1))
  `(let ((+doom-dashboard-name ,name)
         (+doom-dashboard--width 80)
         (+doom-dashboard-ascii-banner-fn nil)
         (+doom-dashboard-menu-sections nil)
         (+doom-dashboard-functions zettel-workspace-test-splash--doom-widgets)
         (+doom-dashboard-mode-hook nil)
         (zettel-workspace-roster-update-functions nil)
         (doom-version "2.1.0")
         (reloads nil))
     (cl-letf (((symbol-function '+doom-dashboard--center)
                (lambda (len s) (concat (make-string (ceiling (max 0 (- len (length s))) 2) ?\s) s)))
               ((symbol-function '+doom-dashboard-reload)
                (lambda (&optional force) (push force reloads))))
       ,@body)))

;;;; ---- The banner ----

(ert-deftest zettel-workspace-test-splash-banner-width-is-its-longest-line ()
  "The banner's width is the length of its longest line."
  (should (= (zettel-workspace-splash-banner-width)
             (apply #'max (mapcar #'length zettel-workspace-splash-banner)))))

(ert-deftest zettel-workspace-test-splash-banner-names-emacs-beneath ()
  "The banner keeps Doom's E M A C S line under the letters."
  (should (seq-some (lambda (line) (string-search "E M A C S" line)) zettel-workspace-splash-banner)))

(ert-deftest zettel-workspace-test-splash-draw-banner-centers-one-block ()
  "Every line is padded to the banner's width, then centered on the dashboard's."
  (zettel-workspace-test-splash--with-dashboard "*doom*"
    (let* ((+doom-dashboard--width (+ 10 (zettel-workspace-splash-banner-width)))
           (lines (with-temp-buffer
                    (zettel-workspace-splash-draw-banner)
                    (split-string (buffer-string) "\n" t))))
      (should (= (length lines) (length zettel-workspace-splash-banner)))
      (should (cl-every (lambda (line) (= (length line) (+ 5 (zettel-workspace-splash-banner-width)))) lines))
      (should (equal (string-trim (car lines)) (string-trim (car zettel-workspace-splash-banner)))))))

(ert-deftest zettel-workspace-test-splash-draw-banner-wears-the-banner-face ()
  "The drawn banner wears Doom's banner face."
  (zettel-workspace-test-splash--with-dashboard "*doom*"
    (with-temp-buffer
      (zettel-workspace-splash-draw-banner)
      (should (eq (get-text-property 1 'face) 'doom-dashboard-banner)))))

;;;; ---- The shortcuts ----

(ert-deftest zettel-workspace-test-splash-menu-sections-in-order ()
  "The shortcuts are the five Zettel ones, Add a project first."
  (should (equal (mapcar #'car zettel-workspace-splash-menu-sections)
                 '("Add a project" "New project workspace" "Open workspace"
                   "Re-open a finished workspace" "Help"))))

(ert-deftest zettel-workspace-test-splash-menu-actions-are-commands ()
  "Every shortcut runs an interactive command, the one its label names."
  (should (equal (mapcar (lambda (section) (plist-get (cdr section) :action))
                         zettel-workspace-splash-menu-sections)
                 '(zettel-workspace-add-project-workspace zettel-workspace-create-workspace-in-repository
                   zettel-workspace-switch-to-project zettel-workspace-open-workspace zettel-workspace-input-help)))
  (dolist (section zettel-workspace-splash-menu-sections)
    (should (commandp (plist-get (cdr section) :action)))))

;;;; ---- The Settings button ----

(ert-deftest zettel-workspace-test-splash-settings-widget-is-a-centered-button ()
  "The Settings widget is one button, centered on the dashboard's width."
  (zettel-workspace-test-splash--with-dashboard "*doom*"
    (with-temp-buffer
      (zettel-workspace-splash-widget-settings)
      (should (equal (buffer-string)
                     (concat (make-string (ceiling (- 80 (length "  Settings  ")) 2) ?\s)
                             "  Settings  \n")))
      (should (button-at (- (point-max) 4))))))

(ert-deftest zettel-workspace-test-splash-settings-widget-opens-settings ()
  "Pushing the splash's Settings button opens the Settings page."
  (let (opened)
    (zettel-workspace-test-splash--with-dashboard "*doom*"
      (cl-letf (((symbol-function 'zettel-workspace-settings) (lambda () (push t opened))))
        (with-temp-buffer
          (zettel-workspace-splash-widget-settings)
          (push-button (- (point-max) 4)))))
    (should opened)))

(ert-deftest zettel-workspace-test-splash-with-settings-goes-right-after-the-banner ()
  "The Settings widget is placed right after Doom's banner widget."
  (should (equal (zettel-workspace-splash--with-settings zettel-workspace-test-splash--doom-widgets)
                 '(doom-dashboard-widget-banner zettel-workspace-splash-widget-settings
                   doom-dashboard-widget-shortmenu doom-dashboard-widget-loaded
                   doom-dashboard-widget-footer))))

(ert-deftest zettel-workspace-test-splash-with-settings-adds-it-once ()
  "A second install, as a reload makes, does not add the widget again."
  (let ((once (zettel-workspace-splash--with-settings zettel-workspace-test-splash--doom-widgets)))
    (should (equal (zettel-workspace-splash--with-settings once) once))))

(ert-deftest zettel-workspace-test-splash-with-settings-without-a-banner-is-fatal ()
  "Doom's widgets with no banner to follow signal, naming the list."
  (let (fatals)
    (cl-letf (((symbol-function 'zettel-workspace--emit-fatal)
               (zettel-workspace-test--fatal-into fatals)))
      (should-error (zettel-workspace-splash--with-settings '(doom-dashboard-widget-footer))))
    (should (equal fatals '("elisp.splash.widgets: no banner widget functions=(doom-dashboard-widget-footer)")))))

;;;; ---- The mode name ----

(ert-deftest zettel-workspace-test-splash-mode-name-with-a-release ()
  "With a release pushed, the mode name carries both versions."
  (let ((doom-version "2.1.0")
        (zettel-workspace-roster-view '(:version (:text "0.230.1"))))
    (should (equal (zettel-workspace-splash-mode-name) "DOOM v2.1.0 LEARN v0.230.1"))))

(ert-deftest zettel-workspace-test-splash-mode-name-before-a-release ()
  "Before the roster brings a release, the mode name ends at LEARN."
  (let ((doom-version "2.1.0")
        (zettel-workspace-roster-view nil))
    (should (equal (zettel-workspace-splash-mode-name) "DOOM v2.1.0 LEARN"))))

(ert-deftest zettel-workspace-test-splash-install-mode-name-evaluates-the-release ()
  "The installed mode name is an `:eval', so it follows the roster."
  (with-temp-buffer
    (zettel-workspace-splash-install-mode-name)
    (should (equal mode-name '(:eval (zettel-workspace-splash-mode-name))))
    (let ((doom-version "2.1.0")
          (zettel-workspace-roster-view '(:version (:text "0.231.0"))))
      ;; Batch Emacs's `format-mode-line' skips `:eval', so the form is run directly.
      (should (equal (eval (cadr mode-name) t) "DOOM v2.1.0 LEARN v0.231.0")))))

;;;; ---- Installing ----

(ert-deftest zettel-workspace-test-splash-install-sets-the-dashboard-variables ()
  "Installing sets Doom's banner function, shortcuts and width."
  (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
    (zettel-workspace-splash-install)
    (should (eq +doom-dashboard-ascii-banner-fn #'zettel-workspace-splash-draw-banner))
    (should (eq +doom-dashboard-menu-sections zettel-workspace-splash-menu-sections))
    (should (= +doom-dashboard--width (zettel-workspace-splash-banner-width)))
    (should (memq #'zettel-workspace-splash-widget-settings +doom-dashboard-functions))))

(ert-deftest zettel-workspace-test-splash-install-hooks-the-mode-and-roster ()
  "Installing hooks the dashboard's mode and the roster's updates."
  (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
    (zettel-workspace-splash-install)
    (should (memq #'zettel-workspace-splash-install-mode-name +doom-dashboard-mode-hook))
    (should (memq #'zettel-workspace-splash--roster-updated zettel-workspace-roster-update-functions))))

(ert-deftest zettel-workspace-test-splash-install-without-a-dashboard-redraws-nothing ()
  "With no dashboard open, installing redraws nothing, and logs that."
  (let (logged)
    (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-splash-install))
      (should-not reloads))
    (should (string-match-p "elisp.splash.install: width=[0-9]+ dashboard=nil" (car logged)))))

(ert-deftest zettel-workspace-test-splash-install-redraws-an-open-dashboard ()
  "An open dashboard is redrawn, forced, and takes the LEARN mode name."
  (zettel-workspace-test--with-temp-buffer "zettel-workspace-test-splash-dashboard"
    (setq mode-name "DOOM v2.1.0")
    (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-dashboard"
      (zettel-workspace-splash-install)
      (should (equal reloads '(force)))
      (should (equal mode-name '(:eval (zettel-workspace-splash-mode-name)))))))

(ert-deftest zettel-workspace-test-splash-install-if-enabled-installs-with-the-dashboard ()
  "With `:ui doom-dashboard' enabled, the load's install dresses the dashboard."
  (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
    (cl-letf (((symbol-function 'zettel-workspace-splash--dashboard-enabled-p) (lambda () t)))
      (zettel-workspace-splash-install-if-enabled))
    (should (eq +doom-dashboard-ascii-banner-fn #'zettel-workspace-splash-draw-banner))))

(ert-deftest zettel-workspace-test-splash-install-if-enabled-without-the-dashboard-installs-nothing ()
  "Without `:ui doom-dashboard', the load sets and hooks nothing, and logs the
skip."
  (let (logged)
    (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
      (cl-letf (((symbol-function 'zettel-workspace-splash--dashboard-enabled-p) (lambda () nil))
                ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
        (zettel-workspace-splash-install-if-enabled))
      (should-not +doom-dashboard-ascii-banner-fn)
      (should-not +doom-dashboard-mode-hook)
      (should-not zettel-workspace-roster-update-functions)
      (should-not reloads))
    (should (equal logged '("elisp.splash.install: skipped, :ui doom-dashboard is not enabled")))))

(ert-deftest zettel-workspace-test-splash-roster-update-redraws-the-dashboard-mode-line ()
  "A roster push redraws an open dashboard's mode line."
  (let (updated)
    (zettel-workspace-test--with-temp-buffer "zettel-workspace-test-splash-dashboard"
      (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-dashboard"
        (cl-letf (((symbol-function 'force-mode-line-update)
                   (lambda (&optional _all) (push (buffer-name) updated))))
          (zettel-workspace-splash--roster-updated '(:version (:text "1.0.0"))))))
    (should (equal updated '("zettel-workspace-test-splash-dashboard")))))

(ert-deftest zettel-workspace-test-splash-roster-update-without-a-dashboard-is-quiet ()
  "A roster push with no dashboard open touches no mode line."
  (let (updated)
    (zettel-workspace-test-splash--with-dashboard "zettel-workspace-test-splash-no-such-buffer"
      (cl-letf (((symbol-function 'force-mode-line-update)
                 (lambda (&optional _all) (push t updated))))
        (zettel-workspace-splash--roster-updated nil)))
    (should-not updated)))

(provide 'test-splash)

;;; test-splash.el ends here
