;;; splash.el --- the LEARN splash screen over Doom's dashboard -*- lexical-binding: t; -*-

;;; Commentary:

;; DOOM'S DASHBOARD, DRESSED AS LEARN.  LEARN is Zettel's coming name.
;; Doom's dashboard module draws the splash from three variables, and this
;; file sets each of them rather than forking the module:
;;
;;   - `+doom-dashboard-ascii-banner-fn' draws `zettel-workspace-splash-banner',
;;     LEARN in the style of Doom's own banner: dotted letter faces over a
;;     receding floor, EMACS beneath.
;;   - `+doom-dashboard-menu-sections' is `zettel-workspace-splash-menu-sections',
;;     Zettel's own shortcuts; Doom reads each one's key off the live
;;     keymaps.
;;   - `+doom-dashboard--width' is the banner's width, so Doom centers the
;;     banner and the menu on one column.
;;   - `+doom-dashboard-functions' gains `zettel-workspace-splash-widget-settings'
;;     right under the banner: one Settings button, centered over the menu,
;;     since it opens a page rather than running a key's command.
;;
;; THE MODE LINE READS "DOOM vX LEARN vY".  The dashboard's `mode-name' is
;; Doom's "DOOM vX"; `zettel-workspace-splash-install-mode-name' makes it an
;; `:eval' of `zettel-workspace-splash-mode-name', which adds the release the
;; daemon last pushed in the roster (`RosterVersion.text', the same release
;; the sidebar's header shows).  Before the first roster push there is no
;; release to show, and the line reads "DOOM vX LEARN".
;;
;; A LOAD REDRAWS AN OPEN DASHBOARD, so a deploy's reload shows the splash
;; without a restart.
;;
;; A PROFILE WITHOUT `:ui doom-dashboard' HAS NOTHING TO DRESS.  The
;; dashboard module's config defines every variable the install sets, so a
;; load in such a profile (the e2e sandbox's) installs nothing and logs
;; that it skipped.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'seq)

(declare-function +doom-dashboard--center "ext:doom-dashboard" (len s))
(declare-function +doom-dashboard-reload "ext:doom-dashboard" (&optional force))
(declare-function nerd-icons-octicon "ext:nerd-icons" (name &rest args))
(declare-function zettel-workspace-settings "settings" ())
(defvar +doom-dashboard-ascii-banner-fn)
(defvar +doom-dashboard-menu-sections)
(defvar +doom-dashboard-functions)
(defvar +doom-dashboard--width)
(defvar +doom-dashboard-name)
(defvar +doom-dashboard-mode-hook)
(defvar doom-version)
(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster-update-functions)

(defconst zettel-workspace-splash--log-scope
  '(:zettel-workspace-central "the splash screen is one per Emacs, not per workspace")
  "The log scope every splash record is filed under.")

(defconst zettel-workspace-splash-banner
  '(
    "=================   =================   =================   =================   =================   ======="
    "\\\\ . . . . . . //   // . . . . . . .\\\\  // . . . . . . .\\\\  // . . . . . . .\\\\  // . . . . . . .\\\\  // . .\\\\"
    " `======= . ._-//   ||. . .=========='  `=====. . ._====='  `=====. . ._====='  ||. . .=========='  ||. . ||"
    "        // . _//    || . .||                 ||. . ||            ||. . ||       || . .||            || . .||"
    "       // . _//     ||. . `=======.          || . .||            || . .||       ||. . `=======.     ||. . ||"
    "      // . -//      || . . . . . .||         ||. ._||            ||. ._||       || . . . . . .||    || . .||"
    "     // ._-'//      ||. . .========'         || ._-||            || ._-||       ||. . .========'    ||. ._||"
    "    // .-' //       || ._-||                 ||.-' ||            ||.-' ||       || ._-||            || ._-||"
    " .=// -'  //=====.  ||.-' `=========.        ||-'  ||            ||-'  ||       ||.-' `=========.   ||.-' `=========."
    "|| -'           ||  ||-'            ||       ||    ||            ||    ||       ||-'            ||  ||-'            ||"
    "||-'            ||  ||              ||       ||    ||            ||    ||       ||              ||  ||              ||"
    "||         .=='        `==.    .=='        `==.    .=='        `==.    .=='        `==.    .=='        `==.         ||"
    "||      .=='              `==.='              `==.='              `==.='              `==.='              `==.      ||"
    "||   .=='                  `='                 `='                 `='                 `='                   `==.   ||"
    "||.=='                                                                                                          `==.||"
    "||                                                                                                                  ||"
    "=='                                                   E M A C S                                                    `=="
    "\\   _-'                                                                                                        `-_   /"
    " `''                                                                                                              ``'")
  "LEARN, drawn as Doom draws DOOM, one string per line.")

(defun zettel-workspace-splash-banner-width ()
  "Return the banner's width: its longest line."
  (apply #'max (mapcar #'length zettel-workspace-splash-banner)))

(defun zettel-workspace-splash-draw-banner ()
  "Insert `zettel-workspace-splash-banner' centered, in Doom's banner face.
Every line is padded to the banner's width first, so the lines center as
one block, as Doom's own banner does."
  (let ((width (zettel-workspace-splash-banner-width))
        (start (point)))
    (dolist (line zettel-workspace-splash-banner)
      (insert (+doom-dashboard--center +doom-dashboard--width (string-pad line width)) "\n"))
    (put-text-property start (point) 'face 'doom-dashboard-banner)))

(defconst zettel-workspace-splash-menu-sections
  '(("Add a project"
     :icon (nerd-icons-octicon "nf-oct-file_directory" :face 'doom-dashboard-menu-title)
     :action zettel-workspace-add-project-workspace)
    ("New project workspace"
     :icon (nerd-icons-octicon "nf-oct-plus" :face 'doom-dashboard-menu-title)
     :action zettel-workspace-create-workspace-in-repository)
    ("Open workspace"
     :icon (nerd-icons-octicon "nf-oct-briefcase" :face 'doom-dashboard-menu-title)
     :action zettel-workspace-switch-to-project)
    ("Re-open a finished workspace"
     :icon (nerd-icons-octicon "nf-oct-history" :face 'doom-dashboard-menu-title)
     :action zettel-workspace-open-workspace)
    ("Help"
     :icon (nerd-icons-octicon "nf-oct-question" :face 'doom-dashboard-menu-title)
     :action zettel-workspace-input-help))
  "The splash's shortcuts, in `+doom-dashboard-menu-sections''s shape.
Doom shows each with the key that runs its `:action'.")

(defun zettel-workspace-splash-widget-settings ()
  "Insert the splash's Settings button, centered under the banner."
  (insert (+doom-dashboard--center
           +doom-dashboard--width
           (make-text-button "  Settings  " nil
                             'face 'zettel-workspace-input-help-button
                             'mouse-face 'highlight
                             'help-echo "Change any key binding"
                             'follow-link t
                             'action (lambda (_) (zettel-workspace-settings))))
          "\n"))

(defun zettel-workspace-splash--with-settings (functions)
  "Return Doom's dashboard widget FUNCTIONS with Settings after the banner."
  (if (memq #'zettel-workspace-splash-widget-settings functions)
      functions
    (let ((banner (memq 'doom-dashboard-widget-banner functions)))
      (unless banner
        (zettel-workspace--fatal zettel-workspace-splash--log-scope
                           "elisp.splash.widgets: no banner widget functions={functions}" :functions (prin1-to-string functions)))
      (append (seq-take functions (1+ (- (length functions) (length banner))))
              (list #'zettel-workspace-splash-widget-settings)
              (cdr banner)))))

(defun zettel-workspace-splash-release ()
  "Return the Zettel release the daemon last pushed, or nil before one."
  (plist-get (plist-get zettel-workspace-roster-view :version) :text))

(defun zettel-workspace-splash-mode-name ()
  "Return the dashboard's mode name: Doom's version, then LEARN's."
  (let ((release (zettel-workspace-splash-release)))
    (concat (format "DOOM v%s LEARN" doom-version)
            (and release (concat " v" release)))))

(defun zettel-workspace-splash-install-mode-name ()
  "Make the current buffer's `mode-name' `zettel-workspace-splash-mode-name'.
An `:eval', so the release appears once the roster brings it."
  (setq mode-name '(:eval (zettel-workspace-splash-mode-name)))
  (force-mode-line-update))

(defun zettel-workspace-splash--dashboard ()
  "Return Doom's live dashboard buffer, or nil when there is none."
  (and (boundp '+doom-dashboard-name) (get-buffer +doom-dashboard-name)))

(defun zettel-workspace-splash--roster-updated (_roster)
  "Redraw the dashboard's mode line, which shows the roster's release."
  (when-let ((dashboard (zettel-workspace-splash--dashboard)))
    (with-current-buffer dashboard
      (force-mode-line-update))))

(defun zettel-workspace-splash-install ()
  "Dress Doom's dashboard as LEARN, and redraw it when one is open."
  (setq +doom-dashboard-ascii-banner-fn #'zettel-workspace-splash-draw-banner
        +doom-dashboard-menu-sections zettel-workspace-splash-menu-sections
        +doom-dashboard--width (zettel-workspace-splash-banner-width)
        +doom-dashboard-functions (zettel-workspace-splash--with-settings +doom-dashboard-functions))
  (add-hook '+doom-dashboard-mode-hook #'zettel-workspace-splash-install-mode-name)
  (add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace-splash--roster-updated)
  (let ((dashboard (zettel-workspace-splash--dashboard)))
    (zettel-workspace--log zettel-workspace-splash--log-scope "elisp.splash.install: width={width} dashboard={dashboard}"
                     :width +doom-dashboard--width :dashboard (and dashboard t))
    (when dashboard
      (with-current-buffer dashboard
        (zettel-workspace-splash-install-mode-name))
      (+doom-dashboard-reload 'force))))

(defun zettel-workspace-splash--dashboard-enabled-p ()
  "Return non-nil when the profile enables Doom's `:ui doom-dashboard'."
  (modulep! :ui doom-dashboard))

(defun zettel-workspace-splash-install-if-enabled ()
  "Dress Doom's dashboard as LEARN when the profile enables the dashboard.
Without `:ui doom-dashboard' the variables `zettel-workspace-splash-install'
sets are unbound, so nothing is installed."
  (if (zettel-workspace-splash--dashboard-enabled-p)
      (zettel-workspace-splash-install)
    (zettel-workspace--log zettel-workspace-splash--log-scope
                     "elisp.splash.install: skipped, :ui doom-dashboard is not enabled")))

(zettel-workspace-splash-install-if-enabled)

(provide 'splash)

;;; splash.el ends here
