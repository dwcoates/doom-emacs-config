;;; persistent-wifi.el --- the machine's persistent wifi mode -*- lexical-binding: t; -*-

;;; Commentary:

;; PERSISTENT WIFI MODE is the laptop's lid-closed operation: system sleep
;; disabled, so closing the lid neither sleeps the machine nor drops its
;; network or the phone hotspot it is on.  Turning it on or off touches no
;; network: only the daemon's failover joins the hotspot, with the lid
;; closed and Wi-Fi lost.  The DAEMON owns both the reading
;; and the change (internal/persistentwifi); this file is Emacs's half:
;;
;;   - the standing, as the daemon pushes it on WatchDaemon's
;;     `persistent_wifi' arm (`zettel-workspace-persistent-wifi-handle'), echoed
;;     whenever it changes; while the daemon cannot reach the
;;     persistent-wifi service the standing is that alone
;;     (`:service-unreachable'), every other fact unset; while AC power
;;     holds the mode on, the standing names that hold (`:ac-hold') and
;;     the user's stored choice, which applies again on battery;
;;   - `zettel-workspace-persistent-wifi-mode-toggle' (`SPC j w'), which sends
;;     UpdatePersistentWifiMode{toggle} over the daemon-level connection and
;;     reports what the change left.
;;
;; While the mode is on, a closed LID (the daemon hears it) puts the
;; machine in the LID-CLOSED QUIET STATE: the display sleeps, the
;; configured applications are frozen, and nothing draws for a screen
;; nobody sees.  This file's half of that is Emacs going idle
;; (`zettel-workspace-persistent-wifi--follow-quiet'): the repaint and stall
;; timers pause, and `zettel-workspace-persistent-wifi-quiet-functions' tell the
;; web views and the page-unload pass.  Opening the lid undoes it, and the
;; daemon resyncs every view in one step.
;;
;; The toggle is resolved by the DAEMON from the mode it reads at that
;; moment, never from the standing this file last heard, so two presses in
;; quick succession turn the mode over twice.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

(declare-function zettel-workspace-verbs--send "verbs")
(declare-function zettel-workspace-verbs--conn "verbs")
(declare-function zettel-workspace-rpc-update-persistent-wifi-mode "rpc")
(declare-function zettel-workspace--cancel-timer-key "core" (key))
(defvar zettel-workspace--required-timer-keys)
(defvar zettel-workspace--quiet-paused-timer-keys)

(defvar zettel-workspace-persistent-wifi-state nil
  "The machine's persistent-wifi standing as the daemon last stated it.
A decoded `PersistentWifiState' plist
`(:wifi ONEOF :mode ONEOF :lid ONEOF :quiet QUIET
:service-unreachable UNREACHABLE :ac-hold HOLD)', each ONEOF nil when the
daemon could not read (or, for the lid, has not yet heard) that fact, QUIET
nil while the lid-closed quiet state does not stand, UNREACHABLE
`(:detail TEXT)' while the daemon cannot reach the persistent-wifi service
\(every other fact then unset) and nil otherwise, HOLD `(:stored-on BOOL)'
while AC power holds the mode on (BOOL the user's stored choice, which
applies again on battery) and nil otherwise; nil before the daemon has
stated any.")

(defconst zettel-workspace-persistent-wifi-quiet-timer-keys '(:state-poll :stall-sampler)
  "The keyed timers the lid-closed quiet state pauses: the tab-bar repaint
heartbeat and the command loop's stall sampler, both drawing or measuring
for a screen nobody sees.  Each is a key of
`zettel-workspace--required-timer-keys',
whose arm function resumes it.")

(defvar zettel-workspace-persistent-wifi-quiet-functions nil
  "Functions told when the lid-closed quiet state begins or ends.
Each is called with one argument, non-nil when the state begins.  The web
views (webhost.el) and the page-unload pass (page-unload.el) follow it.")

(defconst zettel-workspace-persistent-wifi--log-scope
  '(:zettel-workspace-central "the persistent-wifi standing is the machine's, not a workspace's")
  "The log scope every record of this file carries.")

;;;; ---- Wording ---------------------------------------------------------

(defun zettel-workspace-persistent-wifi--wifi-text (wifi)
  "Return the words for the decoded WIFI oneof, nil being unread."
  (pcase (plist-get wifi :arm)
    ('nil "Wi-Fi could not be read")
    (:joined
     (let ((name (plist-get (plist-get wifi :value) :network-name)))
       (if name
           (format "Wi-Fi joined to %s" name)
         "Wi-Fi joined (network name withheld by macOS)")))
    (:not-joined "no Wi-Fi")
    (arm (error "zettel-workspace-persistent-wifi: wifi arm %S has no wording" arm))))

(defun zettel-workspace-persistent-wifi--mode-text (mode ac-hold)
  "Return the words for the decoded MODE oneof, nil being unread.
AC-HOLD is the decoded `(:stored-on BOOL)' while AC power holds the mode
on, else nil; the on wording then names the hold and the stored choice."
  (pcase (plist-get mode :arm)
    ('nil "persistent wifi could not be read")
    (:on (cond ((null ac-hold) "persistent wifi on: the lid can close")
               ((plist-get ac-hold :stored-on)
                "persistent wifi on: the lid can close (held on by AC power; stored on)")
               (t (concat "persistent wifi on: the lid can close "
                          "(held on by AC power; stored off, so battery turns it off)"))))
    (:off "persistent wifi off: closing the lid sleeps")
    (arm (error "zettel-workspace-persistent-wifi: mode arm %S has no wording" arm))))

(defun zettel-workspace-persistent-wifi--quiet-text (quiet)
  "Return the words for the decoded lid-closed QUIET state, nil when none."
  (when quiet
    (let ((apps (mapcar (lambda (app) (plist-get app :name)) (plist-get quiet :frozen-apps)))
          (display (plist-get quiet :display)))
      (format "quiet: %s, %s"
              (if apps (format "froze %s" (string-join apps ", ")) "froze nothing")
              (pcase (plist-get display :arm)
                (:display-asleep "display asleep")
                (:display-awake (format "display awake (%s)"
                                        (plist-get (plist-get display :value) :detail)))
                (arm (error "zettel-workspace-persistent-wifi: quiet display arm %S has no wording" arm)))))))

(defun zettel-workspace-persistent-wifi--lid-text (lid quiet)
  "Return the words for the decoded LID oneof and the lid-closed QUIET state.
Nil when the lid is not yet heard and no quiet state stands."
  (let ((lid-words
         (pcase (plist-get lid :arm)
           ('nil nil)
           (:lid-open "lid open")
           (:lid-closed "lid closed")
           (:no-lid "no lid")
           (:lid-unwatched (format "lid not watched (%s)"
                                   (plist-get (plist-get lid :value) :detail)))
           (arm (error "zettel-workspace-persistent-wifi: lid arm %S has no wording" arm))))
        (quiet-words (zettel-workspace-persistent-wifi--quiet-text quiet)))
    (when (or lid-words quiet-words)
      (string-join (delq nil (list lid-words quiet-words)) ", "))))

(defun zettel-workspace-persistent-wifi-describe (state)
  "Return one line describing the decoded persistent-wifi STATE.
A standing of an unreachable service is that line alone: the daemon sets
no other fact then."
  (if-let ((unreachable (plist-get state :service-unreachable)))
      (format "persistent-wifi service unreachable: %s" (plist-get unreachable :detail))
    (string-join
     (delq nil (list (zettel-workspace-persistent-wifi--mode-text (plist-get state :mode)
                                                            (plist-get state :ac-hold))
                     (zettel-workspace-persistent-wifi--wifi-text (plist-get state :wifi))
                     (zettel-workspace-persistent-wifi--lid-text (plist-get state :lid)
                                                           (plist-get state :quiet))))
     " · ")))

(defun zettel-workspace-persistent-wifi--power-mode-text (power-mode)
  "Return the words for POWER-MODE, the host's energy mode verbatim.
macOS names it by `pmset''s powermode value, Linux by its power profile."
  (pcase power-mode
    ("0" "automatic")
    ("1" "low power")
    ("2" "high power")
    ("power-saver" "power saver")
    ("balanced" "balanced")
    ("performance" "performance")
    (_ (format "powermode %s" power-mode))))

(defun zettel-workspace-persistent-wifi--energy-mode-text (energy-mode)
  "Return the words for the decoded ENERGY-MODE step outcome."
  (pcase (plist-get energy-mode :arm)
    (:low-power "energy: low power")
    (:high-power-held "energy: high power held for the closed lid")
    (:restored (format "energy: restored %s"
                       (zettel-workspace-persistent-wifi--power-mode-text
                        (plist-get (plist-get energy-mode :value) :power-mode))))
    (:unchanged "energy: unchanged")
    (:failed (format "energy: failed (%s)"
                     (plist-get (plist-get energy-mode :value) :detail)))
    (arm (error "zettel-workspace-persistent-wifi: energy mode arm %S has no wording" arm))))

(defun zettel-workspace-persistent-wifi--display-text (display)
  "Return the words for the decoded DISPLAY step outcome."
  (let ((v (plist-get display :value)))
    (pcase (plist-get display :arm)
      (:slept "display: asleep for the closed lid")
      (:woke "display: woken")
      (:unchanged "display: unchanged")
      (:failed (format "display: failed (%s)" (plist-get v :detail)))
      (arm (error "zettel-workspace-persistent-wifi: display arm %S has no wording" arm)))))

;;;; ---- The standing ----------------------------------------------------

(defun zettel-workspace-persistent-wifi-handle (state)
  "Take the decoded persistent-wifi STATE the daemon pushed.
A CHANGE is echoed in the minibuffer; the first standing a connection is
told, and a resubscribe's replay of the same one, are only recorded."
  (let ((previous zettel-workspace-persistent-wifi-state))
    (setq zettel-workspace-persistent-wifi-state state)
    (zettel-workspace-persistent-wifi--follow-quiet previous state)
    (cond
     ((equal previous state)
      (zettel-workspace--log zettel-workspace-persistent-wifi--log-scope
                       "elisp.persistent-wifi.unchanged standing={standing}" :standing (prin1-to-string state)))
     ((null previous)
      (zettel-workspace--info zettel-workspace-persistent-wifi--log-scope
                        "elisp.persistent-wifi.standing standing={standing}" :standing (prin1-to-string state)))
     (t
      (zettel-workspace--info zettel-workspace-persistent-wifi--log-scope
                        "elisp.persistent-wifi.changed was={was} standing={standing}" :was (prin1-to-string previous) :standing (prin1-to-string state))
      (message "zettel: %s" (zettel-workspace-persistent-wifi-describe state))))))

;;;; ---- The lid-closed quiet state ---------------------------------------

(defun zettel-workspace-persistent-wifi-quiet-p ()
  "Non-nil while the daemon says the lid-closed quiet state stands."
  (and (plist-get zettel-workspace-persistent-wifi-state :quiet) t))

(defun zettel-workspace-persistent-wifi--follow-quiet (previous state)
  "Idle Emacs when STATE begins the quiet state PREVIOUS did not hold, or wake it.
Entering pauses `zettel-workspace-persistent-wifi-quiet-timer-keys'; leaving
re-arms each paused one through its arm function.  Both then run
`zettel-workspace-persistent-wifi-quiet-functions'."
  (let ((was (and (plist-get previous :quiet) t))
        (now (and (plist-get state :quiet) t)))
    (unless (eq was now)
      (if now
          (dolist (key zettel-workspace-persistent-wifi-quiet-timer-keys)
            (when (zettel-workspace--cancel-timer-key key)
              (push key zettel-workspace--quiet-paused-timer-keys)))
        (dolist (key zettel-workspace--quiet-paused-timer-keys)
          (funcall (alist-get key zettel-workspace--required-timer-keys)))
        (setq zettel-workspace--quiet-paused-timer-keys nil))
      (zettel-workspace--info zettel-workspace-persistent-wifi--log-scope
                        "elisp.persistent-wifi.quiet quiet={quiet} paused={paused}"
                        :quiet (if now "entered" "left") :paused (prin1-to-string zettel-workspace--quiet-paused-timer-keys))
      (run-hook-with-args 'zettel-workspace-persistent-wifi-quiet-functions now))))

;;;; ---- The toggle ------------------------------------------------------

(defun zettel-workspace-persistent-wifi--on-success (value)
  "Report the decoded UpdatePersistentWifiModeSuccess VALUE.
The standing it carries is ADOPTED without a second echo: the daemon's
push of the same standing then reads as unchanged."
  (let ((state (plist-get value :state)))
    (setq zettel-workspace-persistent-wifi-state state)
    (zettel-workspace--info zettel-workspace-persistent-wifi--log-scope
                      "elisp.persistent-wifi.toggled standing={standing} energy-mode={energy_mode} display={display}"
                      :standing (prin1-to-string state) :energy_mode (prin1-to-string (plist-get value :energy-mode))
                      :display (prin1-to-string (plist-get value :display)))
    (message "zettel: %s · %s · %s"
             (zettel-workspace-persistent-wifi-describe state)
             (zettel-workspace-persistent-wifi--energy-mode-text (plist-get value :energy-mode))
             (zettel-workspace-persistent-wifi--display-text (plist-get value :display)))))

(defun zettel-workspace-persistent-wifi-mode-toggle ()
  "Turn the machine's persistent wifi mode (lid-closed operation) over.
Toggling touches no network.  On: disable system sleep; while on, a
closed lid puts the
machine in the lid-closed quiet state, where the daemon joins the phone
hotspot whenever Wi-Fi is lost (Low Power Mode on battery power,
High Power Mode on AC power, the display sleeps, the configured
applications freeze, nothing draws) until it opens, when the energy mode
in use before the quiet state set one is restored.  The energy mode is
never changed with the lid open.  Off: enable sleep, and leave the
quiet state if it stands.  The daemon reads
the mode and turns it; a refusal (no sudo grant for pmset) is reported as
the daemon's refusal."
  (interactive)
  (zettel-workspace-verbs--send
   #'zettel-workspace-rpc-update-persistent-wifi-mode (zettel-workspace-verbs--conn)
   (list :action (list :arm :toggle))
   :op "persistent-wifi-mode"
   :on-success #'zettel-workspace-persistent-wifi--on-success))

(provide 'zettel-workspace-persistent-wifi)

;;; persistent-wifi.el ends here
