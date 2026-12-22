;;; test-persistent-wifi.el --- ERT tests for persistent-wifi.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   bin/background.sh emacs -batch -Q -l ert -l lisp/test-persistent-wifi.el \
;;     -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures --------------------------------------------------------

(defconst zettel-workspace-test-pwifi--unreachable
  '(:wifi nil :mode nil :lid nil :quiet nil
    :service-unreachable (:detail "the persistent-wifi service has not answered since this daemon started")
    :ac-hold nil)
  "A decoded standing of an unreachable persistent-wifi service.")

(defun zettel-workspace-test-pwifi--state (wifi mode &optional name)
  "A decoded standing: WIFI and MODE arm keywords (nil = unread), joined NAME."
  (list :wifi (and wifi (list :arm wifi :value (and (eq wifi :joined) (list :network-name name))))
        :mode (and mode (list :arm mode :value nil))))

(defun zettel-workspace-test-pwifi--held-state (wifi stored-on)
  "A decoded standing of the mode AC power holds on over WIFI.
STORED-ON is the user's stored choice the hold carries."
  (append (zettel-workspace-test-pwifi--state wifi :on)
          (list :ac-hold (list :stored-on stored-on))))

(defmacro zettel-workspace-test-pwifi--capturing (&rest body)
  "Run BODY with a fresh standing, capturing echoes and log records.
Binds `echoed' and `logged' (each oldest first after BODY) for assertions
written inside BODY after the act."
  (declare (indent 0))
  `(let ((zettel-workspace-persistent-wifi-state nil)
         (echoed-rev nil)
         (logged-rev nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) echoed-rev)))
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-leveled-into logged-rev 'info))
               ((symbol-function 'zettel-workspace--emit-log)
                (zettel-workspace-test--record-leveled-into logged-rev 'debug)))
       (cl-flet ((echoed () (reverse echoed-rev))
                 (logged () (reverse logged-rev)))
         ,@body))))

;;;; ---- Wording ---------------------------------------------------------

(ert-deftest zettel-workspace-test-pwifi-describe-names-both-facts ()
  "Each combination of the two facts reads as the mode, then the Wi-Fi."
  (dolist (case `((,(zettel-workspace-test-pwifi--state :joined :on "Home")
                   . "persistent wifi on: the lid can close · Wi-Fi joined to Home")
                  (,(zettel-workspace-test-pwifi--state :joined :off nil)
                   . "persistent wifi off: closing the lid sleeps · Wi-Fi joined (network name withheld by macOS)")
                  (,(zettel-workspace-test-pwifi--state :not-joined :on)
                   . "persistent wifi on: the lid can close · no Wi-Fi")
                  (,(zettel-workspace-test-pwifi--state nil nil)
                   . "persistent wifi could not be read · Wi-Fi could not be read")))
    (should (equal (zettel-workspace-persistent-wifi-describe (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-pwifi-describe-names-the-lid-and-the-quiet-state ()
  "The lid and a lid-closed quiet state follow the mode and the Wi-Fi."
  (dolist (case '(((:arm :lid-open :value nil) nil . "lid open")
                  ((:arm :lid-closed :value nil)
                   (:frozen-apps ((:name "Slack" :processes 4) (:name "Spotify" :processes 2))
                    :display (:arm :display-asleep :value nil))
                   . "lid closed, quiet: froze Slack, Spotify, display asleep")
                  ((:arm :lid-closed :value nil)
                   (:frozen-apps nil :display (:arm :display-awake :value (:detail "refused")))
                   . "lid closed, quiet: froze nothing, display awake (refused)")
                  ((:arm :no-lid :value nil) nil . "no lid")
                  ((:arm :lid-unwatched :value (:detail "IOPMrootDomain was not found")) nil
                   . "lid not watched (IOPMrootDomain was not found)")))
    (let ((state (append (zettel-workspace-test-pwifi--state :not-joined :on)
                         (list :lid (nth 0 case) :quiet (nth 1 case)))))
      (should (equal (zettel-workspace-persistent-wifi-describe state)
                     (concat "persistent wifi on: the lid can close · no Wi-Fi · "
                             (nthcdr 2 case)))))))

(ert-deftest zettel-workspace-test-pwifi-describe-names-the-ac-hold ()
  "A mode AC power holds on names the hold and the stored choice; no hold, no
words."
  (dolist (case `((,(zettel-workspace-test-pwifi--held-state :not-joined t)
                   . "persistent wifi on: the lid can close (held on by AC power; stored on) · no Wi-Fi")
                  (,(zettel-workspace-test-pwifi--held-state :not-joined nil)
                   . ,(concat "persistent wifi on: the lid can close (held on by AC power; "
                              "stored off, so battery turns it off) · no Wi-Fi"))
                  (,(append (zettel-workspace-test-pwifi--state :not-joined :off) '(:ac-hold nil))
                   . "persistent wifi off: closing the lid sleeps · no Wi-Fi")))
    (should (equal (zettel-workspace-persistent-wifi-describe (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-pwifi-describe-names-an-unreachable-service-alone ()
  "A standing of an unreachable service reads as that one line."
  (should (equal (zettel-workspace-persistent-wifi-describe zettel-workspace-test-pwifi--unreachable)
                 (concat "persistent-wifi service unreachable: the persistent-wifi service "
                         "has not answered since this daemon started"))))

(ert-deftest zettel-workspace-test-pwifi-describe-refuses-an-unknown-quiet-display-arm ()
  "A quiet display arm the wording does not know fails hard."
  (should-error (zettel-workspace-persistent-wifi-describe
                 (append (zettel-workspace-test-pwifi--state :joined :on)
                         '(:quiet (:frozen-apps nil :display (:arm :dimmed)))))))

(ert-deftest zettel-workspace-test-pwifi-describe-refuses-an-unknown-lid-arm ()
  "A lid arm the wording does not know fails hard."
  (should-error (zettel-workspace-persistent-wifi-describe
                 (append (zettel-workspace-test-pwifi--state :joined :on) '(:lid (:arm :ajar))))))

(ert-deftest zettel-workspace-test-pwifi-describe-refuses-an-unknown-arm ()
  "An arm the wording does not know fails hard rather than reading as unread."
  (should-error (zettel-workspace-persistent-wifi-describe '(:wifi (:arm :radio-off) :mode nil))))

(ert-deftest zettel-workspace-test-pwifi-energy-mode-text-words-every-arm ()
  "Every energy mode outcome arm has its own words."
  (dolist (case '(((:arm :low-power :value nil) . "energy: low power")
                  ((:arm :high-power-held :value nil) . "energy: high power held for the closed lid")
                  ((:arm :restored :value (:power-mode "2")) . "energy: restored high power")
                  ((:arm :unchanged :value nil) . "energy: unchanged")
                  ((:arm :failed :value (:detail "refused")) . "energy: failed (refused)")))
    (should (equal (zettel-workspace-persistent-wifi--energy-mode-text (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-pwifi-power-mode-text-words-every-value ()
  "Every powermode value has its words, an unknown one named verbatim."
  (dolist (case '(("0" . "automatic") ("1" . "low power") ("2" . "high power") ("7" . "powermode 7")))
    (should (equal (zettel-workspace-persistent-wifi--power-mode-text (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-pwifi-power-mode-text-words-every-linux-profile ()
  "Every Linux power profile has its words."
  (dolist (case '(("power-saver" . "power saver") ("balanced" . "balanced") ("performance" . "performance")))
    (should (equal (zettel-workspace-persistent-wifi--power-mode-text (car case)) (cdr case)))))

(ert-deftest zettel-workspace-test-pwifi-energy-mode-text-refuses-an-unworded-arm ()
  "An energy mode arm with no wording is a bug, signalled."
  (should-error (zettel-workspace-persistent-wifi--energy-mode-text '(:arm :turbo :value nil))))

(ert-deftest zettel-workspace-test-pwifi-display-text-words-every-arm ()
  "Every display outcome arm has its own words."
  (dolist (case '(((:arm :slept :value nil) . "display: asleep for the closed lid")
                  ((:arm :woke :value nil) . "display: woken")
                  ((:arm :unchanged :value nil) . "display: unchanged")
                  ((:arm :failed :value (:detail "no panel")) . "display: failed (no panel)")))
    (should (equal (zettel-workspace-persistent-wifi--display-text (car case)) (cdr case)))))

;;;; ---- The standing ----------------------------------------------------

(ert-deftest zettel-workspace-test-pwifi-the-first-standing-is-kept-not-echoed ()
  "The first standing a connection is told is recorded at INFO, not echoed."
  (zettel-workspace-test-pwifi--capturing
    ;; Act
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :off))
    ;; Assert
    (should (equal zettel-workspace-persistent-wifi-state (zettel-workspace-test-pwifi--state :joined :off)))
    (should (null (echoed)))
    (should (string-prefix-p "elisp.persistent-wifi.standing" (cdr (car (logged)))))))

(ert-deftest zettel-workspace-test-pwifi-a-change-is-echoed ()
  "A standing that differs from the last one is echoed in the minibuffer."
  (zettel-workspace-test-pwifi--capturing
    ;; Arrange
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :off))
    ;; Act
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :not-joined :off))
    ;; Assert
    (should (equal (echoed) '("zettel: persistent wifi off: closing the lid sleeps · no Wi-Fi")))
    (should (assoc 'info (logged)))))

(ert-deftest zettel-workspace-test-pwifi-an-unreachable-service-is-echoed-as-a-change ()
  "A service that stops answering is recorded and echoed as a change."
  (zettel-workspace-test-pwifi--capturing
    ;; Arrange
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :on))
    ;; Act
    (zettel-workspace-persistent-wifi-handle zettel-workspace-test-pwifi--unreachable)
    ;; Assert
    (should (equal zettel-workspace-persistent-wifi-state zettel-workspace-test-pwifi--unreachable))
    (should (equal (echoed)
                   (list (concat "zettel: persistent-wifi service unreachable: the persistent-wifi "
                                 "service has not answered since this daemon started"))))
    (should (string-prefix-p "elisp.persistent-wifi.changed" (cdr (car (last (logged))))))))

(ert-deftest zettel-workspace-test-pwifi-a-replayed-standing-is-silent ()
  "A resubscribe's replay of the same standing is recorded at debug only."
  (zettel-workspace-test-pwifi--capturing
    ;; Arrange
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :on))
    ;; Act
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :on))
    ;; Assert
    (should (null (echoed)))
    (should (eq (car (car (last (logged)))) 'debug))))

;;;; ---- The lid-closed quiet state ---------------------------------------

(defconst zettel-workspace-test-pwifi--quiet
  '(:frozen-apps ((:name "Slack" :processes 4)) :display (:arm :display-asleep :value nil))
  "A decoded lid-closed quiet state.")

(defmacro zettel-workspace-test-pwifi--following-quiet (&rest body)
  "Run BODY with fake keyed timers and a recording quiet hook.
Binds `cancelled', `armed' and `told' (oldest first) for BODY's assertions.
Each of `zettel-workspace-persistent-wifi-quiet-timer-keys' is armed until
cancelled, and re-arming one records it."
  (declare (indent 0))
  `(let ((zettel-workspace--quiet-paused-timer-keys nil)
         (zettel-workspace--required-timer-keys
          '((:state-poll . zettel-workspace-test-pwifi--arm-state-poll)
            (:stall-sampler . zettel-workspace-test-pwifi--arm-stall)))
         (zettel-workspace-persistent-wifi-quiet-functions nil)
         (cancelled-rev nil) (armed-rev nil) (told-rev nil))
     (add-hook 'zettel-workspace-persistent-wifi-quiet-functions (lambda (q) (push q told-rev)))
     (cl-letf (((symbol-function 'zettel-workspace--cancel-timer-key)
                (lambda (key) (push key cancelled-rev) t))
               ((symbol-function 'zettel-workspace-test-pwifi--arm-state-poll)
                (lambda () (push :state-poll armed-rev)))
               ((symbol-function 'zettel-workspace-test-pwifi--arm-stall)
                (lambda () (push :stall-sampler armed-rev))))
       (cl-flet ((cancelled () (reverse cancelled-rev))
                 (armed () (reverse armed-rev))
                 (told () (reverse told-rev)))
         ,@body))))

(ert-deftest zettel-workspace-test-pwifi-entering-the-quiet-state-pauses-the-timers-and-tells-the-hook ()
  "A standing that begins the quiet state pauses the repaint and stall timers."
  (zettel-workspace-test-pwifi--capturing
    (zettel-workspace-test-pwifi--following-quiet
      ;; Act
      (zettel-workspace-persistent-wifi-handle
       (append (zettel-workspace-test-pwifi--state :joined :on) (list :quiet zettel-workspace-test-pwifi--quiet)))
      ;; Assert
      (should (equal (cancelled) '(:state-poll :stall-sampler)))
      (should (equal (sort (copy-sequence zettel-workspace--quiet-paused-timer-keys) #'string<)
                     '(:stall-sampler :state-poll)))
      (should (equal (told) '(t)))
      (should (zettel-workspace-persistent-wifi-quiet-p)))))

(ert-deftest zettel-workspace-test-pwifi-leaving-the-quiet-state-re-arms-what-it-paused ()
  "A standing that ends the quiet state re-arms each paused timer once."
  (zettel-workspace-test-pwifi--capturing
    (zettel-workspace-test-pwifi--following-quiet
      ;; Arrange
      (zettel-workspace-persistent-wifi-handle
       (append (zettel-workspace-test-pwifi--state :joined :on) (list :quiet zettel-workspace-test-pwifi--quiet)))
      ;; Act
      (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :on))
      ;; Assert
      (should (equal (sort (armed) #'string<) '(:stall-sampler :state-poll)))
      (should (null zettel-workspace--quiet-paused-timer-keys))
      (should (equal (told) '(t nil)))
      (should-not (zettel-workspace-persistent-wifi-quiet-p)))))

(ert-deftest zettel-workspace-test-pwifi-an-unreachable-service-ends-the-quiet-state ()
  "A service that stops answering during the quiet state wakes Emacs."
  (zettel-workspace-test-pwifi--capturing
    (zettel-workspace-test-pwifi--following-quiet
      ;; Arrange
      (zettel-workspace-persistent-wifi-handle
       (append (zettel-workspace-test-pwifi--state :joined :on) (list :quiet zettel-workspace-test-pwifi--quiet)))
      ;; Act
      (zettel-workspace-persistent-wifi-handle zettel-workspace-test-pwifi--unreachable)
      ;; Assert
      (should (equal (sort (armed) #'string<) '(:stall-sampler :state-poll)))
      (should (equal (told) '(t nil)))
      (should-not (zettel-workspace-persistent-wifi-quiet-p)))))

(ert-deftest zettel-workspace-test-pwifi-a-standing-that-keeps-the-quiet-state-moves-nothing ()
  "Two quiet standings in a row pause once and tell the hook once."
  (zettel-workspace-test-pwifi--capturing
    (zettel-workspace-test-pwifi--following-quiet
      ;; Act
      (dolist (name '("Home" "Office"))
        (zettel-workspace-persistent-wifi-handle
         (append (zettel-workspace-test-pwifi--state :joined :on name) (list :quiet zettel-workspace-test-pwifi--quiet))))
      ;; Assert
      (should (equal (cancelled) '(:state-poll :stall-sampler)))
      (should (equal (told) '(t))))))

(ert-deftest zettel-workspace-test-pwifi-the-quiet-state-is-recorded ()
  "Entering the quiet state is an INFO record naming what was paused."
  (zettel-workspace-test-pwifi--capturing
    (zettel-workspace-test-pwifi--following-quiet
      ;; Act
      (zettel-workspace-persistent-wifi-handle
       (append (zettel-workspace-test-pwifi--state :joined :on) (list :quiet zettel-workspace-test-pwifi--quiet)))
      ;; Assert
      (should (cl-some (lambda (r) (and (eq (car r) 'info)
                                        (string-prefix-p "elisp.persistent-wifi.quiet quiet=entered" (cdr r))))
                       (logged))))))

;;;; ---- The toggle ------------------------------------------------------

(ert-deftest zettel-workspace-test-pwifi-toggle-sends-the-toggle-arm ()
  "The command sends UpdatePersistentWifiMode{toggle} under the ordinary unary
deadline."
  ;; Arrange
  (let (sent)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _) 'conn))
              ((symbol-function 'zettel-workspace-verbs--send)
               (lambda (rpc conn request &rest keys) (setq sent (list rpc conn request keys)))))
      ;; Act
      (zettel-workspace-persistent-wifi-mode-toggle))
    ;; Assert
    (should (eq (nth 0 sent) #'zettel-workspace-rpc-update-persistent-wifi-mode))
    (should (eq (nth 1 sent) 'conn))
    (should (equal (nth 2 sent) '(:action (:arm :toggle))))
    (should-not (plist-member (nth 3 sent) :timeout))
    (should (eq (plist-get (nth 3 sent) :on-success) #'zettel-workspace-persistent-wifi--on-success))))

(ert-deftest zettel-workspace-test-pwifi-toggle-is-interactive ()
  "The toggle is a command, so `SPC j w' can run it."
  (should (commandp #'zettel-workspace-persistent-wifi-mode-toggle)))

(ert-deftest zettel-workspace-test-pwifi-a-success-is-echoed-whole ()
  "A success echoes the standing and every step in one line."
  (zettel-workspace-test-pwifi--capturing
    ;; Act
    (zettel-workspace-persistent-wifi--on-success
     (list :state (zettel-workspace-test-pwifi--state :joined :on "Phone")
           :energy-mode '(:arm :low-power :value nil)
           :display '(:arm :unchanged :value nil)))
    ;; Assert
    (should (equal (echoed)
                   '("zettel: persistent wifi on: the lid can close · Wi-Fi joined to Phone · energy: low power · display: unchanged")))))

(ert-deftest zettel-workspace-test-pwifi-a-success-is-not-echoed-again-by-its-push ()
  "The success adopts its standing, so the daemon's push of it is silent."
  (zettel-workspace-test-pwifi--capturing
    ;; Arrange
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :off))
    (zettel-workspace-persistent-wifi--on-success
     (list :state (zettel-workspace-test-pwifi--state :joined :on)
           :energy-mode '(:arm :low-power :value nil)
           :display '(:arm :slept :value nil)))
    ;; Act
    (zettel-workspace-persistent-wifi-handle (zettel-workspace-test-pwifi--state :joined :on))
    ;; Assert
    (should (= (length (echoed)) 1))))

(provide 'test-persistent-wifi)

;;; test-persistent-wifi.el ends here
