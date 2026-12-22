;;; test-slack-channel-completion.el --- ERT tests for slack-channel-completion.el -*- lexical-binding: t; -*-

;;; Commentary:

;; WHAT THIS GUARDS: that a word starting with `#' in the composer completes
;; against exactly the Slack channels the daemon answered, matched at a name
;; part's start; that the composer asks again each time a `#' is typed;
;; that pending, a failed read and a transport failure each leave the
;; channels in hand as they stood and are logged; and that a known channel
;; is marked purple.  `ListSlackChannels' is stubbed and answers
;; synchronously, so every arm is exercised with no daemon anywhere.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-slack-channel-completion--requests nil
  "`ListSlackChannels' requests made, newest first.")

(defconst zettel-workspace-test-slack-channel-completion--channels
  '((:id "C1" :name "general" :visibility (:arm :public-channel :value nil)
     :purpose "Company-wide announcements")
    (:id "C2" :name "team-backend" :visibility (:arm :private-channel :value nil) :purpose nil)
    (:id "C3" :name "random" :visibility (:arm :public-channel :value nil) :purpose nil))
  "Decoded channels: a public one with a purpose, a private one, a bare one.")

(defun zettel-workspace-test-slack-channel-completion--listed (channels)
  "A `ListSlackChannels' success answer listing CHANNELS."
  (list :arm :success :value (list :arm :listed :value (list :channels channels))))

(defmacro zettel-workspace-test-slack-channel-completion--with (answer &rest body)
  "Run BODY in a composer owned by \"ws-1\" whose `ListSlackChannels' answers ANSWER.
ANSWER is `(:response PLIST)', `(:failure DETAIL)', or nil to answer
nothing.  The channels in hand start empty, the composer is the only
one, and a taken channel reaches the fake composer selections daemon
\(`zettel-workspace-test--with-composer-selections')."
  (declare (indent 1))
  `(with-temp-buffer
     (setq-local zettel-workspace--owning-workspace "ws-1")
     (let ((zettel-workspace-test-slack-channel-completion--requests nil)
           (zettel-workspace--slack-channel-completion-channels nil)
           (composer (current-buffer))
           (answer ,answer))
       (cl-letf (((symbol-function 'zettel-workspace-host-conn-or-primary)
                  (lambda (_ws) 'conn))
                 ((symbol-function 'zettel-workspace--input-composers)
                  (lambda () (list composer)))
                 ((symbol-function 'zettel-workspace-rpc-list-slack-channels)
                  (lambda (_conn request &rest keys)
                    (push request zettel-workspace-test-slack-channel-completion--requests)
                    (pcase (car answer)
                      (:response (funcall (plist-get keys :on-response) (cadr answer)))
                      (:failure (funcall (plist-get keys :on-failure) (cadr answer)))))))
         (zettel-workspace-test--with-composer-selections nil
           ,@body)))))

(defun zettel-workspace-test-slack-channel-completion--offered (text)
  "Return the candidates the capf offers with TEXT typed, from the fixture
channels."
  (setq zettel-workspace--slack-channel-completion-channels
        zettel-workspace-test-slack-channel-completion--channels)
  (insert text)
  (when-let* ((answer (zettel-workspace-slack-channel-completion-at-point)))
    (let* ((table (nth 2 answer))
           (typed (buffer-substring-no-properties (nth 0 answer) (point)))
           (all (completion-all-completions typed table nil (length typed)
                                            (completion-metadata typed table nil))))
      (when (consp all) (setcdr (last all) nil))
      all)))

;;;; ---- Candidates ----

(ert-deftest zettel-workspace-test-slack-channel-completion-offers-a-prefix ()
  "`#gen' offers `general'."
  (zettel-workspace-test-slack-channel-completion--with nil
    (should (equal (zettel-workspace-test-slack-channel-completion--offered "#gen") '("general")))))

(ert-deftest zettel-workspace-test-slack-channel-completion-offers-a-later-part ()
  "`#back' offers `team-backend', whose second part it begins."
  (zettel-workspace-test-slack-channel-completion--with nil
    (should (equal (zettel-workspace-test-slack-channel-completion--offered "#back") '("team-backend")))))

(ert-deftest zettel-workspace-test-slack-channel-completion-falls-through-mid-part ()
  "`#ener', inside a part but at no part's start, offers nothing."
  (zettel-workspace-test-slack-channel-completion--with nil
    (should-not (zettel-workspace-test-slack-channel-completion--offered "#ener"))))

(ert-deftest zettel-workspace-test-slack-channel-completion-falls-through-a-double-hash ()
  "A markdown `##' heading names no channel."
  (zettel-workspace-test-slack-channel-completion--with nil
    (should-not (zettel-workspace-test-slack-channel-completion--offered "##"))))

(ert-deftest zettel-workspace-test-slack-channel-completion-is-nil-outside-a-hash-word ()
  "Outside a hash word the capf declines and asks nothing."
  (zettel-workspace-test-slack-channel-completion--with nil
    (should-not (zettel-workspace-test-slack-channel-completion--offered "general"))
    (should-not zettel-workspace-test-slack-channel-completion--requests)))

(ert-deftest zettel-workspace-test-slack-channel-completion-offers-nothing-without-channels ()
  "No channels in hand offers nothing."
  (zettel-workspace-test-slack-channel-completion--with nil
    (insert "#gen")
    (should-not (zettel-workspace-slack-channel-completion-at-point))))

(ert-deftest zettel-workspace-test-slack-channel-completion-inserts-one-hash ()
  "`completion-at-point' on a unique hash word completes it with one `#'."
  (zettel-workspace-test-slack-channel-completion--with
      (list :response (zettel-workspace-test-slack-channel-completion--listed
                       zettel-workspace-test-slack-channel-completion--channels))
    ;; Arrange
    (setq-local completion-at-point-functions '(zettel-workspace-slack-channel-completion-at-point))
    (insert "ask in #")
    (zettel-workspace-slack-channel-completion-at-point)
    (insert "ran")
    ;; Act
    (completion-at-point)
    ;; Assert
    (should (equal (buffer-string) "ask in #random"))))

(ert-deftest zettel-workspace-test-slack-channel-completion-offers-a-taken-channel-first ()
  "A channel taken before is offered first."
  (zettel-workspace-test-slack-channel-completion--with nil
    (zettel-workspace-test--with-composer-selections '(:channels ("eng-b"))
      ;; Arrange
      (setq zettel-workspace--slack-channel-completion-channels
            '((:id "C1" :name "eng-a" :visibility (:arm :public-channel :value nil) :purpose nil)
              (:id "C2" :name "eng-b" :visibility (:arm :public-channel :value nil) :purpose nil)))
      (insert "#eng")
      ;; Act
      (let* ((answer (zettel-workspace-slack-channel-completion-at-point))
             (sort (completion-metadata-get (completion-metadata "#eng" (nth 2 answer) nil)
                                            'display-sort-function)))
        ;; Assert
        (should (equal (funcall sort (list "eng-a" "eng-b")) '("eng-b" "eng-a")))))))

;;;; ---- Annotations ----

(ert-deftest zettel-workspace-test-slack-channel-completion-annotates-privacy-and-purpose ()
  "A private channel says so; a public one shows its purpose; a bare one nothing."
  (let ((annotate (zettel-workspace--slack-channel-completion-annotation
                   zettel-workspace-test-slack-channel-completion--channels
                   '("#general" "#team-backend" "#random"))))
    (should (equal (substring-no-properties (funcall annotate "#team-backend")) "  private"))
    (should (equal (substring-no-properties (funcall annotate "#general"))
                   "       Company-wide announcements"))
    (should (equal (funcall annotate "#random") ""))))

(ert-deftest zettel-workspace-test-slack-channel-completion-annotation-is-cut-to-width ()
  "An annotation longer than the width is cut, ending in an ellipsis."
  (let* ((zettel-workspace-slack-channel-completion-annotation-width 10)
         (annotate (zettel-workspace--slack-channel-completion-annotation
                    '((:id "C" :name "x" :visibility (:arm :public-channel :value nil)
                       :purpose "abcdefghijklmnop"))
                    '("#x"))))
    (should (equal (substring-no-properties (funcall annotate "#x")) "  abcdefghi…"))))

(ert-deftest zettel-workspace-test-slack-channel-completion-docsig-is-the-purpose ()
  "The doc signature is the channel's full purpose, nil when it has none."
  (should (equal (zettel-workspace--slack-channel-completion-purpose
                  zettel-workspace-test-slack-channel-completion--channels "#general")
                 "Company-wide announcements"))
  (should-not (zettel-workspace--slack-channel-completion-purpose
               zettel-workspace-test-slack-channel-completion--channels "#random")))

;;;; ---- Asking the daemon ----

(ert-deftest zettel-workspace-test-slack-channel-completion-asks-on-a-typed-hash ()
  "Typing a bare `#' asks the daemon once, naming nothing."
  (zettel-workspace-test-slack-channel-completion--with nil
    ;; Act
    (insert "#")
    (zettel-workspace-slack-channel-completion-at-point)
    (zettel-workspace-slack-channel-completion-at-point)
    ;; Assert
    (should (equal zettel-workspace-test-slack-channel-completion--requests '(nil)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-asks-again-at-the-next-hash ()
  "Each newly typed `#' asks again."
  (zettel-workspace-test-slack-channel-completion--with nil
    ;; Act
    (insert "#")
    (zettel-workspace-slack-channel-completion-at-point)
    (insert " #")
    (zettel-workspace-slack-channel-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-slack-channel-completion--requests) 2))))

(ert-deftest zettel-workspace-test-slack-channel-completion-longer-word-asks-only-without-channels ()
  "A pasted hash word asks only while no channels are in hand."
  (zettel-workspace-test-slack-channel-completion--with nil
    ;; Arrange
    (insert "#gen")
    (zettel-workspace-slack-channel-completion-at-point)
    (setq zettel-workspace--slack-channel-completion-channels
          zettel-workspace-test-slack-channel-completion--channels)
    (insert " #ran")
    ;; Act
    (zettel-workspace-slack-channel-completion-at-point)
    ;; Assert
    (should (= (length zettel-workspace-test-slack-channel-completion--requests) 1))))

(ert-deftest zettel-workspace-test-slack-channel-completion-listed-installs-the-channels ()
  "A listed answer becomes every composer's channels, and is logged."
  (zettel-workspace-test-slack-channel-completion--with
      (list :response (zettel-workspace-test-slack-channel-completion--listed
                       zettel-workspace-test-slack-channel-completion--channels))
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should (equal zettel-workspace--slack-channel-completion-channels
                     zettel-workspace-test-slack-channel-completion--channels))
      (should (cl-some (lambda (m) (string-match-p "slack-channel-completion.answered.*outcome=listed channels=3" m))
                       logged)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-pending-keeps-the-channels ()
  "A pending answer leaves the channels in hand, and is logged."
  (zettel-workspace-test-slack-channel-completion--with
      '(:response (:arm :success :value (:arm :pending :value nil)))
    ;; Arrange
    (setq zettel-workspace--slack-channel-completion-channels
          zettel-workspace-test-slack-channel-completion--channels)
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should (equal zettel-workspace--slack-channel-completion-channels
                     zettel-workspace-test-slack-channel-completion--channels))
      (should (cl-some (lambda (m) (string-match-p "slack-channel-completion.answered.*outcome=pending" m))
                       logged)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-off-completes-nothing ()
  "An off answer leaves no channels to complete, and is logged."
  (zettel-workspace-test-slack-channel-completion--with
      '(:response (:arm :success :value (:arm :off :value nil)))
    ;; Arrange
    (setq zettel-workspace--slack-channel-completion-channels
          zettel-workspace-test-slack-channel-completion--channels)
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should (null zettel-workspace--slack-channel-completion-channels))
      (should (cl-some (lambda (m) (string-match-p "slack-channel-completion.answered.*outcome=off" m))
                       logged)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-read-failure-is-warned ()
  "A failed read is logged at WARN with its detail and leaves the channels."
  (zettel-workspace-test-slack-channel-completion--with
      '(:response (:arm :error :value (:cause (:arm :read-failed :value (:detail "gns exited 1")))))
    ;; Arrange
    (setq zettel-workspace--slack-channel-completion-channels
          zettel-workspace-test-slack-channel-completion--channels)
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should (equal zettel-workspace--slack-channel-completion-channels
                     zettel-workspace-test-slack-channel-completion--channels))
      (should (cl-some (lambda (m) (string-match-p "slack-channel-completion.read-failed ws=ws-1 detail=\"gns exited 1\"" m))
                       warned)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-transport-failure-is-warned ()
  "A daemon that cannot be reached is logged at WARN and leaves the channels."
  (zettel-workspace-test-slack-channel-completion--with '(:failure (:reason timeout))
    (let ((warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should-not zettel-workspace--slack-channel-completion-channels)
      (should (cl-some (lambda (m) (string-match-p "slack-channel-completion.transport-failure ws=ws-1" m))
                       warned)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-no-connection-asks-nothing ()
  "With no connection nothing is asked, and the skip is logged."
  (zettel-workspace-test-slack-channel-completion--with nil
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-conn-or-primary) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-slack-channel-completion-refresh "ws-1"))
      ;; Assert
      (should-not zettel-workspace-test-slack-channel-completion--requests)
      (should (cl-some (lambda (m) (string-match-p "refresh-skipped ws=ws-1 reason=no-connection" m))
                       logged)))))

(ert-deftest zettel-workspace-test-slack-channel-completion-unknown-arm-is-an-error ()
  "A response arm this file does not know is logged at ERROR."
  (let ((errors nil))
    (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
      ;; Act
      (zettel-workspace--slack-channel-completion-answered "ws-1" '(:arm :surprise :value nil)))
    ;; Assert
    (should (cl-some (lambda (m) (string-match-p "unknown-response-arm ws=ws-1 arm=:surprise" m))
                     errors))))

;;;; ---- Marking known channels ----

(defun zettel-workspace-test-slack-channel-completion--marked ()
  "Return the texts of the composer's known-channel marks, in order."
  (mapcar (lambda (ov) (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
          (sort (cl-remove-if-not (lambda (ov) (overlay-get ov 'zettel-workspace-slack-channel-completion-known))
                                  (overlays-in (point-min) (point-max)))
                (lambda (a b) (< (overlay-start a) (overlay-start b))))))

(ert-deftest zettel-workspace-test-slack-channel-completion-marks-a-known-channel ()
  "A typed hash word naming a known channel is marked; an unknown one is not."
  (zettel-workspace-test-slack-channel-completion--with nil
    ;; Arrange
    (setq zettel-workspace--slack-channel-completion-channels
          zettel-workspace-test-slack-channel-completion--channels)
    (add-hook 'after-change-functions #'zettel-workspace--slack-channel-completion-on-change nil t)
    ;; Act
    (insert "post in #general and #nowhere, or (#random).")
    ;; Assert
    (should (equal (zettel-workspace-test-slack-channel-completion--marked) '("#general" "#random")))))

(ert-deftest zettel-workspace-test-slack-channel-completion-new-channels-re-mark-the-composer ()
  "Channels arriving after the text was typed mark it."
  (zettel-workspace-test-slack-channel-completion--with
      (list :response (zettel-workspace-test-slack-channel-completion--listed
                       zettel-workspace-test-slack-channel-completion--channels))
    ;; Arrange
    (insert "post in #general")
    ;; Act
    (zettel-workspace-slack-channel-completion-refresh "ws-1")
    ;; Assert
    (should (equal (zettel-workspace-test-slack-channel-completion--marked) '("#general")))))

(provide 'test-slack-channel-completion)
;;; test-slack-channel-completion.el ends here
