;;; test-daemon-link.el --- ERT tests for Zettel daemon-link.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-daemon-link.el -f ert-run-tests-batch-and-exit
;;
;; NOTHING IS SPAWNED AND NOTHING SLEEPS.  The transport's own `struct' is
;; real (opening a connection opens no socket — Connect exchanges each dial
;; their own), so these tests use genuine connection objects and fake only
;; the two seams daemon-link.el actually depends on: the `daemon.addr' read
;; and the `WatchDaemon' stream.  The stream stub hands its ON-PUSH and
;; ON-CLOSE back to the test, which invokes them SYNCHRONOUSLY — that is
;; what makes every arm deterministic.
;;
;; ACCEPTANCE IS EXPLICIT.  The stream stub keeps the ON-OPEN it was handed
;; and never calls it; a test calls `zettel-workspace-test-link--accept' to say
;; the daemon accepted the subscription: the headers arrive (ON-OPEN) and
;; the stream's first frame is the `elisp_current' verdict.  `zettel-workspace-test-link--connect'
;; opens AND accepts, because a standing link is most tests' arrangement;
;; `zettel-workspace-test-link--stand' opens WITHOUT accepting, which is how the
;; refused-before-acceptance cases are set up.
;;
;; Timers are captured, never scheduled: `run-with-timer' is stubbed to
;; record its callback and answer an un-armed timer object, and a test that
;; wants the next poll calls `zettel-workspace-link--reconnect-tick' itself.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Harness ----

(defvar zettel-workspace-test-link--streams nil
  "Stream records, newest first: `(:conn C :on-push F :on-close F :id N)'.")

(defvar zettel-workspace-test-link--address nil
  "The address the stubbed `daemon.addr' read answers, or nil for absent.")

(defvar zettel-workspace-test-link--addr-reads 0
  "How many times the stubbed `daemon.addr' read was called.")

(defvar zettel-workspace-test-link--timers nil
  "Captured `run-with-timer' calls, newest first: `(SECONDS . FUNCTION)'.")

(defvar zettel-workspace-test-link--logs nil
  "Captured `(LEVEL . TEXT)' log entries, newest first.")

(defvar zettel-workspace-test-link--hooks nil
  "Hook firings, newest first: `(HOOK . ARGS)'.")

(defvar zettel-workspace-test-link--elisp-build nil
  "The elisp build the stubbed `zettel-workspace-elisp-build' answers.")

(defvar zettel-workspace-test-link--reloads nil
  "Captured reloads, newest first: `(RELOAD ON-DONE)'.
The stub schedules nothing; a test finishes a reload by calling ON-DONE.
A RELOAD naming the root \"/other/\" is refused, as elisp-build.el
refuses another checkout's.")

(defvar zettel-workspace-test-link--stream-counter 0
  "Monotonic id handed to each stubbed stream so tests can tell them apart.")

(defun zettel-workspace-test-link--record-hook (name)
  "Return a function recording its arguments against hook NAME."
  (lambda (&rest args)
    (push (cons name args) zettel-workspace-test-link--hooks)))

(defun zettel-workspace-test-link--logged-p (level substring)
  "Return non-nil when a LEVEL entry containing SUBSTRING was recorded."
  (seq-some (lambda (entry)
              (and (eq (car entry) level)
                   (string-search substring (cdr entry))))
            zettel-workspace-test-link--logs))

(defun zettel-workspace-test-link--stream-for (conn)
  "Return the newest stubbed stream record opened on CONN."
  (seq-find (lambda (record) (eq (plist-get record :conn) conn))
            zettel-workspace-test-link--streams))

(defmacro zettel-workspace-test-link--with-harness (&rest body)
  "Run BODY with daemon-link.el's world faked and its state reset."
  (declare (indent 0))
  `(let ((zettel-workspace-test-link--streams nil)
         (zettel-workspace-test-link--address nil)
         (zettel-workspace-test-link--addr-reads 0)
         (zettel-workspace-test-link--timers nil)
         (zettel-workspace-test-link--logs nil)
         (zettel-workspace-test-link--hooks nil)
         (zettel-workspace-test-link--stream-counter 0)
         (zettel-workspace-link--primary nil)
         (zettel-workspace-link--primary-stream nil)
         (zettel-workspace-link--successor nil)
         (zettel-workspace-link--successor-stream nil)
         (zettel-workspace-link--pending nil)
         (zettel-workspace-link--pending-stream nil)
         (zettel-workspace-link--pending-reconnect-p nil)
         (zettel-workspace-link--pending-successor nil)
         (zettel-workspace-link--pending-successor-stream nil)
         (zettel-workspace-link--serving-conns (make-hash-table :test #'equal))
         (zettel-workspace-link--verdicts (make-hash-table :test #'eq))
         (zettel-workspace-test-link--elisp-build "elisp-loaded")
         (zettel-workspace-test-link--reloads nil)
         (zettel-workspace-link--reconnect-timer nil)
         (zettel-workspace-link--reconnect-interval nil)
         (zettel-workspace-link--quiet-until-ms nil)
         (zettel-workspace-link--bounce-cause nil)
         (zettel-workspace-link--ending-conn nil)
         (zettel-workspace-link--primary-ended nil)
         (zettel-workspace-link--shared-handover nil)
         (zettel-workspace-link--promotions 0)
         (zettel-workspace-link-drain nil)
         (zettel-workspace-link--surfaced-faults (make-hash-table :test #'equal))
         (zettel-workspace-link-drain-segment nil)
         (zettel-workspace-link-no-daemon-functions nil)
         (zettel-workspace-link-daemon-gone-function nil)
         (zettel-workspace-link-up-functions nil)
         (zettel-workspace-link-down-functions nil)
         (zettel-workspace-link-handover-functions nil)
         (zettel-workspace-link-drain-functions nil)
         (zettel-workspace-link-promote-functions nil))
     (cl-letf (((symbol-function 'zettel-workspace-elisp-build)
                (lambda () zettel-workspace-test-link--elisp-build))
               ((symbol-function 'zettel-workspace-elisp-reload-handle)
                (lambda (reload &optional on-done)
                  (push (list reload on-done) zettel-workspace-test-link--reloads)
                  (not (equal (plist-get reload :module-root) "/other/"))))
               ((symbol-function 'zettel-workspace-connect-read-daemon-addr)
                (lambda ()
                  (setq zettel-workspace-test-link--addr-reads
                        (1+ zettel-workspace-test-link--addr-reads))
                  zettel-workspace-test-link--address))
               ((symbol-function 'zettel-workspace-rpc-watch-daemon)
                (lambda (conn on-push on-close &optional on-open)
                  (setq zettel-workspace-test-link--stream-counter
                        (1+ zettel-workspace-test-link--stream-counter))
                  (let ((record (list :conn conn :on-push on-push :on-close on-close
                                      :on-open on-open
                                      :id zettel-workspace-test-link--stream-counter)))
                    (push record zettel-workspace-test-link--streams)
                    record)))
               ((symbol-function 'run-with-timer)
                (lambda (seconds _repeat function &rest _args)
                  (push (cons seconds function) zettel-workspace-test-link--timers)
                  (timer-create)))
               ((symbol-function 'zettel-workspace--emit-log)
                (lambda (_ws fmt &rest args)
                  (push (cons :log (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-link--logs)))
               ((symbol-function 'zettel-workspace--emit-info)
                (lambda (_ws fmt &rest args)
                  (push (cons :info (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-link--logs)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (_ws fmt &rest args)
                  (push (cons :warn (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-link--logs)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (_ws fmt &rest args)
                  (push (cons :error (zettel-workspace-log-site-render fmt args)) zettel-workspace-test-link--logs))))
       ,@body)))

(defun zettel-workspace-test-link--stand (address)
  "Open a link against ADDRESS WITHOUT the daemon accepting it.
Returns the pending connection, or nil when the open itself failed."
  (setq zettel-workspace-test-link--address address)
  (zettel-workspace-link-connect))

(defun zettel-workspace-test-link--accept (conn)
  "Say the daemon ACCEPTED the `WatchDaemon' subscription standing on CONN.
Its headers arrive, then its `elisp_current' verdict."
  (let ((on-open (plist-get (zettel-workspace-test-link--stream-for conn) :on-open)))
    (should on-open)
    (funcall on-open)
    (zettel-workspace-test-link--push
     conn (list :arm :elisp-current
                :value (list :build zettel-workspace-test-link--elisp-build)))))

(defun zettel-workspace-test-link--verdict-stale (conn &optional root)
  "Deliver CONN\='s stale verdict: its headers, then a `reload_elisp' to \"fresh\".
ROOT is the reload\='s module root, \"/ours/\" unless given."
  (funcall (plist-get (zettel-workspace-test-link--stream-for conn) :on-open))
  (zettel-workspace-test-link--push
   conn (list :arm :reload-elisp
              :value (list :module-root (or root "/ours/") :build "fresh"))))

(defun zettel-workspace-test-link--finish-reload (&optional loaded)
  "Finish the newest captured reload, leaving this Emacs at LOADED.
LOADED defaults to the build the reload pushed."
  (let* ((reload (car zettel-workspace-test-link--reloads))
         (build (plist-get (car reload) :build)))
    (setq zettel-workspace-test-link--elisp-build (or loaded build))
    (funcall (cadr reload) t)))

(defun zettel-workspace-test-link--connect (address)
  "Stand a link against ADDRESS, accept it, and return the primary connection.
The two steps are separate in production — a spawn is not an acceptance —
so they are separate here, and this is the both-of-them convenience."
  (let ((conn (zettel-workspace-test-link--stand address)))
    (when conn (zettel-workspace-test-link--accept conn))
    zettel-workspace-link--primary))

(defun zettel-workspace-test-link--push (conn push)
  "Deliver PUSH to the stubbed `WatchDaemon' stream standing on CONN."
  (funcall (plist-get (zettel-workspace-test-link--stream-for conn) :on-push) push))

(defun zettel-workspace-test-link--close (conn outcome)
  "Close the stubbed `WatchDaemon' stream on CONN with OUTCOME."
  (funcall (plist-get (zettel-workspace-test-link--stream-for conn) :on-close) outcome))

(defun zettel-workspace-test-link--accept-pending ()
  "Accept whatever primary connection is currently pending acceptance."
  (should zettel-workspace-link--pending)
  (zettel-workspace-test-link--accept zettel-workspace-link--pending))

(defun zettel-workspace-test-link--announce-successor (conn address)
  "Announce a successor at ADDRESS on CONN and let it be ACCEPTED.
Returns the successor connection, which is nil until acceptance — that
gate is the point, so it is exercised here rather than bypassed."
  (zettel-workspace-test-link--push
   conn (list :arm :shutdown-announced
              :value (zettel-workspace-test-link--announcement :address address)))
  (when zettel-workspace-link--pending-successor
    (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor))
  (zettel-workspace-link-successor))

(defun zettel-workspace-test-link--announcement (&rest overrides)
  "Return a `shutdown_announced' value plist, with OVERRIDES applied."
  (let ((base (list :address nil
                    :cause (list :arm :self-merge-rollout :value nil)
                    :expected-outage-ms 4000
                    :minted-at-ms 1000)))
    (while overrides
      (setq base (plist-put base (pop overrides) (pop overrides))))
    base))

;;;; ---- Connecting ----

(ert-deftest zettel-workspace-test-link-connect-absent-address-runs-no-daemon-hook ()
  "An absent `daemon.addr' is the legal no-daemon state: cold start is asked."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    ;; Act
    (let ((conn (zettel-workspace-test-link--connect nil)))
      ;; Assert
      (should (null conn))
      (should (equal (assq :no-daemon zettel-workspace-test-link--hooks) '(:no-daemon))))))

(ert-deftest zettel-workspace-test-link-connect-in-an-editor-without-the-gui-stands-no-link ()
  "An Emacs that cannot host the gui never dials the daemon, even one that answers."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
        ;; Assert
        (should (null conn))
        (should (null zettel-workspace-link--pending))
        (should (= 0 zettel-workspace-test-link--addr-reads))))))

(ert-deftest zettel-workspace-test-link-connect-in-an-editor-without-the-gui-runs-no-no-daemon-hook ()
  "The refusal is not the no-daemon state, so cold start is never asked."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-test-link--stand nil)
      ;; Assert
      (should (null (assq :no-daemon zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-connect-in-an-editor-without-the-gui-is-recorded-at-error ()
  "The refused link is on the record, naming the capability this Emacs lacks."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-test-link--stand "127.0.0.1:9001")
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.frontend.link-refused operation=link-connect missing=:xwidget")))))

(ert-deftest zettel-workspace-test-link-connect-absent-address-runs-no-up-hook ()
  "No daemon means no link, so the up hooks must not fire."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              (zettel-workspace-test-link--record-hook :up))
    ;; Act
    (zettel-workspace-test-link--connect nil)
    ;; Assert
    (should (null (assq :up zettel-workspace-test-link--hooks)))))

(ert-deftest zettel-workspace-test-link-connect-runs-up-hook-with-the-connection ()
  "A standing `WatchDaemon' stream IS the link being up."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              (zettel-workspace-test-link--record-hook :up))
    ;; Act
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Assert
      (should (equal (cdr (assq :up zettel-workspace-test-link--hooks)) (list conn))))))

(ert-deftest zettel-workspace-test-link-serving-conn-answers-the-primary-at-its-address ()
  "A serving daemon that is the primary is reached on the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((primary (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act / Assert
      (should (eq (zettel-workspace-link-serving-conn "127.0.0.1:9001") primary)))))

(ert-deftest zettel-workspace-test-link-serving-conn-opens-one-for-another-daemon ()
  "A serving daemon the link does not stand on gets a connection of its own."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (let ((conn (zettel-workspace-link-serving-conn "127.0.0.1:6666")))
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address conn) "127.0.0.1:6666")))))

(ert-deftest zettel-workspace-test-link-serving-conn-keeps-the-connection-it-opened ()
  "Asking twice for one serving daemon answers the same connection."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (let ((first (zettel-workspace-link-serving-conn "127.0.0.1:6666")))
      ;; Assert
      (should (eq (zettel-workspace-link-serving-conn "127.0.0.1:6666") first)))))

(ert-deftest zettel-workspace-test-link-serving-conn-drops-a-connection-left-with-no-stream ()
  "A kept connection no stream stands on is dropped at the next lookup."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-link-serving-conn "127.0.0.1:6666")
    ;; Act
    (zettel-workspace-link-serving-conn "127.0.0.1:5555")
    ;; Assert
    (should-not (gethash "127.0.0.1:6666" zettel-workspace-link--serving-conns))))

(ert-deftest zettel-workspace-test-link-serving-conn-keeps-a-connection-a-stream-stands-on ()
  "A kept connection a workspace's stream stands on is kept."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-link-serving-conn "127.0.0.1:6666")))
      (setf (zettel-workspace-connect-connection-streams conn) (list 'stream))
      ;; Act
      (zettel-workspace-link-serving-conn "127.0.0.1:5555")
      ;; Assert
      (should (eq (gethash "127.0.0.1:6666" zettel-workspace-link--serving-conns) conn)))))

(ert-deftest zettel-workspace-test-link-connect-records-the-primary ()
  "The connection the link stands on is the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange / Act
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Assert
      (should (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-connect-reports-up ()
  "`zettel-workspace-link-up-p' answers for a live primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-link-up-p))))

(ert-deftest zettel-workspace-test-link-live-answers-the-accepted-primary ()
  "The live daemon a lost workspace follows is the accepted primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act / Assert
      (should (eq (zettel-workspace-link-live) conn)))))

(ert-deftest zettel-workspace-test-link-live-is-nil-with-no-link ()
  "No link standing is no live daemon: the caller waits on the link-up edge."
  (zettel-workspace-test-link--with-harness
    ;; Act / Assert
    (should (null (zettel-workspace-link-live)))))

(ert-deftest zettel-workspace-test-link-live-is-nil-on-a-closed-primary ()
  "A primary whose connection is closed is not a daemon anyone may follow."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (setf (zettel-workspace-connect-connection-alive-p conn) nil)
      ;; Act / Assert
      (should (null (zettel-workspace-link-live))))))

(ert-deftest zettel-workspace-test-link-newest-answers-the-live-primary ()
  "With no handover standing, a daemon-wide call goes to the live primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act / Assert
      (should (eq (zettel-workspace-link-newest) conn)))))

(ert-deftest zettel-workspace-test-link-newest-is-nil-with-no-link ()
  "No link standing is no daemon to take a daemon-wide call."
  (zettel-workspace-test-link--with-harness
    ;; Act / Assert
    (should (null (zettel-workspace-link-newest)))))

(ert-deftest zettel-workspace-test-link-newest-answers-the-accepted-successor ()
  "Mid-handover a daemon-wide call goes to the accepted successor, not the leaving
primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      ;; Act
      (let ((got (zettel-workspace-link-newest)))
        ;; Assert
        (should (eq got successor))
        (should (eq (zettel-workspace-link-live) conn))))))

(ert-deftest zettel-workspace-test-link-newest-is-nil-while-the-successor-is-pending ()
  "A successor announced but not accepted yet takes nothing, and the leaving
primary neither."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-successor-at "127.0.0.1:9100")
    ;; Act
    (let ((got (zettel-workspace-link-newest)))
      ;; Assert
      (should (zettel-workspace-link-successor-pending-p))
      (should (null got)))))

(ert-deftest zettel-workspace-test-link-newest-is-nil-on-a-departing-primary ()
  "A primary whose link carried its planned ending takes no daemon-wide call."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
      ;; Act
      (let ((got (zettel-workspace-link-newest)))
        ;; Assert
        (should (eq (zettel-workspace-link-live) conn))
        (should (null got))))))

(ert-deftest zettel-workspace-test-link-newest-answers-the-promoted-successor ()
  "Once the handover completes the promoted successor is the newest daemon."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      (zettel-workspace-test-link--close conn '(:ended))
      ;; Act
      (let ((got (zettel-workspace-link-newest)))
        ;; Assert
        (should (eq (zettel-workspace-link-live) successor))
        (should (eq got successor))))))

(ert-deftest zettel-workspace-test-link-connect-is-idempotent-while-up ()
  "A second connect while the link stands opens no second stream."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-connect)
    ;; Assert
    (should (= (length zettel-workspace-test-link--streams) 1))))

(ert-deftest zettel-workspace-test-link-connect-closes-the-connection-when-the-stream-refuses ()
  "A `WatchDaemon' that will not stand leaves no half-open connection."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9001")
    ;; Act
    (let (closed)
      (cl-letf (((symbol-function 'zettel-workspace-rpc-watch-daemon)
                 (lambda (&rest _) (error "no route to daemon")))
                ((symbol-function 'zettel-workspace-connect-close)
                 (lambda (conn) (setq closed conn))))
        (should (null (zettel-workspace-link-connect))))
      ;; Assert
      (should closed))))

(ert-deftest zettel-workspace-test-link-teardown-drops-the-primary ()
  "Teardown is the client-side close and leaves nothing standing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-teardown)
    ;; Assert
    (should (null (zettel-workspace-link-primary)))))

;;;; ---- The link dying ----

(ert-deftest zettel-workspace-test-link-cancelled-close-is-not-a-death ()
  "A client cancel is the graceful close and fires no down hooks."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:cancelled))
      ;; Assert
      (should (null (assq :down zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-error-close-runs-the-down-hook ()
  "A producer-side failure on the standing stream IS the link going down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (equal (cdr (assq :down zettel-workspace-test-link--hooks)) (list conn))))))

(ert-deftest zettel-workspace-test-link-ended-close-is-a-failure-for-a-standing-stream ()
  "A standing stream the producer ENDS is a transport failure, not a close."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:ended))
      ;; Assert
      (should (assq :down zettel-workspace-test-link--hooks)))))

(defun zettel-workspace-test-link--end-planned (conn)
  "Deliver the planned ending on CONN's `WatchDaemon' stream, then its clean end."
  (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
  (zettel-workspace-test-link--close conn '(:ended)))

(ert-deftest zettel-workspace-test-link-ending-push-is-recorded-at-info ()
  "The planned-ending frame itself is on the record, at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.stream-ending")))))

(ert-deftest zettel-workspace-test-link-planned-end-is-recorded-at-info ()
  "A clean end after the planned ending takes the link down at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.down-planned")))))

(ert-deftest zettel-workspace-test-link-planned-end-writes-no-warning ()
  "A planned end never writes the unannounced link-down WARNING."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should-not (zettel-workspace-test-link--logged-p :warn "elisp.link.down")))))

(ert-deftest zettel-workspace-test-link-planned-end-runs-the-down-hook ()
  "A planned end takes the same walk as a loss: the down hooks run."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should (equal (cdr (assq :down zettel-workspace-test-link--hooks)) (list conn))))))

(ert-deftest zettel-workspace-test-link-ending-p-answers-the-connection-that-carried-the-ending ()
  "A connection whose `WatchDaemon' carried the ending reads as ending."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
      ;; Assert
      (should (zettel-workspace-link-ending-p conn)))))

(ert-deftest zettel-workspace-test-link-ending-p-is-nil-without-the-ending ()
  "A connection whose daemon said nothing of an ending does not read as ending."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (let ((ending (zettel-workspace-link-ending-p conn)))
        ;; Assert
        (should-not ending)))))

(ert-deftest zettel-workspace-test-link-departing-p-answers-a-live-daemon-whose-link-carried-the-ending ()
  "A live daemon whose `WatchDaemon' carried the ending is departing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
      ;; Act
      (let ((departing (zettel-workspace-link-departing-p conn)))
        ;; Assert
        (should departing)))))

(ert-deftest zettel-workspace-test-link-departing-p-answers-a-planned-end-on-the-live-daemon ()
  "A consumer stream that ended planned on the live daemon makes it departing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (let ((departing (zettel-workspace-link-departing-p conn conn)))
        ;; Assert
        (should departing)))))

(ert-deftest zettel-workspace-test-link-departing-p-ignores-a-planned-end-on-another-daemon ()
  "A planned end on some other daemon says nothing about the live one."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((live (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (other (zettel-workspace-connect-open "127.0.0.1:9002")))
      ;; Act
      (let ((departing (zettel-workspace-link-departing-p live other)))
        ;; Assert
        (should-not departing)))))

(ert-deftest zettel-workspace-test-link-planned-end-tells-the-down-hook-it-was-planned ()
  "A down hook run for an announced ending reads
`zettel-workspace-link-down-planned' set."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (seen :unset))
      (add-hook 'zettel-workspace-link-down-functions
                (lambda (_conn) (setq seen zettel-workspace-link-down-planned)))
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should (eq seen t)))))

(ert-deftest zettel-workspace-test-link-unannounced-death-tells-the-down-hook-it-was-not-planned ()
  "A down hook run for a death with no ending frame reads the flag nil."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (seen :unset))
      (add-hook 'zettel-workspace-link-down-functions
                (lambda (_conn) (setq seen zettel-workspace-link-down-planned)))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null seen)))))

(ert-deftest zettel-workspace-test-link-planned-flag-is-unbound-after-the-down-hooks ()
  "The planned flag is bound around the down hooks only, never left set."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should (null zettel-workspace-link-down-planned)))))

(ert-deftest zettel-workspace-test-link-planned-end-schedules-a-reconnect ()
  "A planned end arms the reconnect poll that resolves the live daemon."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (setq zettel-workspace-test-link--timers nil)
      ;; Act
      (zettel-workspace-test-link--end-planned conn)
      ;; Assert
      (should zettel-workspace-test-link--timers))))

(ert-deftest zettel-workspace-test-link-error-after-ending-is-still-a-warning ()
  "A transport error after the ending is unannounced: only a CLEAN end is planned."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push conn '(:arm :ending :value nil))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :warn "elisp.link.down")))))

(ert-deftest zettel-workspace-test-link-death-schedules-a-reconnect ()
  "The link going down arms the reconnect poll."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (setq zettel-workspace-test-link--timers nil)
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (eq (cdar zettel-workspace-test-link--timers)
                  #'zettel-workspace-link--reconnect-tick)))))

(ert-deftest zettel-workspace-test-link-death-clears-the-primary ()
  "A dead link holds no connection: nothing may be sent over a corpse."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (zettel-workspace-link-primary))))))

;;;; ---- The reconnect loop ----

(ert-deftest zettel-workspace-test-link-reconnect-tick-without-an-address-reschedules ()
  "No `daemon.addr' yet is not a failure: keep polling."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address nil)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (eq (cdar zettel-workspace-test-link--timers)
                #'zettel-workspace-link--reconnect-tick))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-without-an-address-starts-a-daemon ()
  "No `daemon.addr' after the link was up runs the cold start's hook: Emacs brings
one up."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    (setq zettel-workspace-test-link--address nil)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (assq :no-daemon zettel-workspace-test-link--hooks))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-in-an-editor-without-the-gui-dials-nothing ()
  "An Emacs that cannot host the gui never redials, even a daemon that answers."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002"
          zettel-workspace-link-daemon-gone-function #'ignore)
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-link--reconnect-tick)
      ;; Assert
      (should-not zettel-workspace-link--pending)
      (should-not zettel-workspace-test-link--streams))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-in-an-editor-without-the-gui-ends-the-loop ()
  "The refused tick arms no further poll, so the refusal is not repeated forever."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-link--reconnect-tick)
      ;; Assert
      (should-not zettel-workspace-test-link--timers)
      (should-not (zettel-workspace-link-held-p)))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-in-an-editor-without-the-gui-is-recorded-at-error ()
  "The refused redial is on the record, naming the capability this Emacs lacks."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    (let ((zettel-workspace--frontend-missing :xwidget))
      ;; Act
      (zettel-workspace-link--reconnect-tick)
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.frontend.link-refused operation=link-reconnect missing=:xwidget")))))

;;;; ---- What the link holds ----

(ert-deftest zettel-workspace-test-link-held-p-is-nil-with-nothing-standing ()
  "A fresh link holds nothing."
  (zettel-workspace-test-link--with-harness
    ;; Act / Assert
    (should-not (zettel-workspace-link-held-p))))

(ert-deftest zettel-workspace-test-link-held-p-sees-an-accepted-primary ()
  "An accepted primary is held."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act / Assert
    (should (zettel-workspace-link-held-p))))

(ert-deftest zettel-workspace-test-link-held-p-sees-a-dial-awaiting-its-verdict ()
  "A pending dial is held: its acceptance would bring the roster."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Act / Assert
    (should zettel-workspace-link--pending)
    (should (zettel-workspace-link-held-p))))

(ert-deftest zettel-workspace-test-link-held-p-sees-an-armed-reconnect-loop ()
  "An armed reconnect loop is held: its next tick would dial."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link--reconnect-timer (timer-create))
    ;; Act / Assert
    (should (zettel-workspace-link-held-p))))

(ert-deftest zettel-workspace-test-link-held-p-is-nil-after-teardown ()
  "Teardown leaves nothing held."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-teardown)
    ;; Assert
    (should-not (zettel-workspace-link-held-p))))

;;;; ---- A daemon that died is not waited for ----

(ert-deftest zettel-workspace-test-link-reconnect-tick-starts-a-daemon-when-the-addressed-one-is-gone ()
  "A `daemon.addr' naming a daemon whose boot claim is free runs the cold start."
  (zettel-workspace-test-link--with-harness
    ;; Arrange: the address of a daemon that crashed.
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    (setq zettel-workspace-test-link--address "127.0.0.1:9002"
          zettel-workspace-link-daemon-gone-function #'always)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert: no dial of the dead address, the cold start run, the poll kept.
    (should (assq :no-daemon zettel-workspace-test-link--hooks))
    (should-not zettel-workspace-test-link--streams)
    (should (eq (cdar zettel-workspace-test-link--timers) #'zettel-workspace-link--reconnect-tick))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-abandons-a-pending-dial-to-a-gone-daemon ()
  "A dial still pending when the daemon is found gone is closed, then the cold
start runs."
  (zettel-workspace-test-link--with-harness
    ;; Arrange: a pending dial, then the daemon's claim found free.
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    (zettel-workspace-link--reconnect-tick)
    (should zettel-workspace-link--pending)
    (setq zettel-workspace-link-daemon-gone-function #'always)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should-not zettel-workspace-link--pending)
    (should (assq :no-daemon zettel-workspace-test-link--hooks))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-dials-a-live-daemon ()
  "A daemon whose claim is held is dialed, never cold-started over."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-no-daemon-functions
              (zettel-workspace-test-link--record-hook :no-daemon))
    (setq zettel-workspace-test-link--address "127.0.0.1:9002"
          zettel-workspace-link-daemon-gone-function #'ignore)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should zettel-workspace-link--pending)
    (should-not (assq :no-daemon zettel-workspace-test-link--hooks))))

(ert-deftest zettel-workspace-test-link-a-gone-daemon-is-recorded-at-warn ()
  "Finding the daemon gone is recorded loudly."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002"
          zettel-workspace-link-daemon-gone-function #'always)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (cl-some (lambda (entry) (string-match-p "elisp.link.reconnect-daemon-gone" (format "%S" entry)))
                     zettel-workspace-test-link--logs))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-restores-the-link ()
  "An address that appears is dialed and the up hooks run again."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              (zettel-workspace-test-link--record-hook :up))
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    (zettel-workspace-test-link--accept-pending)
    ;; Assert
    (should (equal (cdr (assq :up zettel-workspace-test-link--hooks))
                   (list (zettel-workspace-link-primary))))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-honors-the-quiet-window ()
  "A plain bounce's announced outage is WAITED OUT, not polled through."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link--quiet-until-ms (+ (zettel-workspace--now-unix-ms) 60000)
          zettel-workspace-test-link--address "127.0.0.1:9002"
          zettel-workspace-test-link--addr-reads 0)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (= zettel-workspace-test-link--addr-reads 0))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-polls-once-the-quiet-window-passed ()
  "An elapsed quiet window releases the poll."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link--quiet-until-ms (- (zettel-workspace--now-unix-ms) 1)
          zettel-workspace-test-link--address "127.0.0.1:9002")
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    (zettel-workspace-test-link--accept-pending)
    ;; Assert
    (should (zettel-workspace-link-up-p))))

(ert-deftest zettel-workspace-test-link-reconnect-backs-off-toward-the-ceiling ()
  "Repeated failed polls widen the interval instead of hammering at 1 Hz."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address nil)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (> (car (nth 0 zettel-workspace-test-link--timers))
               (car (nth 1 zettel-workspace-test-link--timers))))))

(ert-deftest zettel-workspace-test-link-reconnect-interval-never-exceeds-the-ceiling ()
  "The backoff is bounded by
`zettel-workspace-link-reconnect-max-interval-seconds'."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address nil)
    ;; Act
    (dotimes (_ 10) (zettel-workspace-link--reconnect-tick))
    ;; Assert
    (should (<= (car (car zettel-workspace-test-link--timers))
                zettel-workspace-link-reconnect-max-interval-seconds))))

;;;; ---- The handover ----

(ert-deftest zettel-workspace-test-link-announcement-with-address-attaches-a-successor ()
  "An address on the announcement means a successor is already listening."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                     "127.0.0.1:9100")))))

(ert-deftest zettel-workspace-test-link-announcement-with-address-keeps-the-old-connection ()
  "DUAL ATTACH: the old daemon still serves every workspace it has not released."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Assert
      (should (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-announcement-with-address-runs-the-handover-hook ()
  "The handover hook receives BOTH connections, old first."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-handover-functions
                (zettel-workspace-test-link--record-hook :handover))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Assert
      (should (equal (cdr (assq :handover zettel-workspace-test-link--hooks))
                     (list conn (zettel-workspace-link-successor)))))))

(ert-deftest zettel-workspace-test-link-repeated-announcement-attaches-once ()
  "A re-announced handover is idempotent, never a second connection."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (push (list :arm :shutdown-announced
                       :value (zettel-workspace-test-link--announcement
                               :address "127.0.0.1:9100"))))
      (zettel-workspace-test-link--push conn push)
      ;; Act
      (zettel-workspace-test-link--push conn push)
      ;; Assert
      (should (= (length zettel-workspace-test-link--streams) 2)))))

(ert-deftest zettel-workspace-test-link-old-stream-closing-after-a-handover-promotes ()
  "The old daemon dropping its stream is the handover completing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (let ((successor (zettel-workspace-link-successor)))
        ;; Act
        (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
        ;; Assert
        (should (eq (zettel-workspace-link-primary) successor))))))

(ert-deftest zettel-workspace-test-link-shared-handover-redials-its-own-address-and-promotes ()
  "On one shared address, the incumbent's end dials it afresh and promotes.
Nothing goes down: the daemon that accepts the address next is promoted."
  (zettel-workspace-test-link--with-harness
    ;; Arrange: the stand-down names the primary's own address.
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
      (add-hook 'zettel-workspace-link-promote-functions (zettel-workspace-test-link--record-hook :promote))
      ;; Act: the incumbent ends, and the next daemon accepts the redial.
      (zettel-workspace-test-link--close conn '(:ended))
      (let ((redial zettel-workspace-link--pending-successor))
        (should redial)
        (should (equal (zettel-workspace-connect-connection-address redial) "127.0.0.1:9001"))
        (zettel-workspace-test-link--accept redial)
        ;; Assert
        (should (eq (zettel-workspace-link-primary) redial))
        (should (assq :promote zettel-workspace-test-link--hooks))
        (should-not (assq :down zettel-workspace-test-link--hooks))
        (should-not zettel-workspace-link--shared-handover)
        (should (zettel-workspace-test-link--logged-p :info "elisp.link.shared-handover-redial"))))))

(ert-deftest zettel-workspace-test-link-an-end-with-no-shared-handover-still-goes-down ()
  "Without a stand-down naming the primary's address, an end is the link down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (assq :down zettel-workspace-test-link--hooks))
      (should-not zettel-workspace-link--pending-successor))))

(ert-deftest zettel-workspace-test-link-promotion-runs-no-down-hook ()
  "Nothing was lost in a promotion: the workspaces were already adopted."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (assq :down zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-promotion-runs-no-up-hook ()
  "A promotion re-registers nothing: registration already happened on adopt."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-up-functions
                (zettel-workspace-test-link--record-hook :up))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (assq :up zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-promotion-clears-the-successor ()
  "After a promotion there is no successor: the handover is over."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (zettel-workspace-link-successor))))))

(defvar zettel-workspace-test-link--containment-ran nil
  "Set by `zettel-workspace-test-link--second-consumer' when it actually runs.")

(defun zettel-workspace-test-link--failing-consumer (&rest _args)
  "A hook consumer that signals, standing in for any module that errors."
  (error "consumer blew up"))

(defun zettel-workspace-test-link--second-consumer (&rest _args)
  "The consumer registered BEHIND the failing one."
  (setq zettel-workspace-test-link--containment-ran t))

;;;; ---- Hook containment ----

(ert-deftest zettel-workspace-test-link-hook-consumer-error-does-not-cancel-the-rest ()
  "A signaling consumer must not take the consumers behind it down with it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-link--containment-ran nil))
      (add-hook 'zettel-workspace-link-up-functions
                #'zettel-workspace-test-link--failing-consumer)
      (add-hook 'zettel-workspace-link-up-functions
                #'zettel-workspace-test-link--second-consumer t)
      ;; Act
      (zettel-workspace-test-link--connect "127.0.0.1:9001")
      ;; Assert
      (should zettel-workspace-test-link--containment-ran))))

(ert-deftest zettel-workspace-test-link-hook-consumer-error-is-recorded ()
  "Containment is not swallowing: the failure is recorded at ERROR."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              #'zettel-workspace-test-link--failing-consumer)
    ;; Act
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p
             :error "elisp.link.hook-consumer-failed"))))

(ert-deftest zettel-workspace-test-link-hook-consumer-error-names-the-hook ()
  "The record names WHICH hook run failed, so the seam is identifiable."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              #'zettel-workspace-test-link--failing-consumer)
    ;; Act
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p
             :error "hook=zettel-workspace-link-up-functions"))))

(ert-deftest zettel-workspace-test-link-hook-consumer-error-names-the-consumer ()
  "The record names the CONSUMER, so the culprit module is identifiable."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              #'zettel-workspace-test-link--failing-consumer)
    ;; Act
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p
             :error "consumer=zettel-workspace-test-link--failing-consumer"))))

(ert-deftest zettel-workspace-test-link-hook-consumer-error-carries-the-datum ()
  "The error DATUM rides the context: a bare name would not be debuggable."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions
              #'zettel-workspace-test-link--failing-consumer)
    ;; Act
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :error "consumer blew up"))))

(ert-deftest zettel-workspace-test-link-down-hook-consumer-error-is-contained ()
  "The containment is the RUNNER's, so every hook run gets it -- down too."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-link--containment-ran nil)
          (conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions
                #'zettel-workspace-test-link--failing-consumer)
      (add-hook 'zettel-workspace-link-down-functions
                #'zettel-workspace-test-link--second-consumer t)
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should zettel-workspace-test-link--containment-ran))))

(ert-deftest zettel-workspace-test-link-handover-hook-consumer-error-is-contained ()
  "A failing handover consumer must not stop the adopters behind it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-link--containment-ran nil)
          (conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-handover-functions
                #'zettel-workspace-test-link--failing-consumer)
      (add-hook 'zettel-workspace-link-handover-functions
                #'zettel-workspace-test-link--second-consumer t)
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Assert
      (should zettel-workspace-test-link--containment-ran))))

(ert-deftest zettel-workspace-test-link-hook-runner-ignores-the-buffer-local-marker ()
  "`add-hook' LOCAL appends `t\=' to mean the globals; applying it would signal."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-link--containment-ran nil))
      (setq zettel-workspace-link-up-functions
            (list #'zettel-workspace-test-link--second-consumer t))
      ;; Act
      (zettel-workspace-link--run-hook 'zettel-workspace-link-up-functions nil)
      ;; Assert
      (should zettel-workspace-test-link--containment-ran))))

(ert-deftest zettel-workspace-test-link-promotion-runs-the-promote-hook ()
  "Every stream that rode the OLD connection dies with it: consumers are told."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-promote-functions
                (zettel-workspace-test-link--record-hook :promote))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (assq :promote zettel-workspace-test-link--hooks)))))

(ert-deftest zettel-workspace-test-link-promote-hook-receives-old-and-new ()
  "The hook is handed both connections: OLD is dying, NEW is the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      (add-hook 'zettel-workspace-link-promote-functions
                (zettel-workspace-test-link--record-hook :promote))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (equal (cdr (assq :promote zettel-workspace-test-link--hooks))
                     (list conn successor))))))

(ert-deftest zettel-workspace-test-link-promotion-counts-the-promotion-epoch ()
  "Each promotion counts the epoch up, so work begun earlier can tell it passed."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (= 1 (zettel-workspace-link-promotions))))))

(ert-deftest zettel-workspace-test-link-promote-hook-reads-the-new-promotion-epoch ()
  "The epoch is counted BEFORE the promote hooks, so a walk they start reads it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (seen nil))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-promote-functions
                (lambda (_old _new) (setq seen (zettel-workspace-link-promotions))))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (equal seen 1)))))

(ert-deftest zettel-workspace-test-link-a-plain-link-down-counts-no-promotion ()
  "A link that went down with no successor promoted nothing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (= 0 (zettel-workspace-link-promotions))))))

(ert-deftest zettel-workspace-test-link-promote-hook-runs-before-the-old-close ()
  "A consumer must never be handed a NEW that is already closed underneath it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (alive nil))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-promote-functions
                (lambda (_old new)
                  (setq alive (zettel-workspace-connect-connection-alive-p new))))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should alive))))

(ert-deftest zettel-workspace-test-link-promote-hook-failure-is-contained ()
  "The promote run gets the same containment as every other hook run."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((zettel-workspace-test-link--containment-ran nil)
          (conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-promote-functions
                #'zettel-workspace-test-link--failing-consumer)
      (add-hook 'zettel-workspace-link-promote-functions
                #'zettel-workspace-test-link--second-consumer t)
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should zettel-workspace-test-link--containment-ran))))

(ert-deftest zettel-workspace-test-link-a-plain-link-down-runs-no-promote-hook ()
  "Without a successor there is no promotion: the down path is a different fact."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-promote-functions
                (zettel-workspace-test-link--record-hook :promote))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (assq :promote zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-successor-stream-loss-drops-the-successor ()
  "host.el must never adopt onto a successor that is already gone."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--close (zettel-workspace-link-successor)
                                   '(:error (:kind :transport)))
      ;; Assert
      (should (null (zettel-workspace-link-successor))))))

(ert-deftest zettel-workspace-test-link-successor-attach-failure-is-an-error ()
  "A successor that cannot be dialed is a loud failure, never a silent skip."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (cl-letf (((symbol-function 'zettel-workspace-rpc-watch-daemon)
                 (lambda (&rest _) (error "successor refused"))))
        (zettel-workspace-test-link--push
         conn (list :arm :shutdown-announced
                    :value (zettel-workspace-test-link--announcement
                            :address "127.0.0.1:9100"))))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.successor-attach-failed")))))

;;;; ---- The plain bounce ----

(ert-deftest zettel-workspace-test-link-plain-bounce-attaches-no-successor ()
  "No address means no successor exists to attach to."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement)))
      ;; Assert
      (should (null (zettel-workspace-link-successor))))))

(ert-deftest zettel-workspace-test-link-plain-bounce-sizes-the-quiet-window-from-the-instants ()
  "The quiet window ends at `minted_at_ms + expected_outage_ms', an INSTANT."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :minted-at-ms 1700000000000 :expected-outage-ms 7500)))
      ;; Assert
      (should (= zettel-workspace-link--quiet-until-ms 1700000007500)))))

(ert-deftest zettel-workspace-test-link-plain-bounce-draws-the-restarting-indicator ()
  "The indicator names the cause the daemon announced.
`self_merge_rollout' carries nothing, so the arm IS the whole phrase."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :cause (list :arm :self-merge-rollout :value nil)
                          :minted-at-ms (zettel-workspace--now-unix-ms)
                          :expected-outage-ms 60000)))
      ;; Assert
      (should (equal zettel-workspace-link-drain-segment
                     "daemon restarting (self-merge rollout)")))))

(ert-deftest zettel-workspace-test-link-bounce-indicator-names-the-scheduled-drains-reason ()
  "A `scheduled_drain' bounce names the `DrainReason' it carries.
The arm alone would read alike for every drain; the reason is the fact
the user is owed (audit finding 11)."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :cause (list :arm :scheduled-drain
                                       :value (list :reason (list :arm :deploy
                                                                  :value nil)))
                          :minted-at-ms (zettel-workspace--now-unix-ms)
                          :expected-outage-ms 60000)))
      ;; Assert
      (should (equal zettel-workspace-link-drain-segment
                     "daemon restarting (scheduled drain: deploy)")))))

(ert-deftest zettel-workspace-test-link-bounce-indicator-names-the-immediates-reason ()
  "An `immediate' bounce names the `DrainReason' it carries."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :cause (list :arm :immediate
                                       :value (list :reason (list :arm :maintenance
                                                                  :value nil)))
                          :minted-at-ms (zettel-workspace--now-unix-ms)
                          :expected-outage-ms 60000)))
      ;; Assert
      (should (equal zettel-workspace-link-drain-segment
                     "daemon restarting (immediate: maintenance)")))))

(ert-deftest zettel-workspace-test-link-bounce-indicator-carries-the-operators-note ()
  "The `operator' reason\='s own NOTE reaches the indicator verbatim.
`drain_reason.proto': the note is REQUIRED non-blank, so it is the only
text an operator-caused bounce can be described by."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :cause (list :arm :immediate
                                       :value (list :reason
                                                    (list :arm :operator
                                                          :value (list :note "cable work"))))
                          :minted-at-ms (zettel-workspace--now-unix-ms)
                          :expected-outage-ms 60000)))
      ;; Assert
      (should (equal zettel-workspace-link-drain-segment
                     "daemon restarting (immediate: cable work)")))))

(ert-deftest zettel-workspace-test-link-bounce-indicator-refuses-an-unknown-cause-arm ()
  "An unrecognized `DaemonShutdownCause' arm is logged ERROR, never drawn
as if it were understood."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement
                          :cause (list :arm :no-such-arm :value nil)
                          :minted-at-ms (zettel-workspace--now-unix-ms)
                          :expected-outage-ms 60000)))
      ;; Assert
      (should (equal zettel-workspace-link-drain-segment "daemon restarting (unknown)")))))

;;;; ---- The drain schedule ----

(ert-deftest zettel-workspace-test-link-drain-scheduled-records-the-schedule ()
  "The standing schedule is kept verbatim for every consumer."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (schedule (list :at-ms 1700000000000
                          :reason (list :arm :deploy :value nil))))
      ;; Act
      (zettel-workspace-test-link--push conn (list :arm :drain-scheduled :value schedule))
      ;; Assert
      (should (equal zettel-workspace-link-drain schedule)))))

(ert-deftest zettel-workspace-test-link-drain-scheduled-runs-the-drain-hook ()
  "Consumers learn of the schedule through the hook, with its value."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-drain-functions
                (zettel-workspace-test-link--record-hook :drain))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :drain-scheduled
                  :value (list :at-ms 1700000000000
                               :reason (list :arm :deploy :value nil))))
      ;; Assert
      (should (equal (cdr (assq :drain zettel-workspace-test-link--hooks))
                     (list zettel-workspace-link-drain))))))

(ert-deftest zettel-workspace-test-link-drain-segment-names-a-deploy ()
  "The deploy arm draws its own word."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link-drain (list :at-ms 1700000000000
                                      :reason (list :arm :deploy :value nil)))
    ;; Act
    (let ((segment (zettel-workspace-link--compute-drain-segment)))
      ;; Assert
      (should (string-suffix-p " · deploy" segment)))))

(ert-deftest zettel-workspace-test-link-drain-segment-names-maintenance ()
  "The maintenance arm draws its own word."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link-drain (list :at-ms 1700000000000
                                      :reason (list :arm :maintenance :value nil)))
    ;; Act
    (let ((segment (zettel-workspace-link--compute-drain-segment)))
      ;; Assert
      (should (string-suffix-p " · maintenance" segment)))))

(ert-deftest zettel-workspace-test-link-drain-segment-draws-the-operator-note ()
  "The operator arm carries prose, and the prose is what the banner names."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link-drain
          (list :at-ms 1700000000000
                :reason (list :arm :operator :value (list :note "kernel patch"))))
    ;; Act
    (let ((segment (zettel-workspace-link--compute-drain-segment)))
      ;; Assert
      (should (string-suffix-p " · kernel patch" segment)))))

(ert-deftest zettel-workspace-test-link-drain-segment-draws-the-deadline-clock ()
  "The segment ticks off a SHIPPED INSTANT, rendered locally."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((at-ms 1700000000000)
           (expected (format-time-string "%H:%M" (seconds-to-time (/ at-ms 1000.0)))))
      (setq zettel-workspace-link-drain (list :at-ms at-ms
                                        :reason (list :arm :deploy :value nil)))
      ;; Act
      (let ((segment (zettel-workspace-link--compute-drain-segment)))
        ;; Assert
        (should (string-prefix-p (format "drain %s" expected) segment))))))

(ert-deftest zettel-workspace-test-link-the-drain-segment-is-on-the-mode-line ()
  "The drain segment is in `global-mode-string': a segment nothing draws is a
banner nobody sees."
  ;; Act / Assert
  (should (memq 'zettel-workspace-link-drain-segment (default-value 'global-mode-string))))

(ert-deftest zettel-workspace-test-link-installing-the-indicator-twice-draws-it-once ()
  "A second install leaves exactly one copy of the segment."
  ;; Arrange
  (let ((global-mode-string (list 'zettel-workspace-link-drain-segment)))
    ;; Act
    (zettel-workspace-link-install-indicator)
    ;; Assert
    (should (= 1 (cl-count 'zettel-workspace-link-drain-segment global-mode-string)))))

(ert-deftest zettel-workspace-test-link-blank-operator-note-is-a-contract-breach ()
  "The note is REQUIRED non-blank at the request; a blank one is loud."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link-drain
          (list :at-ms 1700000000000
                :reason (list :arm :operator :value (list :note ""))))
    ;; Act
    (zettel-workspace-link--compute-drain-segment)
    ;; Assert
    (should (zettel-workspace-test-link--logged-p
             :error "elisp.link.drain-operator-note-blank"))))

(ert-deftest zettel-workspace-test-link-drain-cancelled-drops-the-schedule ()
  "Cancellation takes the banner down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :drain-scheduled
                  :value (list :at-ms 1700000000000
                               :reason (list :arm :deploy :value nil))))
      ;; Act
      (zettel-workspace-test-link--push conn (list :arm :drain-cancelled :value nil))
      ;; Assert
      (should (null zettel-workspace-link-drain-segment)))))

(ert-deftest zettel-workspace-test-link-drain-cancelled-runs-the-hook-with-nil ()
  "Nil IS the cancellation, told to every consumer."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-drain-functions
                (zettel-workspace-test-link--record-hook :drain))
      ;; Act
      (zettel-workspace-test-link--push conn (list :arm :drain-cancelled :value nil))
      ;; Assert
      (should (equal (cdr (assq :drain zettel-workspace-test-link--hooks)) (list nil))))))

(ert-deftest zettel-workspace-test-link-reload-elisp-push-reaches-the-reload-handler ()
  "A deploy's `reload_elisp' push is handed to elisp-build.el, value intact."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (handled nil))
      (cl-letf (((symbol-function 'zettel-workspace-elisp-reload-handle)
                 (lambda (reload) (push reload handled))))
        ;; Act
        (zettel-workspace-test-link--push
         conn (list :arm :reload-elisp :value '(:module-root "/r/" :build "b1"))))
      ;; Assert
      (should (equal handled '((:module-root "/r/" :build "b1")))))))

(ert-deftest zettel-workspace-test-link-a-persistent-wifi-push-is-handed-on ()
  "A `persistent_wifi' push is handed to persistent-wifi.el, value intact."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (handled nil))
      (cl-letf (((symbol-function 'zettel-workspace-persistent-wifi-handle)
                 (lambda (state) (push state handled))))
        ;; Act
        (zettel-workspace-test-link--push
         conn (list :arm :persistent-wifi :value '(:wifi nil :mode (:arm :on :value nil)))))
      ;; Assert
      (should (equal handled '((:wifi nil :mode (:arm :on :value nil))))))))

(ert-deftest zettel-workspace-test-link-a-reload-webhost-push-reloads-the-host-onto-its-build ()
  "A `reload_webhost' push reloads the host onto the build it names."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (reloaded nil))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-reload-onto)
                 (lambda (build) (push build reloaded))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :reload-webhost :value '(:build "Web2"))))
      ;; Assert
      (should (equal reloaded '("Web2"))))))

(ert-deftest zettel-workspace-test-link-a-new-thread-request-opens-the-prompt ()
  "A `new_thread_requested' push asks threads.el for the new-thread prompt."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (asked 0))
      (cl-letf (((symbol-function 'zettel-workspace-thread-requested) (lambda () (cl-incf asked))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :new-thread-requested :value nil)))
      ;; Assert
      (should (= asked 1)))))

(ert-deftest zettel-workspace-test-link-an-add-repository-request-opens-the-picker ()
  "An `add_repository_requested' push asks verbs.el for the repository picker."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (asked 0))
      (cl-letf (((symbol-function 'zettel-workspace-verbs-add-repository-requested) (lambda () (cl-incf asked))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :add-repository-requested :value nil)))
      ;; Assert
      (should (= asked 1)))))

;;;; ---- The editor events that name their workspace ----

(ert-deftest zettel-workspace-test-link-a-banner-click-reaches-the-host-with-its-ref ()
  "A `notification_clicked' push hands host.el the workspace it names."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (clicked nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-notification-clicked) (lambda (ref) (push ref clicked))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :notification-clicked :value '(:workspace (:id "w1" :dir "/w/1")))))
      ;; Assert
      (should (equal clicked '((:id "w1" :dir "/w/1")))))))

(ert-deftest zettel-workspace-test-link-a-rail-click-reaches-the-host-with-its-ref ()
  "A `select_requested' push hands host.el the workspace it names."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (clicked nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-select-requested)
                 (lambda (ref &optional _narrow-keys) (push ref clicked))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :select-requested :value '(:workspace (:id "w1" :dir "/w/1")))))
      ;; Assert
      (should (equal clicked '((:id "w1" :dir "/w/1")))))))

(ert-deftest zettel-workspace-test-link-a-rail-shift-click-hands-the-host-its-narrow-keys ()
  "A `select_requested' push carrying `narrow_keys' hands host.el the ask."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (asked nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-select-requested)
                 (lambda (_ref &optional narrow-keys) (push narrow-keys asked))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :select-requested
                                               :value '(:workspace (:id "w1" :dir "/w/1") :narrow-keys t))))
      ;; Assert
      (should (equal asked '(t))))))

(ert-deftest zettel-workspace-test-link-a-rail-plain-click-hands-the-host-no-narrow-keys ()
  "A `select_requested' push without `narrow_keys' hands host.el no ask."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (asked :unset))
      (cl-letf (((symbol-function 'zettel-workspace-host-select-requested)
                 (lambda (_ref &optional narrow-keys) (setq asked narrow-keys))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :select-requested
                                               :value '(:workspace (:id "w1" :dir "/w/1")))))
      ;; Assert
      (should (null asked)))))

(ert-deftest zettel-workspace-test-link-a-made-project-reaches-the-verbs-with-its-ref ()
  "A `project_created' push hands verbs.el the workspace it names."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (made nil))
      (cl-letf (((symbol-function 'zettel-workspace-verbs-project-created) (lambda (ref) (push ref made))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :project-created :value '(:workspace (:id "w1" :dir "/w/1")))))
      ;; Assert
      (should (equal made '((:id "w1" :dir "/w/1")))))))

(ert-deftest zettel-workspace-test-link-an-evaluation-is-answered-on-the-connection-it-came-on ()
  "An `evaluate' push hands host.el the evaluation and the stream's own connection."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (evaluated nil)
          (request '(:workspace (:id "w1" :dir "/w/1") :token (:value "t-1") :text "1")))
      (cl-letf (((symbol-function 'zettel-workspace-host-evaluate)
                 (lambda (on value) (push (list on value) evaluated))))
        ;; Act
        (zettel-workspace-test-link--push conn (list :arm :evaluate :value request)))
      ;; Assert
      (should (equal evaluated (list (list conn request)))))))

;;;; ---- The daemon's standing loud faults ----

(defun zettel-workspace-test-link--standing (&rest ids)
  "A decoded `faults_standing' push naming a failed deploy per id in IDS."
  (list :arm :faults-standing
        :value (list :faults
                     (mapcar (lambda (id)
                               (list :fault-id id
                                     :line (format "deploy failed: build %s: tsc" id)
                                     :fault '(:detail "tsc" :kind nil)
                                     :opened-at-ms 7))
                             ids))))

(defmacro zettel-workspace-test-link--echoes (&rest body)
  "Run BODY capturing `message' calls; answer the echoed lines, oldest first."
  (declare (indent 0))
  `(let ((echoed nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) echoed))))
       ,@body)
     (nreverse echoed)))

(ert-deftest zettel-workspace-test-link-a-standing-fault-is-echoed ()
  "A failed deploy the daemon tells this Emacs is one minibuffer line."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (let ((echoed (zettel-workspace-test-link--echoes
                      (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1")))))
        ;; Assert
        (should (equal echoed '("zettel: deploy failed: build f-1: tsc")))))))

(ert-deftest zettel-workspace-test-link-a-standing-fault-is-an-error-record ()
  "A failed deploy the daemon tells this Emacs is recorded at ERROR with its id."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--echoes
        (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1")))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.daemon-fault fault-id=f-1 line=\"deploy failed: build f-1: tsc\"")))))

(ert-deftest zettel-workspace-test-link-a-replayed-fault-is-not-echoed-again ()
  "A resubscribe's replay of a fault already surfaced echoes nothing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--echoes
        (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1")))
      ;; Act
      (let ((echoed (zettel-workspace-test-link--echoes
                      (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1")))))
        ;; Assert
        (should (null echoed))))))

(ert-deftest zettel-workspace-test-link-a-fault-surfaced-before-a-reconnect-is-not-echoed-after-it ()
  "A fault surfaced on one link is silent when a later link replays it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange: the first link surfaces it, and the link is torn down.
    (let ((first (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--echoes
        (zettel-workspace-test-link--push first (zettel-workspace-test-link--standing "f-1")))
      (zettel-workspace-link-teardown)
      (let ((second (zettel-workspace-test-link--connect "127.0.0.1:9002")))
        ;; Act
        (let ((echoed (zettel-workspace-test-link--echoes
                        (zettel-workspace-test-link--push second (zettel-workspace-test-link--standing "f-1")))))
          ;; Assert
          (should (null echoed)))))))

(ert-deftest zettel-workspace-test-link-only-the-new-faults-of-a-set-are-echoed ()
  "Beside a fault already surfaced, only the new one reaches the minibuffer."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--echoes
        (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1")))
      ;; Act
      (let ((echoed (zettel-workspace-test-link--echoes
                      (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1" "f-2")))))
        ;; Assert
        (should (equal echoed '("zettel: deploy failed: build f-2: tsc")))))))

(ert-deftest zettel-workspace-test-link-two-new-faults-share-one-echo ()
  "A step's fault and its rollback's, told together, are one line."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (let ((echoed (zettel-workspace-test-link--echoes
                      (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing "f-1" "f-2")))))
        ;; Assert
        (should (equal echoed '("zettel: deploy failed: build f-1: tsc; deploy failed: build f-2: tsc")))))))

(ert-deftest zettel-workspace-test-link-an-empty-standing-set-echoes-nothing ()
  "The daemon saying none stands (the last fault closed) is silent."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (let ((echoed (zettel-workspace-test-link--echoes
                      (zettel-workspace-test-link--push conn (zettel-workspace-test-link--standing)))))
        ;; Assert
        (should (null echoed))))))

;;;; ---- Refusals ----

(ert-deftest zettel-workspace-test-link-unknown-push-arm-is-an-error ()
  "An arm nobody knows is a contract breach, never a silent drop."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push conn (list :arm :teleported :value nil))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.unknown-daemon-push")))))

(ert-deftest zettel-workspace-test-link-close-of-a-stale-connection-is-ignored ()
  "A connection this link no longer holds cannot take the link down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((stale (zettel-workspace-connect-open "127.0.0.1:9500")))
      (zettel-workspace-test-link--connect "127.0.0.1:9001")
      (add-hook 'zettel-workspace-link-down-functions
                (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-link--handle-close stale '(:error (:kind :transport)))
      ;; Assert
      (should (null (assq :down zettel-workspace-test-link--hooks))))))


;;;; ---- Acceptance: a spawn is not a link ----

(ert-deftest zettel-workspace-test-link-open-alone-does-not-report-up ()
  "A transport that the daemon has not accepted is not a link."
  (zettel-workspace-test-link--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Assert
    (should-not (zettel-workspace-link-up-p))))

(ert-deftest zettel-workspace-test-link-open-alone-records-no-primary ()
  "The primary is set from acceptance and from nowhere else."
  (zettel-workspace-test-link--with-harness
    ;; Arrange / Act
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Assert
    (should (null (zettel-workspace-link-primary)))))

(ert-deftest zettel-workspace-test-link-open-alone-runs-no-up-hook ()
  "Registering a fleet against an unanswered connection would send it nowhere."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
    ;; Act
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Assert
    (should (null (assq :up zettel-workspace-test-link--hooks)))))

(ert-deftest zettel-workspace-test-link-acceptance-runs-the-up-hook ()
  "The daemon accepting the watch is what runs the up hooks."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--accept conn)
      ;; Assert
      (should (equal (cdr (assq :up zettel-workspace-test-link--hooks)) (list conn))))))

(ert-deftest zettel-workspace-test-link-acceptance-reports-up ()
  "After acceptance the link stands."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--accept conn)
      ;; Assert
      (should (zettel-workspace-link-up-p)))))

(ert-deftest zettel-workspace-test-link-connect-while-pending-opens-no-second-transport ()
  "A second connect while one waits to be accepted would orphan a curl."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-connect)
    ;; Assert
    (should (= (length zettel-workspace-test-link--streams) 1))))

(ert-deftest zettel-workspace-test-link-death-before-acceptance-runs-no-down-hook ()
  "A link that was never up cannot go down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null (assq :down zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-death-before-acceptance-schedules-a-reconnect ()
  "A refused open goes straight back to the poll."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (eq (cdar zettel-workspace-test-link--timers)
                  #'zettel-workspace-link--reconnect-tick)))))

(ert-deftest zettel-workspace-test-link-death-before-acceptance-logs-open-refused ()
  "The refusal is named on the record at WARNING."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :warn "elisp.link.open-refused")))))

(ert-deftest zettel-workspace-test-link-death-before-acceptance-clears-the-pending ()
  "A refused open leaves nothing behind for the next poll to trip over."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Assert
      (should (null zettel-workspace-link--pending)))))

(ert-deftest zettel-workspace-test-link-reconnect-open-alone-does-not-report-up ()
  "The reconnect loop is keyed on acceptance exactly as the first connect is."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should-not (zettel-workspace-link-up-p))))

(ert-deftest zettel-workspace-test-link-reconnect-acceptance-logs-a-reconnect ()
  "A recovery is still distinguishable from a cold start on the record."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    (zettel-workspace-link--reconnect-tick)
    ;; Act
    (zettel-workspace-test-link--accept-pending)
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.reconnected"))))

(ert-deftest zettel-workspace-test-link-reconnect-tick-while-pending-opens-nothing ()
  "A poll that fires while a transport awaits acceptance must not race it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-test-link--address "127.0.0.1:9002")
    (zettel-workspace-link--reconnect-tick)
    ;; Act
    (zettel-workspace-link--reconnect-tick)
    ;; Assert
    (should (= (length zettel-workspace-test-link--streams) 1))))

;;;; ---- Acceptance: the stream's elisp verdict ----

(ert-deftest zettel-workspace-test-link-headers-alone-do-not-accept-the-link ()
  "The response headers say a daemon listens, not that this elisp decodes it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (funcall (plist-get (zettel-workspace-test-link--stream-for conn) :on-open))
      ;; Assert
      (should-not (zettel-workspace-link-up-p)))))

(ert-deftest zettel-workspace-test-link-current-verdict-accepts-the-link ()
  "An `elisp_current' verdict accepts the dial as the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--accept conn)
      ;; Assert
      (should (eq (zettel-workspace-link-primary) conn))
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.verdict-current address=\"127.0.0.1:9001\" build=\"elisp-loaded\"")))))

(ert-deftest zettel-workspace-test-link-stale-verdict-does-not-accept-the-link ()
  "A `reload_elisp' verdict leaves the link down, so no consumer reaches the
daemon."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--verdict-stale conn)
      ;; Assert
      (should-not (zettel-workspace-link-up-p))
      (should (null (assq :up zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-stale-verdict-reloads-the-pushed-elisp ()
  "The stale verdict's reload is handed to elisp-build.el, value intact."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--verdict-stale conn)
      ;; Assert
      (should (equal (mapcar #'car zettel-workspace-test-link--reloads)
                     '((:module-root "/ours/" :build "fresh"))))
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.verdict-stale address=\"127.0.0.1:9001\" running=\"elisp-loaded\" fresh=\"fresh\"")))))

(ert-deftest zettel-workspace-test-link-stale-streams-end-while-reloading-changes-nothing ()
  "The daemon's end of a reloading dial neither drops the dial nor polls."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      ;; Act
      (zettel-workspace-test-link--close conn '(:ended))
      ;; Assert
      (should (eq zettel-workspace-link--pending conn))
      (should (null zettel-workspace-test-link--timers))
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.reloading-stream-closed")))))

(ert-deftest zettel-workspace-test-link-reload-redials-the-primary ()
  "Once the reload ran, the same address is dialed again and that dial is pending."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (zettel-workspace-test-link--close conn '(:ended))
      ;; Act
      (zettel-workspace-test-link--finish-reload)
      ;; Assert
      (should zettel-workspace-link--pending)
      (should-not (eq zettel-workspace-link--pending conn))
      (should (zettel-workspace-connect-connection-at-p zettel-workspace-link--pending "127.0.0.1:9001"))
      (should (equal (length zettel-workspace-test-link--streams) 2)))))

(ert-deftest zettel-workspace-test-link-redialed-primary-is-accepted-on-its-current-verdict ()
  "The redial states the reloaded build, and its current verdict stands the link."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (zettel-workspace-test-link--finish-reload)
      ;; Act
      (zettel-workspace-test-link--accept-pending)
      ;; Assert
      (should (zettel-workspace-link-up-p))
      (should-not (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-reload-left-stale-is-refused-loudly ()
  "A reload that did not reach the pushed build is an ERROR, retried on the
backoff."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      ;; Act
      (zettel-workspace-test-link--finish-reload "partial")
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.reload-left-stale address=\"127.0.0.1:9001\" pushed=\"fresh\" loaded=\"partial\""))
      (should (null zettel-workspace-link--pending))
      (should (equal (length zettel-workspace-test-link--streams) 1))
      (should (= (length zettel-workspace-test-link--timers) 1)))))

(ert-deftest zettel-workspace-test-link-a-superseded-reload-dial-is-not-redialed ()
  "A dial the link no longer holds when its reload finishes dials nothing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (zettel-workspace-link-teardown)
      ;; Act
      (zettel-workspace-test-link--finish-reload)
      ;; Assert
      (should (null zettel-workspace-link--pending))
      (should (equal (length zettel-workspace-test-link--streams) 1))
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.reload-redial-superseded")))))

(ert-deftest zettel-workspace-test-link-a-refused-reload-leaves-the-dial-to-the-daemons-end ()
  "A reload elisp-build.el refuses is not waited on: the end is a refused dial."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn "/other/")
      ;; Act
      (zettel-workspace-test-link--close conn '(:ended))
      ;; Assert
      (should (null zettel-workspace-link--pending))
      (should (zettel-workspace-test-link--logged-p :warn "elisp.link.open-refused"))
      (should (= (length zettel-workspace-test-link--timers) 1)))))

(ert-deftest zettel-workspace-test-link-stale-successor-is-redialed-after-the-reload ()
  "A successor's stale verdict reloads, and the successor is dialed again."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      (let ((stale zettel-workspace-link--pending-successor))
        (zettel-workspace-test-link--verdict-stale stale)
        ;; Act
        (zettel-workspace-test-link--finish-reload)
        (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
        ;; Assert
        (should (zettel-workspace-link-successor))
        (should-not (eq (zettel-workspace-link-successor) stale))
        (should (zettel-workspace-connect-connection-at-p (zettel-workspace-link-successor) "127.0.0.1:9100"))))))

(defmacro zettel-workspace-test-link--with-signalling-redial (&rest body)
  "Run BODY with `zettel-workspace-link--redial-after-reload' signalling \"redial
broke\"."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace-link--redial-after-reload)
              (lambda (_conn _build) (error "redial broke"))))
     ,@body))

(ert-deftest zettel-workspace-test-link-a-signalling-redial-releases-a-pending-primary ()
  "A redial that signals on a pending primary refuses the dial into the reconnect
loop."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (zettel-workspace-test-link--close conn '(:ended))
      (zettel-workspace-test-link--with-signalling-redial
        ;; Act
        (should-error (zettel-workspace-link--after-reload conn "fresh"))
        ;; Assert
        (should (null (gethash conn zettel-workspace-link--verdicts)))
        (should (null zettel-workspace-link--pending))
        (should (eq (cdar zettel-workspace-test-link--timers) #'zettel-workspace-link--reconnect-tick))
        (should (zettel-workspace-test-link--logged-p
                 :error "elisp.link.reload-redial-signalled address=\"127.0.0.1:9001\" build=\"fresh\" error=\"redial broke\""))))))

(ert-deftest zettel-workspace-test-link-a-signalling-redial-of-a-successor-takes-an-ended-link-down ()
  "A pending successor whose primary ended is dropped, and the link goes down into
the reconnect loop."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
    (zettel-workspace-test-link--end-before-acceptance)
    (let ((stale zettel-workspace-link--pending-successor))
      (zettel-workspace-test-link--verdict-stale stale)
      (zettel-workspace-test-link--close stale '(:ended))
      (zettel-workspace-test-link--with-signalling-redial
        ;; Act
        (should-error (zettel-workspace-link--after-reload stale "fresh"))
        ;; Assert
        (should (null (gethash stale zettel-workspace-link--verdicts)))
        (should (null zettel-workspace-link--pending-successor))
        (should (null (zettel-workspace-link-primary)))
        (should (= (seq-count (lambda (entry) (eq (car entry) :down)) zettel-workspace-test-link--hooks) 1))
        (should (seq-some (lambda (timer) (eq (cdr timer) #'zettel-workspace-link--reconnect-tick))
                          zettel-workspace-test-link--timers))
        (should (zettel-workspace-test-link--logged-p
                 :error "elisp.link.reload-redial-signalled address=\"127.0.0.1:9100\" build=\"fresh\" error=\"redial broke\""))))))

(ert-deftest zettel-workspace-test-link-a-signalling-redial-of-a-superseded-dial-schedules-nothing ()
  "A dial no longer held is not refused again: the signal is an ERROR and
propagates."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (zettel-workspace-link-teardown)
      (let ((timers zettel-workspace-test-link--timers))
        (zettel-workspace-test-link--with-signalling-redial
          ;; Act
          (should-error (zettel-workspace-link--after-reload conn "fresh"))
          ;; Assert
          (should (null (gethash conn zettel-workspace-link--verdicts)))
          (should (eq zettel-workspace-test-link--timers timers))
          (should (zettel-workspace-test-link--logged-p
                   :error "elisp.link.reload-redial-signalled address=\"127.0.0.1:9001\" build=\"fresh\" error=\"redial broke\"")))))))

(ert-deftest zettel-workspace-test-link-after-reload-redials-as-the-redial-does ()
  "A redial that does not signal dials the role again and records no signal."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (setq zettel-workspace-test-link--elisp-build "fresh")
      ;; Act
      (zettel-workspace-link--after-reload conn "fresh")
      ;; Assert
      (should zettel-workspace-link--pending)
      (should-not (eq zettel-workspace-link--pending conn))
      (should (null (gethash conn zettel-workspace-link--verdicts)))
      (should-not (zettel-workspace-test-link--logged-p :error "elisp.link.reload-redial-signalled")))))

(ert-deftest zettel-workspace-test-link-a-stale-verdicts-reload-ends-through-after-reload ()
  "The on-done handed to the reload releases the dial when the redial signals."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      (zettel-workspace-test-link--verdict-stale conn)
      (let ((on-done (cadr (car zettel-workspace-test-link--reloads))))
        (zettel-workspace-test-link--with-signalling-redial
          ;; Act
          (should-error (funcall on-done t))
          ;; Assert
          (should (null (gethash conn zettel-workspace-link--verdicts)))
          (should (null zettel-workspace-link--pending))
          (should (zettel-workspace-test-link--logged-p :error "elisp.link.reload-redial-signalled")))))))

(ert-deftest zettel-workspace-test-link-a-verdict-on-an-accepted-link-is-a-breach ()
  "The daemon gives a stream one verdict: a second is an ERROR and signals."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act / Assert
      (should-error (zettel-workspace-test-link--push
                     conn (list :arm :elisp-current :value '(:build "b"))))
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.verdict-unexpected arm=elisp-current address=\"127.0.0.1:9001\"")))))

;;;; ---- Acceptance: the successor gate ----

(ert-deftest zettel-workspace-test-link-unaccepted-successor-is-not-adoptable ()
  "host.el must never adopt onto a daemon that has not answered."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Assert
      (should (null (zettel-workspace-link-successor))))))

(ert-deftest zettel-workspace-test-link-unaccepted-successor-runs-no-handover-hook ()
  "The handover hook promises an adoptable NEW connection."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (add-hook 'zettel-workspace-link-handover-functions
                (zettel-workspace-test-link--record-hook :handover))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Assert
      (should (null (assq :handover zettel-workspace-test-link--hooks))))))

(ert-deftest zettel-workspace-test-link-successor-acceptance-is-logged ()
  "The successor becoming adoptable is a fact worth naming."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.successor-accepted")))))

(ert-deftest zettel-workspace-test-link-successor-death-before-acceptance-keeps-the-primary ()
  "The old daemon still owns everything it has not released."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-test-link--close zettel-workspace-link--pending-successor
                                   '(:error (:kind :transport)))
      ;; Assert
      (should (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-successor-death-before-acceptance-is-an-error ()
  "A handover that cannot complete is loud, never silent."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-test-link--close zettel-workspace-link--pending-successor
                                   '(:error (:kind :transport)))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :error "elisp.link.successor-open-refused")))))

;;;; ---- The old stream's end read before the successor's acceptance ----

(defun zettel-workspace-test-link--end-before-acceptance (&optional outcome)
  "Stand a primary, announce a successor, end the primary's stream first.
The stream carries the planned ending frame and then closes with OUTCOME
\(`(:ended)' when nil) while the successor is still PENDING -- the order a
busy Emacs reads them in.  Returns the primary connection."
  (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
    (zettel-workspace-test-link--push
     conn (list :arm :shutdown-announced
                :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
    (zettel-workspace-test-link--push conn (list :arm :ending :value nil))
    (zettel-workspace-test-link--close conn (or outcome '(:ended)))
    conn))

(ert-deftest zettel-workspace-test-link-end-before-acceptance-runs-no-down-hook ()
  "The announced successor is on its way, so the old end is not a link-down."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
    ;; Act
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Assert
    (should (null (assq :down zettel-workspace-test-link--hooks)))))

(ert-deftest zettel-workspace-test-link-end-before-acceptance-keeps-the-primary ()
  "The primary stands until the acceptance promotes its successor."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (let ((conn (zettel-workspace-test-link--end-before-acceptance)))
      ;; Assert
      (should (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-end-before-acceptance-schedules-no-reconnect ()
  "Nothing went down, so the reconnect loop is not armed."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Assert
    (should (null zettel-workspace-test-link--timers))))

(ert-deftest zettel-workspace-test-link-end-before-acceptance-is-logged-at-info ()
  "The order is seen in the log, at INFO: nothing is wrong."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Assert
    (should (zettel-workspace-test-link--logged-p
             :info "elisp.link.primary-ended-before-successor address=\"127.0.0.1:9001\" successor=\"127.0.0.1:9100\" outcome=(:ended)"))))

(ert-deftest zettel-workspace-test-link-end-before-acceptance-records-the-outcome ()
  "The ended stream's outcome is kept for the acceptance to complete on."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (zettel-workspace-test-link--end-before-acceptance '(:error (:kind :transport)))
    ;; Assert
    (should (equal zettel-workspace-link--primary-ended '(:error (:kind :transport))))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-runs-the-handover-hook ()
  "The handover hooks run with both connections, whichever arrived first."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-handover-functions (zettel-workspace-test-link--record-hook :handover))
    (let* ((conn (zettel-workspace-test-link--end-before-acceptance))
           (successor zettel-workspace-link--pending-successor))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (equal (cdr (assq :handover zettel-workspace-test-link--hooks))
                     (list conn successor))))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-promotes ()
  "The acceptance completes the handover: the successor is the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--end-before-acceptance)
    (let ((successor zettel-workspace-link--pending-successor))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (eq (zettel-workspace-link-primary) successor))
      (should (null (zettel-workspace-link-successor)))
      (should (null zettel-workspace-link--primary-ended)))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-runs-the-promote-hook ()
  "The promote hooks receive the old connection and the new."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-promote-functions (zettel-workspace-test-link--record-hook :promote))
    (let* ((conn (zettel-workspace-test-link--end-before-acceptance))
           (successor zettel-workspace-link--pending-successor))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (equal (cdr (assq :promote zettel-workspace-test-link--hooks))
                     (list conn successor))))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-hands-over-before-promoting ()
  "Consumers see the handover first, then the promotion, as in the other order."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (add-hook 'zettel-workspace-link-handover-functions (zettel-workspace-test-link--record-hook :handover))
    (add-hook 'zettel-workspace-link-promote-functions (zettel-workspace-test-link--record-hook :promote))
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Act
    (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
    ;; Assert: the record list is newest first.
    (should (equal (mapcar #'car zettel-workspace-test-link--hooks) '(:promote :handover)))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-runs-no-up-or-down-hook ()
  "A promotion rebuilds nothing, whichever order the two edges were read in."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--end-before-acceptance)
    (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
    (add-hook 'zettel-workspace-link-down-functions (zettel-workspace-test-link--record-hook :down))
    ;; Act
    (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
    ;; Assert
    (should (null (assq :up zettel-workspace-test-link--hooks)))
    (should (null (assq :down zettel-workspace-test-link--hooks)))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-closes-the-old-connection ()
  "The old connection is closed once its consumers were told."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--end-before-acceptance)))
      ;; Act
      (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
      ;; Assert
      (should-not (zettel-workspace-connect-connection-alive-p conn)))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-end-warns-nothing ()
  "The order is ordinary: no WARNING and no ERROR anywhere on the walk."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Act
    (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
    ;; Assert
    (should-not (seq-some (lambda (entry) (memq (car entry) '(:warn :error)))
                          zettel-workspace-test-link--logs))
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.handover-complete outcome=(:ended)"))))

(ert-deftest zettel-workspace-test-link-successor-death-after-the-end-takes-the-link-down-planned ()
  "No successor to promote: the announced ending is the link going down, at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let (planned)
      (add-hook 'zettel-workspace-link-down-functions
                (lambda (conn) (push (cons conn zettel-workspace-link-down-planned) planned)))
      (let ((conn (zettel-workspace-test-link--end-before-acceptance)))
        ;; Act
        (zettel-workspace-test-link--close zettel-workspace-link--pending-successor
                                     '(:error (:kind :transport)))
        ;; Assert
        (should (equal planned (list (cons conn t))))
        (should (null (zettel-workspace-link-primary)))
        (should (null zettel-workspace-link--primary-ended))
        (should zettel-workspace-test-link--timers)
        (should (zettel-workspace-test-link--logged-p :info "elisp.link.handover-abandoned primary-outcome=(:ended)"))
        (should (zettel-workspace-test-link--logged-p :info "elisp.link.down-planned"))))))

(ert-deftest zettel-workspace-test-link-successor-death-after-an-unannounced-end-warns-the-down ()
  "An old end with no ending frame was a loss: the down it becomes is a WARNING."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
      ;; Act
      (zettel-workspace-test-link--close zettel-workspace-link--pending-successor
                                   '(:error (:kind :transport)))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :warn "elisp.link.down outcome=(:error (:kind :transport))"))
      (should (null (zettel-workspace-link-primary))))))

(ert-deftest zettel-workspace-test-link-teardown-forgets-an-ended-primary ()
  "Teardown leaves no ended-primary mark for a later link to inherit."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--end-before-acceptance)
    ;; Act
    (zettel-workspace-link-teardown)
    ;; Assert
    (should (null zettel-workspace-link--primary-ended))))

(ert-deftest zettel-workspace-test-link-acceptance-after-the-primary-vanished-fails-hard ()
  "A successor announced on a primary that is gone is an invariant breach."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      (setq zettel-workspace-link--primary nil)
      ;; Act / Assert
      (should-error (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor))
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.successor-accepted-primary-vanished address=\"127.0.0.1:9100\" old=\"127.0.0.1:9001\"")))))

;;;; ---- A successor dialed while the link is down ----

(defun zettel-workspace-test-link--down-then-dial ()
  "Take a stood link down unannounced, then dial a successor from a refusal.
Returns the pending successor connection."
  (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
    (zettel-workspace-test-link--close conn '(:error (:kind :transport)))
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    zettel-workspace-link--pending-successor))

(ert-deftest zettel-workspace-test-link-successor-dialed-while-down-becomes-the-link ()
  "Nothing stands to hand over from: the accepted successor is the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-test-link--down-then-dial)))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (eq (zettel-workspace-link-primary) successor))
      (should (null (zettel-workspace-link-successor))))))

(ert-deftest zettel-workspace-test-link-successor-dialed-while-down-runs-the-up-hook ()
  "The link came up again, so consumers rebuild on it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-test-link--down-then-dial)))
      (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (equal (cdr (assq :up zettel-workspace-test-link--hooks)) (list successor))))))

(ert-deftest zettel-workspace-test-link-successor-dialed-while-down-is-logged-at-info ()
  "Recovering onto the successor is ordinary: INFO, never a WARNING."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-test-link--down-then-dial)))
      (setq zettel-workspace-test-link--logs nil)
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.successor-became-link address=\"127.0.0.1:9100\" retired-pending=nil"))
      (should-not (seq-some (lambda (entry) (eq (car entry) :warn)) zettel-workspace-test-link--logs)))))

(ert-deftest zettel-workspace-test-link-successor-dialed-while-down-retires-the-reconnect ()
  "One link, never two: the poll and its unaccepted transport are retired."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-test-link--down-then-dial)))
      (setq zettel-workspace-test-link--address "127.0.0.1:9002")
      (zettel-workspace-link--reconnect-tick)
      (let ((pending zettel-workspace-link--pending))
        (should pending)
        ;; Act
        (zettel-workspace-test-link--accept successor)
        ;; Assert
        (should (null zettel-workspace-link--pending))
        (should-not (zettel-workspace-connect-connection-alive-p pending))
        (should (null zettel-workspace-link--reconnect-timer))))))

(ert-deftest zettel-workspace-test-link-successor-dialed-while-down-drops-the-bounce-window ()
  "A link that stands again says no restart is being waited out."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((successor (zettel-workspace-test-link--down-then-dial)))
      (setq zettel-workspace-link--quiet-until-ms (+ (zettel-workspace--now-unix-ms) 60000)
            zettel-workspace-link--bounce-cause (list :arm :self-merge-rollout :value nil))
      ;; Act
      (zettel-workspace-test-link--accept successor)
      ;; Assert
      (should (null zettel-workspace-link--quiet-until-ms))
      (should (null zettel-workspace-link--bounce-cause))
      (should (null zettel-workspace-link-drain-segment)))))

(ert-deftest zettel-workspace-test-link-stood-up-disarms-the-reconnect ()
  "A link that stands polls for nothing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-link--schedule-reconnect)
    ;; Act
    (zettel-workspace-link--stood-up (zettel-workspace--log-msg "elisp.link.up address={address}" :address (prin1-to-string "127.0.0.1:9001")))
    ;; Assert
    (should (null zettel-workspace-link--reconnect-timer))
    (should (null zettel-workspace-link--reconnect-interval))))

(ert-deftest zettel-workspace-test-link-stood-up-drops-the-bounce-window ()
  "A link that stands waits out no restart."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (setq zettel-workspace-link--quiet-until-ms (+ (zettel-workspace--now-unix-ms) 60000)
          zettel-workspace-link--bounce-cause (list :arm :self-merge-rollout :value nil))
    ;; Act
    (zettel-workspace-link--stood-up (zettel-workspace--log-msg "elisp.link.up address={address}" :address (prin1-to-string "127.0.0.1:9001")))
    ;; Assert
    (should (null zettel-workspace-link--quiet-until-ms))
    (should (null zettel-workspace-link--bounce-cause))
    (should (null zettel-workspace-link-drain-segment))))

(ert-deftest zettel-workspace-test-link-stood-up-records-the-caller-s-line-at-info ()
  "Each way up keeps its own record, at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Act
    (zettel-workspace-link--stood-up (zettel-workspace--log-msg "elisp.link.reconnected address={address}" :address (prin1-to-string "127.0.0.1:9001")))
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.reconnected address=\"127.0.0.1:9001\""))))

(ert-deftest zettel-workspace-test-link-stood-up-runs-the-up-hook-with-the-primary ()
  "Consumers rebuild on the primary that stands."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-connect-open "127.0.0.1:9001")))
      (setq zettel-workspace-link--primary conn)
      (add-hook 'zettel-workspace-link-up-functions (zettel-workspace-test-link--record-hook :up))
      ;; Act
      (zettel-workspace-link--stood-up (zettel-workspace--log-msg "elisp.link.up address={address}" :address (prin1-to-string "127.0.0.1:9001")))
      ;; Assert
      (should (equal (cdr (assq :up zettel-workspace-test-link--hooks)) (list conn))))))

(ert-deftest zettel-workspace-test-link-complete-handover-promotes-the-successor ()
  "Completing a handover makes the accepted successor the primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-link--complete-handover '(:ended))
      ;; Assert
      (should (eq (zettel-workspace-link-primary) successor))
      (should (null (zettel-workspace-link-successor))))))

(ert-deftest zettel-workspace-test-link-complete-handover-records-the-outcome-at-info ()
  "The completion names how the old stream ended."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-link--complete-handover '(:error (:kind :transport)))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.handover-complete outcome=(:error (:kind :transport))")))))

(ert-deftest zettel-workspace-test-link-teardown-closes-a-pending-connection ()
  "Teardown owes the same closure to a transport still awaiting acceptance."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--stand "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-teardown)
    ;; Assert
    (should (null zettel-workspace-link--pending))))


;;;; ---- The acceptance gate, told apart from a missing successor ----

(ert-deftest zettel-workspace-test-link-successor-pending-p-is-nil-with-no-handover ()
  "No announcement, no dial: nothing is pending and nothing is on its way."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act / Assert
    (should (null (zettel-workspace-link-successor-pending-p)))))

(ert-deftest zettel-workspace-test-link-successor-pending-p-holds-between-the-dial-and-acceptance ()
  "The window a `transferred' push routinely lands in must be tellable apart."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act: the announcement alone, with the acceptance deliberately withheld.
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Assert
      (should (zettel-workspace-link-successor-pending-p)))))

(ert-deftest zettel-workspace-test-link-successor-pending-p-answers-nil-once-accepted ()
  "Acceptance moves the successor out of the pending slot; the wait is over."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
      ;; Assert
      (should (null (zettel-workspace-link-successor-pending-p))))))

(ert-deftest zettel-workspace-test-link-successor-pending-p-holds-for-a-dialed-successor ()
  "A refusal-driven dial is the same window as an announced one."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Assert
    (should (zettel-workspace-link-successor-pending-p))))

;;;; ---- Dialing a successor from a per-workspace refusal ----

(ert-deftest zettel-workspace-test-link-dial-successor-stands-a-pending-successor ()
  "A refusal can be the first news of a handover: the dial opens the watch."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Assert
    (should (equal (zettel-workspace-connect-connection-address
                    zettel-workspace-link--pending-successor)
                   "127.0.0.1:9100"))))

(ert-deftest zettel-workspace-test-link-dial-successor-answers-nil-before-acceptance ()
  "The acceptance gate holds for a dialed successor exactly as for an announced
one."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act / Assert
    (should (null (zettel-workspace-link-dial-successor "127.0.0.1:9100")))))

(ert-deftest zettel-workspace-test-link-dial-successor-answers-the-accepted-connection ()
  "Once accepted the dial's successor is the adoptable connection."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Act
    (zettel-workspace-test-link--accept zettel-workspace-link--pending-successor)
    ;; Assert
    (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                   "127.0.0.1:9100"))))

(ert-deftest zettel-workspace-test-link-dial-successor-is-idempotent-by-address ()
  "Two refusals naming the same successor must not open two connections."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Assert — the primary's stream plus exactly one successor stream
    (should (= (length zettel-workspace-test-link--streams) 2))))

(ert-deftest zettel-workspace-test-link-dial-successor-logs-the-dial ()
  "The dial is on the record, since it is a handover Emacs learned sideways."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.dial-successor"))))

(provide 'test-daemon-link)

;;; test-daemon-link.el ends here

;;;; ---- Acting on a successor once it is proven ----

(ert-deftest zettel-workspace-test-link-successor-at-answers-the-standing-successor ()
  "A successor already accepted at ADDRESS is answered without a second dial."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100"))
           (streams (length zettel-workspace-test-link--streams)))
      ;; Act
      (let ((got (zettel-workspace-link-successor-at "127.0.0.1:9100")))
        ;; Assert
        (should (eq got successor))
        (should (= (length zettel-workspace-test-link--streams) streams))))))

(ert-deftest zettel-workspace-test-link-successor-at-dials-and-answers-nil-until-accepted ()
  "With no successor standing, ADDRESS is dialed and nil answered while it is
pending."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (let ((got (zettel-workspace-link-successor-at "127.0.0.1:9100")))
      ;; Assert
      (should-not got)
      (should (zettel-workspace-link-successor-pending-p)))))

(ert-deftest zettel-workspace-test-link-on-successor-accepted-calls-once-with-the-successor ()
  "The function runs once, with the successor, at its acceptance, and is then gone."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
          (called nil))
      (zettel-workspace-link-on-successor-accepted (lambda (new) (push new called)))
      ;; Act
      (let ((successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
        ;; Assert
        (should (equal called (list successor)))
        (should-not zettel-workspace-link-handover-functions)))))

;;;; ---- A successor is never stale ----

(defun zettel-workspace-test-link--hand-over-to (conn address)
  "Hand CONN's daemon over to a successor at ADDRESS and promote it.
Returns the promoted primary: the old stream ended after the acceptance."
  (zettel-workspace-test-link--announce-successor conn address)
  (zettel-workspace-test-link--close conn '(:ended))
  (zettel-workspace-link-primary))

(ert-deftest zettel-workspace-test-link-successor-at-answers-the-primary-at-its-address ()
  "A refusal naming the daemon that serves Emacs already is answered with the
primary."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((primary (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act / Assert
      (should (eq (zettel-workspace-link-successor-at "127.0.0.1:9001") primary)))))

(ert-deftest zettel-workspace-test-link-successor-at-the-primary-dials-nothing ()
  "No second connection is opened to the primary's own daemon."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-successor-at "127.0.0.1:9001")
    ;; Assert
    (should (= (length zettel-workspace-test-link--streams) 1))
    (should-not (zettel-workspace-link-successor-pending-p))))

(ert-deftest zettel-workspace-test-link-successor-at-the-primary-is-logged ()
  "Answering the primary for a successor address is on the record."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-successor-at "127.0.0.1:9001")
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.successor-at-primary"))))

(ert-deftest zettel-workspace-test-link-dial-successor-at-the-primary-attaches-nothing ()
  "A successor is never the primary's own daemon, whoever asks for the dial."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9001")
    ;; Assert
    (should-not (zettel-workspace-link-successor-pending-p))
    (should (= (length zettel-workspace-test-link--streams) 1))
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.successor-is-primary"))))

(ert-deftest zettel-workspace-test-link-announcement-of-the-primarys-own-address-attaches-nothing ()
  "An announcement naming the serving daemon itself stands no successor."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9001")
      ;; Assert
      (should-not (zettel-workspace-link-successor))
      (should-not (zettel-workspace-link-successor-pending-p)))))

(ert-deftest zettel-workspace-test-link-late-refusal-after-promotion-leaves-the-next-handover-free ()
  "Regression 2026-11-15: a refusal naming the promoted daemon never blocks its own
handover.
The outgoing daemon answered `transferring_away' after the promotion,
naming the daemon that had become the primary; the next deploy's
announcement must still attach its own successor."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((old (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (promoted (zettel-workspace-test-link--hand-over-to old "127.0.0.1:9100")))
      (zettel-workspace-link-successor-at "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--announce-successor promoted "127.0.0.1:9200")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                     "127.0.0.1:9200"))
      (should-not (zettel-workspace-test-link--logged-p
                   :error "elisp.link.successor-address-changed")))))

(ert-deftest zettel-workspace-test-link-late-refusal-after-promotion-converges-on-the-next-daemon ()
  "The next handover after a late refusal promotes the daemon it announced."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((old (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (promoted (zettel-workspace-test-link--hand-over-to old "127.0.0.1:9100")))
      (zettel-workspace-link-successor-at "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--hand-over-to promoted "127.0.0.1:9200")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-primary))
                     "127.0.0.1:9200")))))

(ert-deftest zettel-workspace-test-link-announcement-supersedes-an-unaccepted-successor ()
  "The serving daemon's newer announcement replaces a dial that was never accepted."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-link-dial-successor "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9200")))
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address
                      zettel-workspace-link--pending-successor)
                     "127.0.0.1:9200")))))

(ert-deftest zettel-workspace-test-link-superseded-successor-dial-is-closed ()
  "The superseded dial's connection is closed, never left standing."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-link-dial-successor "127.0.0.1:9100")
      (let ((stale zettel-workspace-link--pending-successor))
        ;; Act
        (zettel-workspace-test-link--push
         conn (list :arm :shutdown-announced
                    :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9200")))
        ;; Assert
        (should-not (zettel-workspace-connect-connection-alive-p stale))))))

(ert-deftest zettel-workspace-test-link-superseded-successor-is-logged ()
  "The supersession names both addresses at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-link-dial-successor "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9200")))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.successor-superseded old=\"127.0.0.1:9100\" new=\"127.0.0.1:9200\"")))))

(ert-deftest zettel-workspace-test-link-superseding-successor-runs-the-handover-hook-on-acceptance ()
  "The superseding successor's acceptance is the handover the hooks hear of."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-link-dial-successor "127.0.0.1:9100")
      (add-hook 'zettel-workspace-link-handover-functions
                (zettel-workspace-test-link--record-hook :handover))
      ;; Act
      (let ((successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9200")))
        ;; Assert
        (should (equal (cdr (assq :handover zettel-workspace-test-link--hooks))
                       (list conn successor)))))))

(ert-deftest zettel-workspace-test-link-superseded-dial-accepting-late-accepts-nothing ()
  "A dropped dial's late acceptance never accepts the dial that replaced it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-link-dial-successor "127.0.0.1:9100")
      (let ((stale zettel-workspace-link--pending-successor))
        (zettel-workspace-test-link--push
         conn (list :arm :shutdown-announced
                    :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9200")))
        ;; Act
        (zettel-workspace-test-link--accept stale)
        ;; Assert
        (should-not (zettel-workspace-link-successor))
        (should (equal (zettel-workspace-connect-connection-address
                        zettel-workspace-link--pending-successor)
                       "127.0.0.1:9200"))
        (should (zettel-workspace-test-link--logged-p
                 :warn "elisp.link.successor-accept-without-pending"))))))

(ert-deftest zettel-workspace-test-link-announcement-refuses-to-replace-an-accepted-successor ()
  "An accepted successor at another address is kept and the change is an ERROR
(audit-3 #8)."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-test-link--push
       conn (list :arm :shutdown-announced
                  :value (zettel-workspace-test-link--announcement :address "127.0.0.1:9200")))
      ;; Assert
      (should (eq (zettel-workspace-link-successor) successor))
      (should (zettel-workspace-test-link--logged-p
               :error "elisp.link.successor-address-changed")))))

(ert-deftest zettel-workspace-test-link-refusal-naming-another-address-keeps-the-pending-dial ()
  "Only the serving daemon's announcement supersedes: a refusal's other address is
refused (audit-3 #30)."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Act
    (zettel-workspace-link-dial-successor "127.0.0.1:9200")
    ;; Assert
    (should (equal (zettel-workspace-connect-connection-address
                    zettel-workspace-link--pending-successor)
                   "127.0.0.1:9100"))
    (should (zettel-workspace-test-link--logged-p
             :error "elisp.link.successor-address-changed"))))

(ert-deftest zettel-workspace-test-link-successor-stream-cancel-drops-the-successor ()
  "A cancelled successor stream leaves no closed connection recorded as the
successor."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--close (zettel-workspace-link-successor) '(:cancelled))
      ;; Assert
      (should-not (zettel-workspace-link-successor))
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.successor-stream-cancelled")))))

(ert-deftest zettel-workspace-test-link-closed-successor-does-not-block-the-announced-one ()
  "A successor whose connection is closed is over: the announced one attaches."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (stale (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      (setf (zettel-workspace-connect-connection-alive-p stale) nil)
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9200")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                     "127.0.0.1:9200"))
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.successor-dead-dropped"))
      (should-not (zettel-workspace-test-link--logged-p :error "elisp.link.successor-address-changed")))))

(ert-deftest zettel-workspace-test-link-primary-recorded-as-successor-does-not-block-the-announced-one ()
  "A successor that is the primary itself is a breach: said at ERROR, dropped, and
the announced one attaches."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (setq zettel-workspace-link--successor conn)
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9200")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                     "127.0.0.1:9200"))
      (should (zettel-workspace-test-link--logged-p :error "elisp.link.successor-was-primary-dropped"))
      (should (eq (zettel-workspace-link-primary) conn)))))

(ert-deftest zettel-workspace-test-link-successor-at-the-primarys-address-does-not-block-the-announced-one ()
  "A second connection to the primary's daemon recorded as successor is dropped
too."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (setq zettel-workspace-link--successor (zettel-workspace-connect-open "127.0.0.1:9001"))
      ;; Act
      (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9200")
      ;; Assert
      (should (equal (zettel-workspace-connect-connection-address (zettel-workspace-link-successor))
                     "127.0.0.1:9200")))))

(ert-deftest zettel-workspace-test-link-primary-stream-cancel-leaves-a-record ()
  "The primary's stream ending by Emacs's own close is recorded at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close conn '(:cancelled))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.primary-stream-cancelled")))))

(ert-deftest zettel-workspace-test-link-stale-stream-close-leaves-a-record-naming-its-address ()
  "A stream that matches no slot still says where it ended, at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((old (zettel-workspace-test-link--connect "127.0.0.1:9001")))
      (zettel-workspace-test-link--hand-over-to old "127.0.0.1:9100")
      ;; Act
      (zettel-workspace-test-link--close old '(:ended))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p
               :info "elisp.link.stale-stream-close address=\"127.0.0.1:9001\"")))))

(ert-deftest zettel-workspace-test-link-pending-successor-cancel-leaves-a-record ()
  "An unaccepted successor dial closed by Emacs is recorded at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    ;; Act
    (zettel-workspace-test-link--close zettel-workspace-link--pending-successor '(:cancelled))
    ;; Assert
    (should (zettel-workspace-test-link--logged-p :info "elisp.link.pending-successor-cancelled"))))

(ert-deftest zettel-workspace-test-link-pending-stream-cancel-leaves-a-record ()
  "An unaccepted primary dial closed by Emacs is recorded at INFO."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let ((pending (zettel-workspace-test-link--stand "127.0.0.1:9001")))
      ;; Act
      (zettel-workspace-test-link--close pending '(:cancelled))
      ;; Assert
      (should (zettel-workspace-test-link--logged-p :info "elisp.link.pending-stream-cancelled")))))

(ert-deftest zettel-workspace-test-link-drop-standing-successor-clears-an-accepted-successor ()
  "Dropping the standing successor forgets an accepted one and closes it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (let* ((conn (zettel-workspace-test-link--connect "127.0.0.1:9001"))
           (successor (zettel-workspace-test-link--announce-successor conn "127.0.0.1:9100")))
      ;; Act
      (zettel-workspace-link--drop-standing-successor)
      ;; Assert
      (should-not zettel-workspace-link--successor)
      (should-not zettel-workspace-link--successor-stream)
      (should-not (zettel-workspace-connect-connection-alive-p successor)))))

(ert-deftest zettel-workspace-test-link-drop-standing-successor-clears-a-pending-successor ()
  "Dropping the standing successor forgets an unaccepted dial and closes it."
  (zettel-workspace-test-link--with-harness
    ;; Arrange
    (zettel-workspace-test-link--connect "127.0.0.1:9001")
    (zettel-workspace-link-dial-successor "127.0.0.1:9100")
    (let ((pending zettel-workspace-link--pending-successor))
      ;; Act
      (zettel-workspace-link--drop-standing-successor)
      ;; Assert
      (should-not zettel-workspace-link--pending-successor)
      (should-not zettel-workspace-link--pending-successor-stream)
      (should-not (zettel-workspace-connect-connection-alive-p pending)))))

