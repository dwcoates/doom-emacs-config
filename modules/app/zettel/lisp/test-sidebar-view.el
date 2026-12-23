;;; test-sidebar-view.el --- ERT tests for sidebar-view.el -*- lexical-binding: t; -*-

;;; Commentary:

;; The sidebar's own web view: its creation, the calls Emacs makes on its
;; page and their answers, the desired state replayed on every load, its
;; reload beside the host's, and its full-height side window.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-sidebar-view.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Harness ----

(defvar zettel-workspace-test-sv--calls nil
  "Scripts the sidebar was sent, as (SCRIPT . CALLBACK), newest first.")

(defvar zettel-workspace-test-sv--navigated nil
  "The URLs the sidebar was navigated to, newest first.")

(defvar zettel-workspace-test-sv--xw 'sidebar-xwidget
  "What the stubbed sidebar lookup answers: the xwidget, or nil.")

(defmacro zettel-workspace-test-sv--with-sidebar (&rest body)
  "Run BODY with a sidebar present, its scripts and navigations recorded.
Binds `records' to every central log record, as (LEVEL . TEXT), newest first."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-test-sv--calls nil)
           (zettel-workspace-test-sv--navigated nil)
           (zettel-workspace-test-sv--xw 'sidebar-xwidget)
           (zettel-workspace--sidebar-view-url "http://host.localhost:1/?sidebar=1")
           ;; THE HOST'S RELOAD GENERATION every sidebar load states: not 0,
           ;; so a load that drops it is told apart from the first.
           (zettel-workspace--webhost-reload-generation 2)
           (zettel-workspace--webhost-log-level nil)
           (records nil))
       (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-xwidget)
                  (lambda () zettel-workspace-test-sv--xw))
                 ((symbol-function 'zettel-workspace--frontend-webview-execute-script-value)
                  (lambda (_xw script callback) (push (cons script callback) zettel-workspace-test-sv--calls)))
                 ((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                  (lambda (_xw url) (push url zettel-workspace-test-sv--navigated)))
                 ((symbol-function 'zettel-workspace--emit-info)
                  (zettel-workspace-test--record-leveled-into records 'info))
                 ((symbol-function 'zettel-workspace--emit-log)
                  (zettel-workspace-test--record-leveled-into records 'log))
                 ((symbol-function 'zettel-workspace--emit-warn)
                  (zettel-workspace-test--record-leveled-into records 'warn))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (zettel-workspace-test--record-leveled-into records 'error)))
         ,@body))))

(defun zettel-workspace-test-sv--conn (address)
  "A REAL connection at ADDRESS (struct accessors are inlined at load time)."
  (zettel-workspace-connect-connection-create :address address))

(defun zettel-workspace-test-sv--sent (method)
  "The scripts sent calling METHOD, oldest first."
  (cl-remove-if-not (lambda (script) (string-search (format "h.%s(" method) script))
                    (reverse (mapcar #'car zettel-workspace-test-sv--calls))))

(defun zettel-workspace-test-sv--recorded (level fragment records)
  "Non-nil when RECORDS hold a LEVEL record containing FRAGMENT."
  (cl-some (lambda (r) (and (eq (car r) level) (string-search fragment (cdr r)))) records))

;;;; ---- The URL and the script ----

(ert-deftest zettel-workspace-test-sv-the-url-is-the-sidebar-page-on-the-host-origin ()
  "The sidebar loads the webapp's `?sidebar=1' page on the host's origin."
  (should (equal (zettel-workspace-sidebar-view-url (zettel-workspace-test-sv--conn "127.0.0.1:4321"))
                 "http://host.localhost:4321/?sidebar=1")))

(ert-deftest zettel-workspace-test-sv-a-script-calls-the-sidebar-page ()
  "A sidebar call is the shared view script on the sidebar's own globals."
  (should (equal (zettel-workspace--sidebar-view-script "markShown" "id-a")
                 (zettel-workspace--webview-script "zettelSidebar" "__zettelSidebarPending" "markShown" '("id-a")))))

;;;; ---- Calls ----

(ert-deftest zettel-workspace-test-sv-a-call-is-sent-to-the-sidebar ()
  "A call with a sidebar present is sent, answered by the sidebar's handler."
  (zettel-workspace-test-sv--with-sidebar
    (should (zettel-workspace--sidebar-view-call "markShown" "id-a"))
    (should (eq (cdar zettel-workspace-test-sv--calls) 'zettel-workspace--sidebar-view-answered))))

(ert-deftest zettel-workspace-test-sv-a-call-without-a-sidebar-sends-nothing ()
  "A call with no sidebar sends nothing, and says so in the log."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace-test-sv--xw nil)
    (should-not (zettel-workspace--sidebar-view-call "markShown" "id-a"))
    (should-not zettel-workspace-test-sv--calls)
    (should (zettel-workspace-test-sv--recorded 'log "call-skipped method=markShown reason=no-sidebar" records))))

(ert-deftest zettel-workspace-test-sv-marking-a-row-shown-calls-the-page ()
  "Marking a workspace's row shown calls the page's markShown with its id."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-mark-shown "id-a")
    (should (equal (length (zettel-workspace-test-sv--sent "markShown")) 1))
    (should (equal zettel-workspace--sidebar-view-shown "id-a"))))

(ert-deftest zettel-workspace-test-sv-marking-the-row-already-shown-sends-nothing ()
  "Marking the row already shown sends nothing."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-mark-shown "id-a")
    (zettel-workspace-sidebar-view-mark-shown "id-a")
    (should (equal (length (zettel-workspace-test-sv--sent "markShown")) 1))))

(ert-deftest zettel-workspace-test-sv-following-a-daemon-points-the-page-at-it ()
  "Following a daemon calls the page's setDaemon and keeps the origin."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-follow-daemon "http://host.localhost:2")
    (should (equal (length (zettel-workspace-test-sv--sent "setDaemon")) 1))
    (should (equal zettel-workspace--sidebar-view-daemon-origin "http://host.localhost:2"))))

(ert-deftest zettel-workspace-test-sv-following-the-same-daemon-sends-nothing ()
  "Following the daemon already followed sends nothing."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-follow-daemon "http://host.localhost:2")
    (zettel-workspace-sidebar-view-follow-daemon "http://host.localhost:2")
    (should (equal (length (zettel-workspace-test-sv--sent "setDaemon")) 1))))

(ert-deftest zettel-workspace-test-sv-a-log-level-reaches-the-page ()
  "A log level window is handed to the page with its end."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-set-log-level 'debug 1700000060000)
    (should (string-search "h.setLogLevel(\"debug\",1700000060000)" (car (zettel-workspace-test-sv--sent "setLogLevel"))))))

(ert-deftest zettel-workspace-test-sv-a-focus-move-reaches-the-page-with-its-cause ()
  "Emacs moving its focus is told to the page, with what moved it."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-focus-moved "composer")
    (let ((sent (zettel-workspace-test-sv--sent "focusMoved")))
      (should (= 1 (length sent)))
      (should (string-search "h.focusMoved(\"composer\")" (car sent))))))

(ert-deftest zettel-workspace-test-sv-a-focus-move-without-a-sidebar-sends-nothing ()
  "With no sidebar there is no page to tell of a focus move."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace-test-sv--xw nil)
    (zettel-workspace-sidebar-view-focus-moved "window")
    (should-not zettel-workspace-test-sv--calls)))

;;;; ---- Answers ----


(ert-deftest zettel-workspace-test-sv-the-quiet-state-reaches-the-page ()
  "The quiet state is handed to the sidebar page as a boolean."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-sidebar-view-set-quiet t)
    (zettel-workspace-sidebar-view-set-quiet nil)
    (should (equal (mapcar (lambda (call) (and (string-search "h.setQuiet(true)" call) t))
                           (zettel-workspace-test-sv--sent "setQuiet"))
                   '(t nil)))))

(ert-deftest zettel-workspace-test-sv-the-quiet-state-without-a-sidebar-sends-nothing ()
  "With no sidebar there is no page to quiet."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace-test-sv--xw nil)
    (zettel-workspace-sidebar-view-set-quiet t)
    (should-not zettel-workspace-test-sv--calls)))

(ert-deftest zettel-workspace-test-sv-an-answer-is-recorded ()
  "Every answer is recorded with its call and outcome."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace--sidebar-view-answered "{\"op\":\"markShown\",\"id\":\"id-a\",\"outcome\":\"marked\",\"notes\":[]}")
    (should (zettel-workspace-test-sv--recorded 'log "answer op=markShown id=id-a outcome=marked" records))))

(ert-deftest zettel-workspace-test-sv-an-answer-s-warn-note-is-recorded-at-warn ()
  "A note the page attached at warn is recorded at warn."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace--sidebar-view-answered
     "{\"op\":\"markShown\",\"id\":null,\"outcome\":\"refused\",\"notes\":[{\"level\":\"warn\",\"text\":\"no id\"}]}")
    (should (zettel-workspace-test-sv--recorded 'warn "note op=markShown note=no id" records))))

(ert-deftest zettel-workspace-test-sv-an-unreadable-answer-is-recorded-at-error ()
  "An answer that is not JSON is recorded at error, never dropped."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace--sidebar-view-answered "not json")
    (should (zettel-workspace-test-sv--recorded 'error "answer-unreadable raw=\"not json\"" records))))

(ert-deftest zettel-workspace-test-sv-a-page-that-lacks-a-call-is-reloaded-on-its-url ()
  "A page from an older build than this elisp is reloaded once on its own URL."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace--sidebar-view-answered "{\"op\":\"focusMoved\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}")
    (should (equal zettel-workspace-test-sv--navigated '("http://host.localhost:1/?sidebar=1&reload=2")))))

(ert-deftest zettel-workspace-test-sv-a-page-that-still-lacks-a-call-is-an-error ()
  "A page still lacking the call after its reload is an error no reload heals."
  (zettel-workspace-test-sv--with-sidebar
    (dotimes (_ 2)
      (zettel-workspace--sidebar-view-answered "{\"op\":\"focusMoved\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}"))
    (should (equal (length zettel-workspace-test-sv--navigated) 1))
    (should (zettel-workspace-test-sv--recorded 'error "predates-call op=focusMoved action=none reason=served-webapp-predates-elisp" records))))

;;;; ---- Loads ----

(defun zettel-workspace-test-sv--load (status uri)
  "Run the sidebar's load handler for a load at STATUS showing URI."
  (cl-letf (((symbol-function 'xwidget-webkit-uri) (lambda (_xw) uri)))
    (let ((last-input-event (list 'xwidget-event 'load-changed 'sidebar-xwidget status)))
      (zettel-workspace--sidebar-view-on-load 'load-changed))))

(ert-deftest zettel-workspace-test-sv-a-committed-load-replays-the-shown-row ()
  "A load committed on the sidebar's own page is handed the row shown."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-shown "id-a")
    (zettel-workspace-test-sv--load "load-committed" "http://host.localhost:1/?sidebar=1")
    (should (equal (length (zettel-workspace-test-sv--sent "markShown")) 1))))

(ert-deftest zettel-workspace-test-sv-a-committed-load-replays-the-daemon-followed ()
  "A load committed after a handover is pointed at the daemon followed."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-daemon-origin "http://host.localhost:2")
    (zettel-workspace-test-sv--load "load-committed" "http://host.localhost:1/?sidebar=1")
    (should (equal (length (zettel-workspace-test-sv--sent "setDaemon")) 1))))

(ert-deftest zettel-workspace-test-sv-a-committed-load-replays-an-open-log-level-window ()
  "A load committed while a log level window stands is raised to it."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--webhost-log-level (cons 'debug (+ (zettel-workspace--now-unix-ms) 60000)))
    (zettel-workspace-test-sv--load "load-committed" "http://host.localhost:1/?sidebar=1")
    (should (equal (length (zettel-workspace-test-sv--sent "setLogLevel")) 1))))

(ert-deftest zettel-workspace-test-sv-a-committed-load-replays-no-ended-log-level-window ()
  "A log level window that has ended is not replayed."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--webhost-log-level (cons 'debug 1))
    (zettel-workspace-test-sv--load "load-committed" "http://host.localhost:1/?sidebar=1")
    (should-not (zettel-workspace-test-sv--sent "setLogLevel"))))

(ert-deftest zettel-workspace-test-sv-a-load-stage-before-commit-replays-nothing ()
  "Only the commit replays: one replay per document."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-shown "id-a")
    (zettel-workspace-test-sv--load "load-started" "http://host.localhost:1/?sidebar=1")
    (should-not zettel-workspace-test-sv--calls)))

(ert-deftest zettel-workspace-test-sv-a-finished-load-reads-the-sidebars-boot ()
  "At the sidebar's load-finished its boot is asked for, answered by symbol."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-test-sv--load "load-finished" "http://host.localhost:1/?sidebar=1")
    (should (equal zettel-workspace-test-sv--calls
                   (list (cons (zettel-workspace--webview-boot-script "zettelSidebar")
                               'zettel-workspace--sidebar-view-on-boot))))))

(ert-deftest zettel-workspace-test-sv-a-strayed-finish-reads-no-boot ()
  "A site the sidebar strayed to is not its page, so it has no boot to read."
  (zettel-workspace-test-sv--with-sidebar
    (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget) #'ignore))
      (zettel-workspace-test-sv--load "load-finished" "https://example.com/"))
    (should-not zettel-workspace-test-sv--calls)))

(ert-deftest zettel-workspace-test-sv-a-boot-that-threw-is-recorded-at-error-as-the-sidebars ()
  "The sidebar's boot errors are recorded at ERROR, naming the sidebar's view."
  (zettel-workspace-test-sv--with-sidebar
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
        (zettel-workspace--sidebar-view-on-boot "{\"started\":false,\"hooked\":true,\"errors\":[\"error: boom\"]}"))
      (should (equal errors '("elisp.webview.boot-errors view=sidebar started=nil errors=(\"error: boom\")"))))))

(ert-deftest zettel-workspace-test-sv-the-blank-document-replays-nothing ()
  "WebKit's about:blank ahead of the first navigation is not the page."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-shown "id-a")
    (zettel-workspace-test-sv--load "load-committed" "about:blank")
    (should-not zettel-workspace-test-sv--calls)))

(ert-deftest zettel-workspace-test-sv-a-sidebar-that-strays-is-taken-back ()
  "A load committed off the sidebar's origin is navigated back to its page."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-test-sv--load "load-committed" "https://example.com/")
    (should (equal zettel-workspace-test-sv--navigated '("http://host.localhost:1/?sidebar=1&reload=2")))))

(ert-deftest zettel-workspace-test-sv-a-sidebar-that-strays-is-recorded-at-error ()
  "A sidebar that strayed is a page defect, recorded at error."
  (zettel-workspace-test-sv--with-sidebar
    (zettel-workspace-test-sv--load "load-committed" "https://example.com/")
    (should (zettel-workspace-test-sv--recorded 'error "navigated-away uri=https://example.com/" records))))

(ert-deftest zettel-workspace-test-sv-a-sidebar-that-strays-replays-nothing-into-the-site ()
  "Nothing is handed to the site the sidebar strayed to."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-shown "id-a")
    (zettel-workspace-test-sv--load "load-committed" "https://example.com/")
    (should-not zettel-workspace-test-sv--calls)))

(ert-deftest zettel-workspace-test-sv-navigating-loads-the-page-on-the-daemon-named ()
  "A reload loads the sidebar's page on the daemon named, forgetting the one
followed."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace--sidebar-view-daemon-origin "http://host.localhost:2")
    (zettel-workspace-sidebar-view-navigate (zettel-workspace-test-sv--conn "127.0.0.1:3"))
    (should (equal zettel-workspace-test-sv--navigated '("http://host.localhost:3/?sidebar=1&reload=2")))
    (should-not zettel-workspace--sidebar-view-daemon-origin)))

(ert-deftest zettel-workspace-test-sv-navigating-without-a-sidebar-loads-nothing ()
  "With no sidebar a reload has nothing to load, and says so."
  (zettel-workspace-test-sv--with-sidebar
    (setq zettel-workspace-test-sv--xw nil)
    (zettel-workspace-sidebar-view-navigate (zettel-workspace-test-sv--conn "127.0.0.1:3"))
    (should-not zettel-workspace-test-sv--navigated)
    (should (zettel-workspace-test-sv--recorded 'log "reload-skipped reason=no-sidebar" records))))

;;;; ---- Creation and the kill guard ----

(defmacro zettel-workspace-test-sv--with-created (&rest body)
  "Run BODY with web view creation stubbed to a fresh buffer with an xwidget.
Binds `made' to that buffer; it is killed afterwards."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((made (generate-new-buffer " *test-sidebar-view*")))
       (unwind-protect
           (cl-letf (((symbol-function 'zettel-workspace--frontend-make-webview-buffer) (lambda (_url) made))
                     ;; The daemon the host and the sidebar belong on (webhost.el).
                     ((symbol-function 'zettel-workspace-webhost-daemon-conn)
                      (lambda () (zettel-workspace-test-sv--conn "127.0.0.1:5")))
                     ((symbol-function 'zettel-workspace--frontend-owned-widget)
                      (lambda (buf) (and (buffer-live-p buf) 'sidebar-xwidget)))
                     ((symbol-function 'xwidget-get) (lambda (_xw _prop) nil))
                     ((symbol-function 'xwidget-put) (lambda (_xw _prop _value) nil)))
             ,@body)
         (when (buffer-live-p made)
           (with-current-buffer made (setq kill-buffer-query-functions nil))
           (kill-buffer made))))))

(ert-deftest zettel-workspace-test-sv-ensuring-creates-the-sidebar-at-its-url ()
  "Ensuring a sidebar creates its web view at the sidebar page's URL."
  (zettel-workspace-test-sv--with-created
    (should (eq (zettel-workspace-sidebar-view-ensure) 'sidebar-xwidget))
    (should (eq (zettel-workspace-sidebar-view-buffer) made))
    (should (equal zettel-workspace--sidebar-view-url "http://host.localhost:5/?sidebar=1"))))

(ert-deftest zettel-workspace-test-sv-ensuring-again-creates-nothing ()
  "A sidebar already standing is answered, never made twice."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-make-webview-buffer)
               (lambda (_url) (error "made twice"))))
      (should (eq (zettel-workspace-sidebar-view-ensure) 'sidebar-xwidget)))))

(ert-deftest zettel-workspace-test-sv-the-sidebar-mode-line-is-the-composers-border ()
  "The sidebar's buffer draws the composer's border line as its mode line, one
source for both."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (should (eq (buffer-local-value 'mode-line-format made) zettel-workspace--input-border-line-format))))

(ert-deftest zettel-workspace-test-sv-the-sidebar-bottom-border-is-logged ()
  "Drawing the sidebar's bottom border is recorded with its buffer."
  (let ((logs nil))
    (with-temp-buffer
      (rename-buffer " *test-sv-border*" t)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log) (zettel-workspace-test--record-into logs)))
        ;; Act
        (zettel-workspace--sidebar-view-draw-bottom-border (current-buffer)))
      ;; Assert
      (should (equal logs '("elisp.sidebar-view.bottom-border buffer= *test-sv-border*"))))))

(ert-deftest zettel-workspace-test-sv-the-sidebar-border-row-is-the-composers-row ()
  "Evaluated in the sidebar's window, the border line is one pixel high in the
composer's border color."
  (let ((zettel-workspace-input-background "#171717"))
    (with-temp-buffer
      ;; Arrange
      (zettel-workspace--sidebar-view-draw-bottom-border (current-buffer))
      ;; Act
      (let ((line (eval (cadr mode-line-format) t)))
        ;; Assert
        (should (equal (list (get-text-property 0 'face line)
                             (plist-get (cdr (get-text-property 0 'display line)) :height))
                       '((:background "#232323") (1))))))))

(ert-deftest zettel-workspace-test-sv-the-sidebar-buffer-refuses-a-foreign-kill ()
  "Only this module kills the sidebar buffer."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      (should-not (with-current-buffer made (zettel-workspace--sidebar-view-refuse-kill))))))

(ert-deftest zettel-workspace-test-sv-a-refused-kill-is-recorded-at-info ()
  "A refused kill is recorded at info, never warn: the refusal is by design."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (let ((informed nil) (warned nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into informed))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        (with-current-buffer made (zettel-workspace--sidebar-view-refuse-kill)))
      (should (string-prefix-p "elisp.sidebar-view.kill-refused" (car informed)))
      (should-not warned))))

(ert-deftest zettel-workspace-test-sv-the-sidebar-buffer-allows-its-own-kill ()
  "This module's own kill passes the guard."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (let ((zettel-workspace--sidebar-view-killing t))
      (should (with-current-buffer made (zettel-workspace--sidebar-view-refuse-kill))))))

(ert-deftest zettel-workspace-test-sv-killing-the-sidebar-forgets-it ()
  "Killing the sidebar kills its buffer and forgets its URL."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-sidebar-view-ensure)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-kill-webview) #'kill-buffer))
      (zettel-workspace-sidebar-view-kill))
    (should-not (zettel-workspace-sidebar-view-buffer))
    (should-not zettel-workspace--sidebar-view-url)))

;;;; ---- The window ----

(defmacro zettel-workspace-test-sv--with-frame (&rest body)
  "Run BODY on the selected frame cut down to one main window, restored after."
  (declare (indent 0))
  `(let ((wconf (current-window-configuration)))
     (unwind-protect
         (progn (delete-other-windows) ,@body)
       (set-window-configuration wconf))))

(ert-deftest zettel-workspace-test-sv-showing-puts-the-sidebar-at-the-left-edge ()
  "The sidebar shows in a left side window spanning the frame's height."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((main (selected-window)))
        (split-window main nil 'below)
        (let ((win (zettel-workspace-sidebar-view-show)))
          (should (eq (window-parameter win 'window-side) 'left))
          (should (= (window-total-height win) (window-total-height (frame-root-window)))))))))

(ert-deftest zettel-workspace-test-sv-showing-leaves-the-buffers-mode-line-to-the-window ()
  "The sidebar's window sets no mode line of its own, so the buffer's border line
shows."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((win (zettel-workspace-sidebar-view-show)))
        (should-not (window-parameter win 'mode-line-format))))))

(defun zettel-workspace-test-sv--body-size (window)
  "WINDOW's body size in pixels, as (WIDTH HEIGHT)."
  (let ((edges (window-inside-pixel-edges window)))
    (list (- (nth 2 edges) (nth 0 edges)) (- (nth 3 edges) (nth 1 edges)))))

(defmacro zettel-workspace-test-sv--with-fitting (&rest body)
  "Run BODY with a created sidebar whose web view is made at the selected size.
As Emacs makes one, the stubbed web view takes the size of the window
selected at its creation.  Binds `size' to the widget's current size."
  (declare (indent 0))
  `(zettel-workspace-test-sv--with-created
     (zettel-workspace-test-sv--with-frame
       (let ((size nil))
         (cl-letf (((symbol-function 'zettel-workspace--frontend-make-webview-buffer)
                    (lambda (_url)
                      (setq size (zettel-workspace-test-sv--body-size (selected-window)))
                      (with-current-buffer made
                        (insert (propertize "." 'display '(xwidget :xwidget sidebar-xwidget))))
                      made))
                   ((symbol-function 'zettel-workspace--frontend-webview-live-widget)
                    (lambda (_buf) 'sidebar-xwidget))
                   ((symbol-function 'zettel-workspace--frontend-widget-size) (lambda (_xw) size))
                   ((symbol-function 'zettel-workspace--frontend-resize-widget)
                    (lambda (_xw w h) (setq size (list w h)))))
           ,@body)))))

(ert-deftest zettel-workspace-test-sv-showing-fits-the-web-view-to-its-window ()
  "Showing the sidebar fits its web view to the sidebar's window."
  (zettel-workspace-test-sv--with-fitting
    ;; Act
    (let ((win (zettel-workspace-sidebar-view-show)))
      ;; Assert
      (should (equal size (zettel-workspace-test-sv--body-size win))))))

(ert-deftest zettel-workspace-test-sv-showing-a-standing-sidebar-fits-its-web-view ()
  "Showing a sidebar already on the frame fits a web view left at another size."
  (zettel-workspace-test-sv--with-fitting
    ;; Arrange
    (let ((win (zettel-workspace-sidebar-view-show)))
      (setq size '(10 10))
      ;; Act
      (zettel-workspace-sidebar-view-show)
      ;; Assert
      (should (equal size (zettel-workspace-test-sv--body-size win))))))

(ert-deftest zettel-workspace-test-sv-a-window-resize-refits-the-web-view ()
  "A resized sidebar window has its web view fitted again."
  (zettel-workspace-test-sv--with-fitting
    ;; Arrange
    (let ((win (zettel-workspace-sidebar-view-show)))
      (window-resize win 5 t t)
      ;; Act
      (zettel-workspace--frontend-fit-webviews)
      ;; Assert
      (should (equal size (zettel-workspace-test-sv--body-size win))))))

(ert-deftest zettel-workspace-test-sv-a-web-view-made-in-another-window-is-fitted ()
  "A sidebar created while a small window was selected takes its own window's size."
  (zettel-workspace-test-sv--with-fitting
    ;; Arrange
    (select-window (split-window (selected-window) -6 'below))
    (zettel-workspace-sidebar-view-ensure)
    (let ((made-at size))
      ;; Act
      (let ((win (zettel-workspace-sidebar-view-show)))
        ;; Assert
        (should-not (equal made-at (zettel-workspace-test-sv--body-size win)))
        (should (equal size (zettel-workspace-test-sv--body-size win)))))))

(ert-deftest zettel-workspace-test-sv-showing-opens-at-the-configured-width ()
  "The sidebar opens at its fraction of the frame's width."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((zettel-workspace-sidebar-view-width-fraction 0.25))
        (let ((win (zettel-workspace-sidebar-view-show)))
          (should (= (window-total-width win) (round (* 0.25 (frame-width))))))))))

(ert-deftest zettel-workspace-test-sv-showing-opens-at-the-default-width ()
  "By default the sidebar opens at 22% of the frame's width."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((win (zettel-workspace-sidebar-view-show)))
        (should (= (window-total-width win) (round (* 0.177165 (frame-width)))))))))

(ert-deftest zettel-workspace-test-sv-showing-again-keeps-the-window-standing ()
  "Showing a sidebar already on screen answers its window and makes no other."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((first (zettel-workspace-sidebar-view-show)))
        (should (eq (zettel-workspace-sidebar-view-show) first))
        (should (= (length (get-buffer-window-list made nil t)) 1))))))

(ert-deftest zettel-workspace-test-sv-the-window-survives-delete-other-windows ()
  "The sidebar's window stands through `delete-other-windows' in the main area."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((main (selected-window))
            (win (zettel-workspace-sidebar-view-show)))
        (split-window main nil 'below)
        (select-window main)
        (delete-other-windows)
        (should (window-live-p win))))))

(ert-deftest zettel-workspace-test-sv-the-window-is-the-sidebar-s ()
  "The sidebar's window answers as the sidebar's; another window does not."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((win (zettel-workspace-sidebar-view-show)))
        (should (zettel-workspace-sidebar-view-window-p win))
        (should-not (zettel-workspace-sidebar-view-window-p (window-main-window)))))))

(ert-deftest zettel-workspace-test-sv-hiding-takes-the-window-off-the-frame ()
  "Hiding the sidebar deletes its window and keeps its web view."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (zettel-workspace-sidebar-view-show)
      (should (zettel-workspace-sidebar-view-hide))
      (should-not (zettel-workspace-sidebar-view-window))
      (should (buffer-live-p made)))))

(ert-deftest zettel-workspace-test-sv-hiding-with-no-window-does-nothing ()
  "Hiding a sidebar not on screen answers nil."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (should-not (zettel-workspace-sidebar-view-hide)))))

;;;; ---- The offset the host places panels by ----

(ert-deftest zettel-workspace-test-sv-the-offset-is-the-gap-between-the-windows-tops ()
  "The offset is how far below the view's content top the sidebar's starts."
  (cl-letf (((symbol-function 'window-inside-pixel-edges)
             (lambda (win) (if (eq win 'sidebar) '(0 30 200 900) '(200 18 1200 700)))))
    (should (= (zettel-workspace--sidebar-view-offset 'sidebar 'view) 12))))

(ert-deftest zettel-workspace-test-sv-telling-the-offset-measures-both-windows ()
  "With the sidebar and the current workspace's view on the frame, their gap is
told."
  (let ((told nil))
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window) (lambda (&optional _frame) 'sidebar))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "alpha"))
              ((symbol-function 'zettel-workspace-window--panel-window) (lambda (_kind _ws &optional _frame) 'view))
              ((symbol-function 'window-live-p) (lambda (win) (memq win '(sidebar view))))
              ((symbol-function 'zettel-workspace--sidebar-view-offset) (lambda (_s _v) 5))
              ((symbol-function 'zettel-workspace-webhost-set-sidebar-offset) (lambda (px) (push px told))))
      (zettel-workspace-sidebar-view-tell-offset)
      (should (equal told '(5))))))

(ert-deftest zettel-workspace-test-sv-telling-the-offset-without-a-view-tells-nothing ()
  "With no view window on the frame there is nothing to measure against."
  (let ((told nil))
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-window) (lambda (&optional _frame) 'sidebar))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "alpha"))
              ((symbol-function 'zettel-workspace-window--panel-window) (lambda (_kind _ws &optional _frame) nil))
              ((symbol-function 'zettel-workspace-webhost-set-sidebar-offset) (lambda (px) (push px told))))
      (zettel-workspace-sidebar-view-tell-offset)
      (should-not told))))

(ert-deftest zettel-workspace-test-sv-telling-the-offset-runs-on-every-window-resize ()
  "A layout change is told at once, from the window size hook."
  (should (memq #'zettel-workspace-sidebar-view-tell-offset (default-value 'window-size-change-functions))))

(ert-deftest zettel-workspace-test-sv-showing-tells-the-offset ()
  "A sidebar shown tells the host where it starts."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((told 0))
        (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-tell-offset) (lambda (&rest _) (cl-incf told))))
          (zettel-workspace-sidebar-view-show)
          (should (= told 1)))))))

(provide 'test-sidebar-view)

;;; test-sidebar-view.el ends here

;;;; ---- Fullscreen mode ----

(ert-deftest zettel-workspace-test-sv-fullscreen-mode-keeps-the-sidebar-off-the-frame ()
  "Showing the sidebar in fullscreen mode makes no window and answers nil."
  (zettel-workspace-test-sv--with-created
    (zettel-workspace-test-sv--with-frame
      (let ((zettel-workspace-fullscreen-mode t))
        (should-not (zettel-workspace-sidebar-view-show))
        (should-not (zettel-workspace-sidebar-view-window))))))

(ert-deftest zettel-workspace-test-sv-toggling-into-fullscreen-hides-the-sidebar-and-reapplies-the-bar ()
  "Entering the mode hides the sidebar and re-pins the tab bar."
  (let ((zettel-workspace-fullscreen-mode nil) hidden pinned)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-hide) (lambda () (setq hidden t)))
              ((symbol-function 'zettel-workspace-tabbar-apply-row-count) (lambda () (setq pinned t)))
              ((symbol-function 'zettel-workspace--info) #'ignore)
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-toggle-fullscreen-mode)
      (should zettel-workspace-fullscreen-mode)
      (should hidden)
      (should pinned))))

(ert-deftest zettel-workspace-test-sv-toggling-out-of-fullscreen-shows-the-sidebar-when-panels-stand ()
  "Leaving the mode brings the sidebar back when the panels are on screen."
  (let ((zettel-workspace-fullscreen-mode t) shown)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-show) (lambda () (setq shown t)))
              ((symbol-function 'zettel-workspace--panels-any-visible-p) (lambda () t))
              ((symbol-function 'zettel-workspace-tabbar-apply-row-count) #'ignore)
              ((symbol-function 'zettel-workspace--info) #'ignore)
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-toggle-fullscreen-mode)
      (should-not zettel-workspace-fullscreen-mode)
      (should shown))))

(ert-deftest zettel-workspace-test-sv-toggling-out-of-fullscreen-without-panels-shows-no-sidebar ()
  "Leaving the mode with no panels on screen opens no sidebar."
  (let ((zettel-workspace-fullscreen-mode t) shown)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-show) (lambda () (setq shown t)))
              ((symbol-function 'zettel-workspace--panels-any-visible-p) (lambda () nil))
              ((symbol-function 'zettel-workspace-tabbar-apply-row-count) #'ignore)
              ((symbol-function 'zettel-workspace--info) #'ignore)
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-toggle-fullscreen-mode)
      (should-not shown))))
