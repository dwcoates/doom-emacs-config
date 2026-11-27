;;; test-webhost.el --- ERT tests for webhost.el -*- lexical-binding: t; -*-

;;; Commentary:

;; The one web view that holds every workspace's page: the call scripts and
;; their queueing, the answers and their notes, the desired state Emacs keeps
;; and replays, the coalesced reload, and the guard on the host's buffer.
;;
;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-webhost.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Harness ----

(defvar agent-repl-test-wh--calls nil
  "Scripts the host was sent, as (SCRIPT . CALLBACK), newest first.")

(defvar agent-repl-test-wh--host 'host-xwidget
  "What the stubbed host lookup answers: the host, or nil.")

(defvar agent-repl-test-wh--reported nil
  "The workspaces a reload reported unloading, newest first.")

(defvar agent-repl-test-wh--page-states nil
  "Every page-state report sent, newest first, each (WS REPORT).")

(defvar agent-repl-test-wh--primary nil
  "What the stubbed `agent-repl-link-live' answers: the primary, or nil.")

(defvar agent-repl-test-wh--successor nil
  "What the stubbed `agent-repl-link-successor' answers: the successor, or nil.")

(defmacro agent-repl-test-wh--with-host (&rest body)
  "Run BODY with a host present, its scripts recorded, and refs for two workspaces."
  (declare (indent 0))
  `(agent-repl-test--with-clean-state
     (let ((agent-repl-test-wh--calls nil)
           (agent-repl-test-wh--reported nil)
           (agent-repl-test-wh--page-states nil)
           (agent-repl-test-wh--host 'host-xwidget)
           (agent-repl--webhost-url nil)
           ;; Each load the scenario makes is the host's next generation, from 0.
           (agent-repl--webhost-reload-generation 0)
           (agent-repl--webhost-daemon-origin nil)
           (agent-repl--webhost-reload-started-ms nil)
           (agent-repl-test-wh--primary (agent-repl-test-wh--conn "127.0.0.1:1"))
           (agent-repl-test-wh--successor nil))
       (cl-letf (((symbol-function 'agent-repl-webhost-xwidget)
                  (lambda () agent-repl-test-wh--host))
                 ((symbol-function 'agent-repl--frontend-webview-execute-script-value)
                  (lambda (_xw script callback) (push (cons script callback) agent-repl-test-wh--calls)))
                 ((symbol-function 'agent-repl-host-ref)
                  (lambda (ws) (list :id (concat "id-" ws) :dir (concat "/tmp/" ws))))
                 ((symbol-function 'agent-repl-host-conn) (lambda (_ws) 'conn))
                 ((symbol-function 'agent-repl--ws-by-ref-id)
                  (lambda (id) (and (string-prefix-p "id-" id) (substring id 3))))
                 ((symbol-function 'agent-repl-host-report-page-unloading)
                  (lambda (ws on-reported _on-not-reported)
                    (push ws agent-repl-test-wh--reported)
                    (funcall on-reported)))
                 ;; EVERY PAGE-STATE REPORT IS RECORDED AND ANSWERED AT ONCE, so
                 ;; a workspace's next report is never held behind the last.
                 ((symbol-function 'agent-repl-host--send-subject-verb)
                  (lambda (ws op _rpc on-success _on-not-sent &optional extra)
                    (should (equal op "page-state"))
                    (push (list ws (plist-get extra :report)) agent-repl-test-wh--page-states)
                    (funcall on-success)))
                 ((symbol-function 'agent-repl-webhost-ensure) (lambda () 'host-xwidget))
                 ((symbol-function 'agent-repl-link-live) (lambda () agent-repl-test-wh--primary))
                 ((symbol-function 'agent-repl-link-successor) (lambda () agent-repl-test-wh--successor))
                 ;; The host shows its own page unless a test says otherwise.
                 ((symbol-function 'xwidget-webkit-uri) (lambda (_xw) agent-repl--webhost-url))
                 ((symbol-function 'agent-repl-frontend-webview-url)
                  (lambda (ws) (concat "http://ws-" ws ".localhost:1/"))))
         ,@body))))

(defun agent-repl-test-wh--conn (address)
  "A REAL connection at ADDRESS: struct accessors are inlined at load time,
so stubbing the accessor would not reach the code under test."
  (agent-repl-connect-connection-create :address address))

(defconst agent-repl-test-wh--retired
  "{\"op\":\"retireAll\",\"id\":null,\"outcome\":\"retired\",\"pages\":2,\"notes\":[]}"
  "The host's answer to `retireAll' with two pages ended.")

(defun agent-repl-test-wh--reload-and-answer (conn &optional raw)
  "Reload the host with CONN the link's primary, and answer its `retireAll' with RAW.
RAW defaults to `agent-repl-test-wh--retired'."
  (setq agent-repl-test-wh--primary conn)
  (agent-repl--webhost-reload-now)
  (let ((call (seq-find (lambda (c) (string-search "h.retireAll(" (car c))) agent-repl-test-wh--calls)))
    (unless call (error "the reload sent no retireAll"))
    (funcall (cdr call) (or raw agent-repl-test-wh--retired))))

(defun agent-repl-test-wh--sent (method)
  "The scripts sent that call the host's METHOD, oldest first."
  (seq-filter (lambda (script) (string-search (format "h.%s(" method) script))
              (reverse (mapcar #'car agent-repl-test-wh--calls))))

;;;; ---- The call script ----

(ert-deftest agent-repl-test-wh-a-script-calls-the-method-with-encoded-arguments ()
  "Arguments are JSON-encoded, so nothing is spliced into the script unquoted."
  ;; Act
  (let ((script (agent-repl--webhost-script "ensure" "id-\"a\"" "http://x/")))
    ;; Assert
    (should (string-search "h.ensure(\"id-\\\"a\\\"\",\"http://x/\")" script))))

(ert-deftest agent-repl-test-wh-a-script-answers-unknown-call-for-a-method-the-host-lacks ()
  "A host from an older build answers `unknown-call' rather than throwing."
  ;; Act
  (let ((script (agent-repl--webhost-script "setDaemon" "http://host.localhost:2")))
    ;; Assert
    (should (string-search "typeof h[\"setDaemon\"]===\"function\"?h.setDaemon(" script))
    (should (string-search "outcome:\"unknown-call\"" script))))

;;;; ---- The shapes every one of Emacs's web views shares ----

(ert-deftest agent-repl-test-wh-a-view-script-calls-the-page-object-it-names ()
  "A web view's script calls METHOD on the page object at the global named."
  ;; Act
  (let ((script (agent-repl--webview-script "agentReplSidebar" "__agentReplSidebarPending" "markShown" '("id-a"))))
    ;; Assert
    (should (string-search "var h=window.agentReplSidebar;" script))
    (should (string-search "h.markShown(\"id-a\")" script))))

(ert-deftest agent-repl-test-wh-a-view-script-queues-on-the-pending-list-it-names ()
  "A call made before the page started is queued on the pending list named."
  ;; Act
  (let ((script (agent-repl--webview-script "agentReplSidebar" "__agentReplSidebarPending" "markShown" '("id-a"))))
    ;; Assert
    (should (string-search "(window.__agentReplSidebarPending=window.__agentReplSidebarPending||[]).push(c);" script))))

(ert-deftest agent-repl-test-wh-the-host-script-is-the-view-script-on-the-host-globals ()
  "The host's call script is the shared view script, never a divergent copy."
  ;; Act
  (let ((host (agent-repl--webhost-script "ensure" "id-a" "http://x/"))
        (view (agent-repl--webview-script "agentReplHost" "__agentReplHostPending" "ensure" '("id-a" "http://x/"))))
    ;; Assert
    (should (equal host view))))

(ert-deftest agent-repl-test-wh-a-view-strays-off-its-own-origin ()
  "A URI on another origin than the view's own URL has strayed."
  (should (equal (agent-repl--webview-strayed-uri "http://host.localhost:1/?sidebar=1" "https://example.com/x")
                 "https://example.com/x")))

(ert-deftest agent-repl-test-wh-a-view-on-its-own-origin-has-not-strayed ()
  "A URI on the view's own origin, at any path, has not strayed."
  (should-not (agent-repl--webview-strayed-uri "http://host.localhost:1/?sidebar=1" "http://host.localhost:1/other")))

(ert-deftest agent-repl-test-wh-a-view-with-no-url-has-not-strayed ()
  "A view not yet loaded at a URL of its own has nothing to stray from."
  (should-not (agent-repl--webview-strayed-uri nil "https://example.com/x")))

(ert-deftest agent-repl-test-wh-the-host-strays-as-every-view-does ()
  "The host's stray check is the shared one over its own URL."
  (let ((agent-repl--webhost-url "http://host.localhost:1/?host=1"))
    (should (equal (agent-repl--webhost-strayed-uri "https://example.com/x")
                   (agent-repl--webview-strayed-uri agent-repl--webhost-url "https://example.com/x")))))

(defmacro agent-repl-test-wh--with-props (&rest body)
  "Run BODY with xwidget properties held in the alist `props'."
  (declare (indent 0))
  `(let ((props nil))
     (cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (alist-get prop props)))
               ((symbol-function 'xwidget-put) (lambda (_xw prop value) (setf (alist-get prop props) value))))
       ,@body)))

(ert-deftest agent-repl-test-wh-watching-a-view-installs-its-callback-by-name ()
  "A watched view's callback is the symbol named, never a closure."
  (agent-repl-test-wh--with-props
    (setf (alist-get 'callback props) 'xwidget-webkit-callback)
    (agent-repl--webview-watch-load 'xw 'agent-repl--sidebar-view-callback)
    (should (eq (alist-get 'callback props) 'agent-repl--sidebar-view-callback))))

(ert-deftest agent-repl-test-wh-watching-a-view-keeps-its-prior-handler ()
  "A watched view keeps the handler it had, for the callback to hand on."
  (agent-repl-test-wh--with-props
    (setf (alist-get 'callback props) 'xwidget-webkit-callback)
    (agent-repl--webview-watch-load 'xw 'agent-repl--sidebar-view-callback)
    (should (eq (alist-get 'agent-repl-prior-callback props) 'xwidget-webkit-callback))))

(ert-deftest agent-repl-test-wh-a-view-hands-its-prior-handler-every-event ()
  "The prior handler is handed the xwidget and the event."
  (let ((handed nil))
    (agent-repl-test-wh--with-props
      (setf (alist-get 'agent-repl-prior-callback props) (lambda (xw ev) (push (list xw ev) handed)))
      (agent-repl--webview-call-prior 'xw 'load-changed)
      (should (equal handed '((xw load-changed)))))))

(ert-deftest agent-repl-test-wh-a-view-with-no-prior-handler-hands-nothing-on ()
  "A view whose prior handler is no function hands nothing on, and does not signal."
  (agent-repl-test-wh--with-props
    (should-not (agent-repl--webview-call-prior 'xw 'load-changed))))

(defconst agent-repl-test-wh--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory this suite and the sources it reads live in.")

(defmacro agent-repl-test-wh--with-answer-records (&rest body)
  "Run BODY binding `records' to every answer record, as (LEVEL SCOPE TEXT), newest first."
  (declare (indent 0))
  `(let ((records nil))
     (cl-letf (((symbol-function 'agent-repl--emit-log)
                (lambda (scope fmt &rest args) (push (list 'log scope (agent-repl-log-site-render fmt args)) records)))
               ((symbol-function 'agent-repl--emit-warn)
                (lambda (scope fmt &rest args) (push (list 'warn scope (agent-repl-log-site-render fmt args)) records)))
               ((symbol-function 'agent-repl--emit-error)
                (lambda (scope fmt &rest args) (push (list 'error scope (agent-repl-log-site-render fmt args)) records))))
       ,@body)))

(ert-deftest agent-repl-test-wh-a-view-answer-is-recorded-under-its-scope-and-prefix ()
  "An answer is recorded as PREFIX.answer under the scope its answer names."
  (agent-repl-test-wh--with-answer-records
    (agent-repl--webview-answered "{\"op\":\"show\",\"id\":\"id-a\",\"outcome\":\"shown\",\"notes\":[]}"
                                  "elisp.view" (lambda (answer) (plist-get answer :id)) 'central #'ignore)
    (should (equal records '((log "id-a" "elisp.view.answer op=show id=id-a outcome=shown"))))))

(ert-deftest agent-repl-test-wh-a-view-that-lacks-a-call-is-handed-to-its-predates ()
  "An `unknown-call' answer hands the call's name to the view's own handler."
  (agent-repl-test-wh--with-answer-records
    (let ((handed nil))
      (agent-repl--webview-answered "{\"op\":\"focusMoved\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}"
                                    "elisp.view" (lambda (_a) 'central) 'central (lambda (op) (push op handed)))
      (should (equal handed '("focusMoved"))))))

(ert-deftest agent-repl-test-wh-a-view-answer-s-notes-are-recorded-at-their-levels ()
  "Every note an answer carries is recorded at its own level, under the answer's scope."
  (agent-repl-test-wh--with-answer-records
    (agent-repl--webview-answered
     "{\"op\":\"show\",\"id\":null,\"outcome\":\"shown\",\"notes\":[{\"level\":\"warn\",\"text\":\"odd\"}]}"
     "elisp.view" (lambda (_a) 'central) 'central #'ignore)
    (should (member '(warn central "elisp.webhost.note op=show note=odd") records))))

(ert-deftest agent-repl-test-wh-an-unreadable-view-answer-is-recorded-at-error-under-central ()
  "An answer that is not JSON is recorded at error, as PREFIX.answer-unreadable, under the central scope."
  (agent-repl-test-wh--with-answer-records
    (agent-repl--webview-answered "not json" "elisp.view" (lambda (_a) 'nobody) 'central #'ignore)
    (should (equal (car (car records)) 'error))
    (should (eq (nth 1 (car records)) 'central))
    (should (string-prefix-p "elisp.view.answer-unreadable raw=\"not json\"" (nth 2 (car records))))))

(ert-deftest agent-repl-test-wh-a-page-entry-holds-its-url-and-reason-and-no-deferral ()
  "A page entry is held at its URL for its reason, handed to the host."
  (should (equal (agent-repl--webhost-page-entry "http://ws-a.localhost:1/" 'shown)
                 '(:url "http://ws-a.localhost:1/" :why shown))))

(defun agent-repl-test-wh--on-commit (status uri)
  "What `agent-repl--webview-on-commit' did for STATUS and URI on a view at the host's URL."
  (let (did)
    (agent-repl--webview-on-commit status "http://host.localhost:1/?host=1" uri
                                   (lambda (strayed) (push (list 'take-back strayed) did))
                                   (lambda () (push 'replay did)))
    did))

(ert-deftest agent-repl-test-wh-a-view-s-own-committed-page-is-replayed ()
  "A committed load of the view's own page replays its state."
  (should (equal (agent-repl-test-wh--on-commit "load-committed" "http://host.localhost:1/?host=1") '(replay))))

(ert-deftest agent-repl-test-wh-a-view-s-strayed-commit-is-taken-back ()
  "A committed load off the view's origin is taken back, and nothing is replayed."
  (should (equal (agent-repl-test-wh--on-commit "load-committed" "https://example.com/")
                 '((take-back "https://example.com/")))))

(ert-deftest agent-repl-test-wh-a-view-s-blank-commit-does-nothing ()
  "The blank document WebKit commits first is neither replayed into nor taken back."
  (should-not (agent-repl-test-wh--on-commit "load-committed" "about:blank")))

(ert-deftest agent-repl-test-wh-a-view-s-other-load-stages-do-nothing ()
  "Only the commit acts: one replay per document."
  (should-not (agent-repl-test-wh--on-commit "load-finished" "http://host.localhost:1/?host=1")))

(defmacro agent-repl-test-wh--with-made-view (live &rest body)
  "Run BODY with web view creation stubbed: a fresh buffer, an xwidget when LIVE.
Binds `killed' to the buffers the kill function was handed."
  (declare (indent 1))
  `(let ((killed nil)
         (made (generate-new-buffer " *test-view*")))
     (unwind-protect
         (cl-letf (((symbol-function 'agent-repl--frontend-make-webview-buffer) (lambda (_url) made))
                   ((symbol-function 'agent-repl--frontend-webview-live-widget) (lambda (_buf) (and ,live 'xw))))
           ,@body)
       (when (buffer-live-p made)
         (with-current-buffer made (setq kill-buffer-query-functions nil))
         (kill-buffer made)))))

(defun agent-repl-test-wh--refuse () "A kill guard for the made-view tests." nil)

(ert-deftest agent-repl-test-wh-a-made-view-has-no-mode-line ()
  "A hidden web view shows no mode line in any window it is shown in."
  (agent-repl-test-wh--with-made-view t
    (let ((buf (agent-repl--webview-make-hidden "http://x/" " *made-view*" #'agent-repl-test-wh--refuse #'ignore "a view")))
      (should-not (buffer-local-value 'mode-line-format buf)))))

(ert-deftest agent-repl-test-wh-a-made-view-has-no-header-line ()
  "A hidden web view shows no header line."
  (agent-repl-test-wh--with-made-view t
    (let ((buf (agent-repl--webview-make-hidden "http://x/" " *made-view*" #'agent-repl-test-wh--refuse #'ignore "a view")))
      (should-not (buffer-local-value 'header-line-format buf)))))

(ert-deftest agent-repl-test-wh-a-made-view-has-no-fringes ()
  "A hidden web view has zero fringes, so its page meets the divider."
  (agent-repl-test-wh--with-made-view t
    (let ((buf (agent-repl--webview-make-hidden "http://x/" " *made-view*" #'agent-repl-test-wh--refuse #'ignore "a view")))
      (should (equal (buffer-local-value 'left-fringe-width buf) 0))
      (should (equal (buffer-local-value 'right-fringe-width buf) 0)))))

(ert-deftest agent-repl-test-wh-a-made-view-takes-its-name ()
  "A hidden web view's buffer carries the name it was made with."
  (agent-repl-test-wh--with-made-view t
    (let ((buf (agent-repl--webview-make-hidden "http://x/" " *made-view*" #'agent-repl-test-wh--refuse #'ignore "a view")))
      (should (equal (buffer-name buf) " *made-view*")))))

(ert-deftest agent-repl-test-wh-a-made-view-stands-its-kill-guard ()
  "A hidden web view's kill guard stands on its own kill query hook."
  (agent-repl-test-wh--with-made-view t
    (let ((buf (agent-repl--webview-make-hidden "http://x/" " *made-view*" #'agent-repl-test-wh--refuse #'ignore "a view")))
      (should (memq #'agent-repl-test-wh--refuse (buffer-local-value 'kill-buffer-query-functions buf))))))

(ert-deftest agent-repl-test-wh-a-made-view-without-an-xwidget-is-killed-and-signals ()
  "A view created without a live xwidget is killed through its kill function and signals."
  (agent-repl-test-wh--with-made-view nil
    (let ((err (should-error (agent-repl--webview-make-hidden
                              "http://x/" " *made-view*" #'agent-repl-test-wh--refuse
                              (lambda (buf) (push buf killed)) "a view"))))
      (should (equal (length killed) 1))
      (should (string-search "a view was created without a live xwidget" (cadr err))))))

(defmacro agent-repl-test-wh--with-predates (link &rest body)
  "Run BODY with LINK as the live link and no successor, host reloads and records captured.
Binds `reloads' (the daemon each reload was asked on) and `records', newest first."
  (declare (indent 1))
  `(let ((reloads nil) (records nil)
         (agent-repl-test-wh--successor nil)
         (agent-repl--webhost-reloaded-for-call nil)
         (agent-repl--webhost-predates-reload-pending nil))
     (cl-letf (((symbol-function 'agent-repl-link-live) (lambda () ,link))
               ((symbol-function 'agent-repl-link-successor) (lambda () agent-repl-test-wh--successor))
               ((symbol-function 'agent-repl-webhost-reload)
                (lambda () (push (agent-repl-webhost-daemon-conn) reloads)))
               ((symbol-function 'agent-repl--emit-log) #'ignore)
               ((symbol-function 'agent-repl--emit-info)
                (agent-repl-test--record-leveled-into records 'info))
               ((symbol-function 'agent-repl--emit-warn)
                (agent-repl-test--record-leveled-into records 'warn))
               ((symbol-function 'agent-repl--emit-error)
                (agent-repl-test--record-leveled-into records 'error)))
       ,@body)))

(ert-deftest agent-repl-test-wh-a-host-that-lacks-a-call-is-reloaded-on-the-live-daemon ()
  "An `unknown-call' answer reloads the host where Emacs is served now, at INFO."
  (let ((live (agent-repl-test-wh--conn "127.0.0.1:2")))
    (agent-repl-test-wh--with-predates live
      ;; Act
      (agent-repl--webhost-answered "{\"op\":\"setDaemon\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}")
      ;; Assert
      (should (equal reloads (list live)))
      (should (assoc 'info records))
      (should (string-match-p "elisp.webhost.predates-call op=setDaemon action=reload url=http://host.localhost:2/\\?host=1"
                              (cdr (assoc 'info records)))))))

(ert-deftest agent-repl-test-wh-a-stale-host-is-reloaded-on-the-successor ()
  "Mid-handover the link\'s primary is the daemon being left; the host is reloaded on the successor."
  (let ((leaving (agent-repl-test-wh--conn "127.0.0.1:1"))
        (successor (agent-repl-test-wh--conn "127.0.0.1:2")))
    (agent-repl-test-wh--with-predates leaving
      ;; Arrange
      (setq agent-repl-test-wh--successor successor)
      ;; Act
      (agent-repl--webhost-predates-call "setDaemon")
      ;; Assert
      (should (equal reloads (list successor))))))

;;;; ---- The daemon the host belongs on ----

(ert-deftest agent-repl-test-wh-the-host-belongs-on-the-live-primary ()
  "With no handover standing the host belongs on the link's live primary."
  (agent-repl-test-wh--with-host
    ;; Act / Assert
    (should (eq (agent-repl-webhost-daemon-conn) agent-repl-test-wh--primary))))

(ert-deftest agent-repl-test-wh-the-host-belongs-on-the-accepted-successor ()
  "Mid-handover the host belongs on the successor, never the daemon being left."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (setq agent-repl-test-wh--successor (agent-repl-test-wh--conn "127.0.0.1:2"))
    ;; Act / Assert
    (should (eq (agent-repl-webhost-daemon-conn) agent-repl-test-wh--successor))))

(ert-deftest agent-repl-test-wh-the-host-belongs-nowhere-without-a-link ()
  "No link standing: the host belongs on no daemon."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (setq agent-repl-test-wh--primary nil)
    ;; Act / Assert
    (should-not (agent-repl-webhost-daemon-conn))))

(ert-deftest agent-repl-test-wh-an-answer-from-the-document-being-left-asks-for-nothing ()
  "An unknown call answered before the reloaded host loads is the old document's: INFO, no second reload."
  (let ((live (agent-repl-test-wh--conn "127.0.0.1:2")))
    (agent-repl-test-wh--with-predates live
      ;; Arrange
      (agent-repl--webhost-predates-call "setDaemon")
      ;; Act
      (agent-repl--webhost-predates-call "setDaemon")
      ;; Assert
      (should (= 1 (length reloads)))
      (should-not (assoc 'error records))
      (should (string-match-p "reason=reload-pending" (cdr (assoc 'info records)))))))

(ert-deftest agent-repl-test-wh-a-host-load-ends-the-pending-reload ()
  "The reloaded host's load committing means later answers are the new document's."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (let ((agent-repl--webhost-predates-reload-pending t))
      (cl-letf (((symbol-function 'agent-repl--webhost-replay) #'ignore))
        ;; Act
        (agent-repl-test-wh--load "load-committed"))
      ;; Assert
      (should-not agent-repl--webhost-predates-reload-pending))))

(ert-deftest agent-repl-test-wh-a-reloaded-host-that-still-lacks-the-call-is-an-error ()
  "A host freshly reloaded on the live daemon that still lacks a call is not stale: ERROR, no second reload."
  (let ((live (agent-repl-test-wh--conn "127.0.0.1:2")))
    (agent-repl-test-wh--with-predates live
      ;; Arrange
      (agent-repl--webhost-predates-call "setDaemon")
      (setq agent-repl--webhost-predates-reload-pending nil)
      ;; Act
      (agent-repl--webhost-predates-call "setDaemon")
      ;; Assert
      (should (= 1 (length reloads)))
      (should (string-match-p "reason=served-webapp-predates-elisp" (cdr (assoc 'error records)))))))

(ert-deftest agent-repl-test-wh-a-host-that-lacks-a-call-with-no-link-waits-at-warn ()
  "With no live daemon there is nowhere to reload the host: WARN, nothing reloaded."
  (agent-repl-test-wh--with-predates nil
    ;; Act
    (agent-repl--webhost-predates-call "setDaemon")
    ;; Assert
    (should-not reloads)
    (should (string-match-p "reason=no-link" (cdr (assoc 'warn records))))))

(ert-deftest agent-repl-test-wh-a-script-queues-itself-when-the-host-has-not-started ()
  "A call made before the host's code started is queued on the page."
  ;; Act
  (let ((script (agent-repl--webhost-script "show" "id-a")))
    ;; Assert
    (should (string-search "window.__agentReplHostPending" script))))

(ert-deftest agent-repl-test-wh-a-queued-answer-names-the-workspace ()
  "The queued answer names the id its first argument carries, so it can be asked again."
  ;; Act
  (let ((script (agent-repl--webhost-script "drawn" "id-a")))
    ;; Assert
    (should (string-search "id:\"id-a\",outcome:\"queued\"" script))))

(ert-deftest agent-repl-test-wh-a-null-argument-is-encoded-as-null ()
  "A nil argument is sent as JSON null, not a string."
  ;; Act
  (let ((script (agent-repl--webhost-script "reload" "id-a" nil)))
    ;; Assert
    (should (string-search "h.reload(\"id-a\",null)" script))))

;;;; ---- Answers ----

(ert-deftest agent-repl-test-wh-an-answer-is-recorded ()
  "Every answer is logged with its call and outcome."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let (logged)
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl--webhost-answered "{\"op\":\"show\",\"id\":null,\"outcome\":\"shown\",\"notes\":[]}"))
      ;; Assert
      (should (equal logged '("elisp.webhost.answer op=show id=nil outcome=shown"))))))

(defun agent-repl-test-wh--leveled (fn)
  "Call FN and return (LEVEL . LINE) for every INFO, WARN and ERROR line it logged.
A DEBUG line (`agent-repl--log') is dropped."
  (let (logged)
    (cl-letf (((symbol-function 'agent-repl--emit-log) #'ignore)
              ((symbol-function 'agent-repl--emit-info)
               (agent-repl-test--record-leveled-into logged 'info))
              ((symbol-function 'agent-repl--emit-warn)
               (agent-repl-test--record-leveled-into logged 'warn))
              ((symbol-function 'agent-repl--emit-error)
               (agent-repl-test--record-leveled-into logged 'error)))
      (funcall fn))
    (nreverse logged)))

(defun agent-repl-test-wh--note-levels (raw)
  "Record the host's RAW answer and return (LEVEL . LINE) for every note logged."
  (agent-repl-test-wh--leveled (lambda () (agent-repl--webhost-answered raw))))

(ert-deftest agent-repl-test-wh-the-level-recorder-names-each-line-by-level ()
  "Every INFO, WARN and ERROR line is returned with its level, oldest first."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--leveled
                   (lambda ()
                     (agent-repl--info nil "a {value}" :value "i")
                     (agent-repl--warn nil "b")
                     (agent-repl--error nil "c")))))
      ;; Assert
      (should (equal logged '((info . "a i") (warn . "b") (error . "c")))))))

(ert-deftest agent-repl-test-wh-the-level-recorder-drops-debug-lines ()
  "A DEBUG line is not one of the levels a case reads."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--leveled (lambda () (agent-repl--log nil "d")))))
      ;; Assert
      (should (null logged)))))

(ert-deftest agent-repl-test-wh-an-info-note-is-recorded-at-info ()
  "What a working host does (a page cooling, a page mid-rollout) is INFO."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"info\",\"text\":\"b cold\"}]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webhost.note op=ids note=b cold")))))))

(ert-deftest agent-repl-test-wh-a-warn-note-is-recorded-at-warn ()
  "What a host should never see reaches the log at WARN, never dropped."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"warn\",\"text\":\"stray\"}]}")))
      ;; Assert
      (should (equal logged '((warn . "elisp.webhost.note op=ids note=stray")))))))

(ert-deftest agent-repl-test-wh-a-bare-note-from-an-older-host-is-recorded-at-warn ()
  "A host from before notes carried a level sends strings, recorded as it recorded them."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[\"unreadable\"]}")))
      ;; Assert
      (should (equal logged '((warn . "elisp.webhost.note op=ids note=unreadable")))))))

(ert-deftest agent-repl-test-wh-a-note-of-an-unknown-level-is-an-error ()
  "A level this build does not know is an ERROR naming the note, never dropped."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"loud\",\"text\":\"x\"}]}")))
      ;; Assert
      (should (eq 'error (car (car logged))))
      (should (string-prefix-p "elisp.webhost.note-unknown-level op=ids" (cdr (car logged)))))))

(ert-deftest agent-repl-test-wh-an-unreadable-answer-is-an-error ()
  "An answer that is not the host's JSON is recorded at ERROR."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let (errors)
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl--webhost-answered "not json"))
      ;; Assert
      (should (string-prefix-p "elisp.webhost.answer-unreadable" (car errors))))))

;;;; ---- Parsing an answer ----

(ert-deftest agent-repl-test-wh-a-parsed-answer-reads-null-and-false-as-nil ()
  "JSON null and false both read as nil in a parsed answer."
  ;; Arrange / Act
  (let ((answer (agent-repl-webhost-parse-answer "{\"drawn\":null,\"focused\":false}")))
    ;; Assert
    (should (equal answer '(:drawn nil :focused nil)))))

(ert-deftest agent-repl-test-wh-a-parsed-answer-reads-arrays-as-lists ()
  "A JSON array in an answer reads as a list."
  ;; Arrange / Act
  (let ((answer (agent-repl-webhost-parse-answer "{\"ids\":[\"a\",\"b\"]}")))
    ;; Assert
    (should (equal (plist-get answer :ids) '("a" "b")))))

(ert-deftest agent-repl-test-wh-parsing-an-unreadable-answer-signals ()
  "An answer that is not JSON signals rather than reading as nothing."
  ;; Arrange / Act / Assert
  (should-error (agent-repl-webhost-parse-answer "not json") :type 'json-parse-error))

(ert-deftest agent-repl-test-wh-every-host-answer-reader-parses-through-the-one-helper ()
  "The webhost's own record parses with the helper."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((raw "{\"op\":\"drawn\",\"id\":\"none\",\"outcome\":\"absent\",\"notes\":[]}")
          (parsed nil)
          (real (symbol-function 'agent-repl-webhost-parse-answer)))
      (cl-letf (((symbol-function 'agent-repl-webhost-parse-answer)
                 (lambda (text) (push text parsed) (funcall real text)))
                ((symbol-function 'agent-repl--ws-by-ref-id) #'ignore)
                ((symbol-function 'agent-repl--emit-info) #'ignore)
                ((symbol-function 'agent-repl--emit-log) #'ignore))
        ;; Act
        (agent-repl--webhost-answered raw))
      ;; Assert
      (should (equal parsed (list raw))))))

;;;; ---- Calls without a host ----

(ert-deftest agent-repl-test-wh-a-call-without-a-host-sends-nothing ()
  "With no host there is nowhere to send; the desired state is replayed later."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl-test-wh--host nil)
    ;; Act
    (let ((sent (agent-repl--webhost-call "show" "id-a")))
      ;; Assert
      (should-not sent)
      (should (null agent-repl-test-wh--calls)))))

(ert-deftest agent-repl-test-wh-a-read-without-a-host-answers-nil ()
  "A question with no host to ask is not asked."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl-test-wh--host nil)
    ;; Act / Assert
    (should-not (agent-repl-webhost-read "drawn" '("id-a") 'ignore))))

(ert-deftest agent-repl-test-wh-a-read-hands-the-answer-to-its-callback ()
  "A question is sent with the caller's callback symbol."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-read "drawn" '("id-a") 'my-callback)
    ;; Assert
    (should (eq (cdar agent-repl-test-wh--calls) 'my-callback))))

;;;; ---- Pages ----

(ert-deftest agent-repl-test-wh-ensuring-a-page-records-its-url ()
  "The host is meant to hold the page at the workspace's URL."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (equal (agent-repl--webhost-page-url "id-alpha") "http://ws-alpha.localhost:1/"))))

;;;; ---- The reason a page was loaded for ----

(ert-deftest agent-repl-test-wh-a-held-page-keeps-the-reason-it-was-loaded-for ()
  "The reason a page is loaded for is kept with the page itself."
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-ensure-page "alpha" 'allocated)
    ;; Assert
    (should (eq (agent-repl-webhost-page-reason "alpha") 'allocated))))

(ert-deftest agent-repl-test-wh-a-page-loaded-again-holds-its-latest-reason ()
  "A held page loaded again, for another reason, holds the newer reason."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (agent-repl-webhost-ensure-page "alpha" 'slot)
    ;; Act
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (eq (agent-repl-webhost-page-reason "alpha") 'shown))))

(ert-deftest agent-repl-test-wh-a-page-re-pointed-by-a-handover-keeps-its-reason ()
  "A handover re-points a held page at the successor; the page keeps its reason.
2026-11-24 06:21: seven held pages restated on the successor's host
streams with no reason (elisp.page-report.held-without-reason)."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (agent-repl-webhost-ensure-page "alpha" 'slot)
    (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
               (lambda (_ws) "http://ws-alpha.localhost:2/"))
              ((symbol-function 'agent-repl-host-conn)
               (let ((successor (agent-repl-test-wh--conn "127.0.0.1:2"))) (lambda (_ws) successor))))
      ;; Act
      (agent-repl-webhost-reload-page "alpha"))
    ;; Assert
    (should (equal (agent-repl--webhost-page-url "id-alpha") "http://ws-alpha.localhost:2/"))
    (should (eq (agent-repl-webhost-page-reason "alpha") 'slot))))

(ert-deftest agent-repl-test-wh-a-removed-page-holds-no-reason ()
  "A page dropped from the host takes its reason with it."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (agent-repl-webhost-ensure-page "alpha" 'allocated)
    ;; Act
    (agent-repl-webhost-remove "alpha" t)
    ;; Assert
    (should-not (agent-repl-webhost-page-reason "alpha"))))

;;;; ---- A stored reason the running build no longer names ----

(ert-deftest agent-repl-test-wh-a-stored-reason-the-build-names-is-kept ()
  "A held page's stored reason that the running build names is answered as stored."
  (agent-repl-test-wh--with-host
    (let ((logged nil))
      ;; Arrange
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'slot) agent-repl--webhost-pages)
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (should (eq (agent-repl-webhost-page-reason "alpha") 'slot)))
      ;; Assert
      (should (eq (plist-get (gethash "id-alpha" agent-repl--webhost-pages) :why) 'slot))
      (should-not (seq-some (lambda (text) (string-search "page-reason-retired" text)) logged)))))

(ert-deftest agent-repl-test-wh-a-stored-reason-the-build-no-longer-names-is-retired ()
  "A held page whose stored reason the running build no longer names is held-before-reasons.
2026-11-25 12:33: a page held as `awake' before the rename to `allocated'
was restated under `awake' and breached the page-state contract."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'retired-reason) agent-repl--webhost-pages)
    ;; Act
    (let ((why (agent-repl-webhost-page-reason "alpha")))
      ;; Assert
      (should (eq why 'held-before-reasons))
      (should (equal (gethash "id-alpha" agent-repl--webhost-pages)
                     '(:url "http://ws-alpha.localhost:1/" :why held-before-reasons))))))

(ert-deftest agent-repl-test-wh-retiring-a-stored-reason-records-it-at-info ()
  "Retiring a stored reason records one INFO naming the workspace and the retired reason."
  (agent-repl-test-wh--with-host
    (let ((logged nil))
      ;; Arrange
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'retired-reason) agent-repl--webhost-pages)
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-webhost-page-reason "alpha")
        (agent-repl-webhost-page-reason "alpha"))
      ;; Assert
      (should (equal (seq-count (lambda (text)
                                  (string-search "page-reason-retired ws=alpha id=id-alpha why=retired-reason" text))
                                logged)
                     1)))))

(ert-deftest agent-repl-test-wh-reloading-a-page-not-held-is-an-error ()
  "A reload of a page the host does not hold is a defect: ERROR, signalled, nothing held."
  (agent-repl-test-wh--with-host
    (let (errors)
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (should-error (agent-repl-webhost-reload-page "alpha")))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "reload-unheld ws=alpha" text)) errors))
      (should-not (gethash "id-alpha" agent-repl--webhost-pages))
      (should-not (agent-repl-test-wh--sent "ensure"))
      (should-not (agent-repl-test-wh--sent "reload")))))

;;;; ---- Page entries held before reasons were kept ----

(defmacro agent-repl-test-wh--with-old-entries (entries shown wanted &rest body)
  "Run BODY over a page table holding ENTRIES, (ID . URL) each, in the old shape.
SHOWN is the id the host shows; WANTED lists the workspaces whose page is wanted.
Every ERROR record is collected into `errors'."
  (declare (indent 3))
  `(agent-repl-test--with-clean-state
     (let ((agent-repl--webhost-shown ,shown)
           (errors nil))
       (dolist (entry ,entries) (puthash (car entry) (cdr entry) agent-repl--webhost-pages))
       (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id)
                  (lambda (id) (and (string-prefix-p "id-" id) (substring id 3))))
                 ((symbol-function 'agent-repl-page-unload-wanted-p)
                  (lambda (ws) (and (member ws ,wanted) t)))
                 ((symbol-function 'agent-repl--emit-error)
                  (agent-repl-test--record-into errors)))
         ,@body))))

(ert-deftest agent-repl-test-wh-loading-the-code-converts-every-old-page-entry ()
  "Loading webhost.el over bare-URL entries leaves each in the new shape with a reason.
A running Emacs hot-loads the code over its own pages; no ERROR is recorded."
  (agent-repl-test-wh--with-old-entries
      '(("id-alpha" . "http://ws-alpha.localhost:1/")
        ("id-beta" . "http://ws-beta.localhost:1/")
        ("id-gamma" . "http://ws-gamma.localhost:1/"))
      "id-alpha" '("beta")
    ;; Act
    (load (expand-file-name "webhost.el" agent-repl-test-wh--lisp-dir) nil t)
    ;; Assert
    (should (equal (gethash "id-alpha" agent-repl--webhost-pages) '(:url "http://ws-alpha.localhost:1/" :why shown)))
    (should (equal (gethash "id-beta" agent-repl--webhost-pages) '(:url "http://ws-beta.localhost:1/" :why slot)))
    (should (equal (gethash "id-gamma" agent-repl--webhost-pages)
                   '(:url "http://ws-gamma.localhost:1/" :why held-before-reasons)))
    (should-not errors)))

(ert-deftest agent-repl-test-wh-converting-names-the-reason-the-workspace-shows-now ()
  "Each old entry takes the reason its workspace's state shows: shown, wanted, or neither."
  (dolist (case '(("the page the host shows" "id-alpha" ("alpha") shown)
                  ("a page off screen whose page is wanted" nil ("alpha") slot)
                  ("a page neither shown nor wanted" nil nil held-before-reasons)))
    (agent-repl-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) (nth 1 case) (nth 2 case)
      ;; Act
      (agent-repl--webhost-migrate-page-entries)
      ;; Assert
      (should (equal (list (car case) (plist-get (gethash "id-alpha" agent-repl--webhost-pages) :why))
                     (list (car case) (nth 3 case)))))))

(ert-deftest agent-repl-test-wh-converting-leaves-entries-in-the-new-shape-alone ()
  "An entry already holding its reason is not converted, nor recorded."
  (agent-repl-test-wh--with-old-entries nil nil nil
    (let ((logged nil))
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'allocated) agent-repl--webhost-pages)
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl--webhost-migrate-page-entries))
      ;; Assert
      (should (equal (gethash "id-alpha" agent-repl--webhost-pages) '(:url "http://ws-alpha.localhost:1/" :why allocated)))
      (should-not (seq-some (lambda (text) (string-search "page-entry-converted" text)) logged)))))

(ert-deftest agent-repl-test-wh-converting-records-each-entry-at-info ()
  "Each converted entry is recorded at INFO with its reason."
  (agent-repl-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) nil nil
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl--webhost-migrate-page-entries))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "page-entry-converted id=id-alpha why=held-before-reasons" text))
                        logged)))))

(ert-deftest agent-repl-test-wh-an-entry-converted-with-no-reason-reads-held-before-reasons ()
  "An old entry with no reason, converted on load, still reads `held-before-reasons', not retired."
  (agent-repl-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) nil nil
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (ws) (list :id (concat "id-" ws))))
                ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl--webhost-migrate-page-entries)
        ;; Assert
        (should (eq (agent-repl-webhost-page-reason "alpha") 'held-before-reasons)))
      (should-not (seq-some (lambda (text) (string-search "page-reason-retired" text)) logged)))))

(ert-deftest agent-repl-test-wh-ensuring-a-page-asks-the-host ()
  "The host is told to hold the page."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "ensure"))))))

(ert-deftest agent-repl-test-wh-ensuring-a-page-twice-records-it-once ()
  "A page already held at its URL is recorded at INFO only when it changes."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (logged)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-webhost-ensure-page "alpha" 'shown)
        (agent-repl-webhost-ensure-page "alpha" 'shown))
      ;; Assert
      (should (= 1 (seq-count (lambda (text) (string-search "page-ensured" text)) logged))))))

(ert-deftest agent-repl-test-wh-showing-a-page-asks-the-host ()
  "The host is told which page to show."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-show "alpha")
    ;; Assert
    (should (equal agent-repl--webhost-shown "id-alpha"))
    (should (= 1 (length (agent-repl-test-wh--sent "show"))))))

(ert-deftest agent-repl-test-wh-showing-a-page-tells-page-unload ()
  "Every show is noted to page-unload.el, which judges looks by it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((noted nil))
      (cl-letf (((symbol-function 'agent-repl-page-unload-note-shown)
                 (lambda (ws) (push ws noted))))
        ;; Act
        (agent-repl-webhost-show "alpha")
        ;; Assert
        (should (equal noted '("alpha")))))))

(ert-deftest agent-repl-test-wh-showing-the-shown-page-sends-nothing ()
  "Every window change asks; only a change of page reaches the host."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-show "alpha")
    ;; Act
    (agent-repl-webhost-show "alpha")
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "show"))))))

;;;; ---- A switch's instant rides its show ----

(ert-deftest agent-repl-test-wh-noting-a-switch-answers-its-instant ()
  "The noted instant is answered, for the switch's select to carry."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-switch-started nil))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1700000000.123)))
        ;; Act
        (let ((started (agent-repl-webhost-note-switch "alpha")))
          ;; Assert
          (should (equal started 1700000000123)))))))

(ert-deftest agent-repl-test-wh-a-noted-switch-rides-its-show ()
  "The switch's wall-clock instant, in Unix ms, is the show's second argument."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-switch-started nil))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1700000000.123)))
        (agent-repl-webhost-note-switch "alpha"))
      ;; Act
      (agent-repl-webhost-show "alpha")
      ;; Assert
      (should (string-search "h.show(\"id-alpha\",1700000000123)"
                             (car (agent-repl-test-wh--sent "show")))))))

(ert-deftest agent-repl-test-wh-a-show-no-switch-made-carries-no-instant ()
  "A show nothing noted (a follow, a startup landing) sends null."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-switch-started nil))
      ;; Act
      (agent-repl-webhost-show "alpha")
      ;; Assert
      (should (string-search "h.show(\"id-alpha\",null)"
                             (car (agent-repl-test-wh--sent "show")))))))

(ert-deftest agent-repl-test-wh-a-switch-is-never-charged-to-another-workspace-s-show ()
  "A show of another workspace takes the noted switch and drops it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-switch-started nil))
      (agent-repl-webhost-note-switch "beta")
      ;; Act
      (agent-repl-webhost-show "alpha")
      (agent-repl-webhost-show "beta")
      ;; Assert
      (should (equal (mapcar (lambda (script) (and (string-search ",null)" script) t))
                             (agent-repl-test-wh--sent "show"))
                     '(t t))))))

(ert-deftest agent-repl-test-wh-a-switch-to-the-shown-page-is-forgotten ()
  "A switch to the page already shown sends nothing and leaves nothing noted."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-switch-started nil))
      (agent-repl-webhost-show "alpha")
      (agent-repl-webhost-note-switch "alpha")
      ;; Act
      (agent-repl-webhost-show "alpha")
      ;; Assert
      (should-not agent-repl--webhost-switch-started)
      (should (= 1 (length (agent-repl-test-wh--sent "show")))))))

(ert-deftest agent-repl-test-wh-removing-a-page-forgets-it ()
  "A removed page is no longer held, nor its state kept."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    ;; Act
    (agent-repl-webhost-remove "alpha")
    ;; Assert
    (should-not (gethash "id-alpha" agent-repl--webhost-pages))
    (should-not (gethash "id-alpha" agent-repl--webhost-gate-docks))))

(ert-deftest agent-repl-test-wh-removing-a-held-page-answers-that-one-was-held ()
  "A removal that drops a held page says so, so its caller reports the unload."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (let ((dropped (agent-repl-webhost-remove "alpha")))
      ;; Assert
      (should dropped)
      (should (= 1 (length (agent-repl-test-wh--sent "remove")))))))

(ert-deftest agent-repl-test-wh-removing-a-held-page-runs-the-page-removed-hook ()
  "A removal that drops a held page tells every page-removed function which workspace's."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (heard
          (agent-repl-webhost-page-removed-functions nil))
      (add-hook 'agent-repl-webhost-page-removed-functions (lambda (ws) (push ws heard)))
      (agent-repl-webhost-ensure-page "alpha" 'shown)
      ;; Act
      (agent-repl-webhost-remove "alpha" 'unloading)
      ;; Assert
      (should (equal heard '("alpha"))))))

(ert-deftest agent-repl-test-wh-removing-no-held-page-runs-no-page-removed-hook ()
  "A removal that clears only a gate slot drops no page, so it tells nobody."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (heard
          (agent-repl-webhost-page-removed-functions nil))
      (add-hook 'agent-repl-webhost-page-removed-functions (lambda (ws) (push ws heard)))
      (agent-repl-webhost-set-gate-dock "alpha" 90)
      ;; Act
      (agent-repl-webhost-remove "alpha")
      ;; Assert
      (should-not heard))))

(ert-deftest agent-repl-test-wh-removing-with-nothing-held-sends-nothing ()
  "A teardown of a workspace whose page is already gone calls nothing on the host."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (let ((dropped (agent-repl-webhost-remove "alpha")))
          ;; Assert
          (should-not dropped)
          (should-not (agent-repl-test-wh--sent "remove"))
          (should (seq-some (lambda (text) (string-search "page-remove-skipped ws=alpha id=id-alpha cause=nothing-held" text))
                            logged)))))))

(ert-deftest agent-repl-test-wh-removing-a-gate-slot-alone-answers-no-page-held ()
  "A removal that clears a gate slot with no page still calls the host but drops no page."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    ;; Act
    (let ((dropped (agent-repl-webhost-remove "alpha")))
      ;; Assert
      (should-not dropped)
      (should (= 1 (length (agent-repl-test-wh--sent "remove")))))))

(ert-deftest agent-repl-test-wh-unloading-a-page-keeps-its-gate-slot ()
  "An unloaded page's workspace keeps its gate slot: the host draws the gate."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    ;; Act
    (agent-repl-webhost-remove "alpha" 'unloading)
    ;; Assert
    (should-not (gethash "id-alpha" agent-repl--webhost-pages))
    (should (equal (gethash "id-alpha" agent-repl--webhost-gate-docks) 90))))

(ert-deftest agent-repl-test-wh-removing-the-shown-page-shows-none ()
  "The host shows nothing it no longer holds."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-show "alpha")
    ;; Act
    (agent-repl-webhost-remove "alpha")
    ;; Assert
    (should (null agent-repl--webhost-shown))))

(ert-deftest agent-repl-test-wh-a-held-page-is-reported-held ()
  "The host is meant to hold a page that was ensured."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Act / Assert
    (should (agent-repl-webhost-has-page-p "alpha"))))

(ert-deftest agent-repl-test-wh-reloading-a-page-at-its-url-reloads-it ()
  "A page whose URL did not move is reloaded in place."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000500)))
      (agent-repl-webhost-reload-page "alpha"))
    ;; Assert
    (should (equal (agent-repl-test-wh--sent "reload")
                   (list (agent-repl--webhost-script "reload" "id-alpha" 1700000000500))))))

(ert-deftest agent-repl-test-wh-reloading-a-page-whose-url-moved-re-points-it ()
  "A handover moves the URL; the page is pointed at the new one, with the reload's start."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
               (lambda (_ws) "http://ws-alpha.localhost:2/"))
              ((symbol-function 'agent-repl-host-conn)
               (let ((successor (agent-repl-test-wh--conn "127.0.0.1:2"))) (lambda (_ws) successor)))
              ((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000500)))
      ;; Act
      (agent-repl-webhost-reload-page "alpha"))
    ;; Assert
    (should (equal (agent-repl--webhost-page-url "id-alpha") "http://ws-alpha.localhost:2/"))
    (should (equal (cadr (agent-repl-test-wh--sent "ensure"))
                   (agent-repl--webhost-script "ensure" "id-alpha" "http://ws-alpha.localhost:2/" nil 1700000000500)))))

(ert-deftest agent-repl-test-wh-a-page-re-pointed-at-another-daemon-leaves-the-hosts-calls ()
  "A page re-pointed at another daemon moves neither the host's calls nor the host.
2026-11-03 22:43:05: a page reloaded on the daemon a handover was leaving
pointed the host and the sidebar back at it, and it had exited 240ms before."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((reloaded nil)
          (leaving (agent-repl-test-wh--conn "127.0.0.1:3")))
      (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
                 (lambda (_ws) "http://ws-alpha.localhost:3/"))
                ((symbol-function 'agent-repl-host-conn) (lambda (_ws) leaving))
                ((symbol-function 'agent-repl-webhost-reload) (lambda () (push t reloaded))))
        ;; Act
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (null reloaded))
      (should-not (agent-repl-test-wh--sent "setDaemon"))
      (should (equal (agent-repl--webhost-page-url "id-alpha") "http://ws-alpha.localhost:3/"))
      (should (= 2 (length (agent-repl-test-wh--sent "ensure")))))))

(ert-deftest agent-repl-test-wh-a-handover-moves-the-hosts-calls-to-the-successor ()
  "The link accepting a successor points the host's calls at it, without a reload."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((reloaded nil)
          (successor (agent-repl-test-wh--conn "127.0.0.1:2")))
      (setq agent-repl-test-wh--successor successor)
      (cl-letf (((symbol-function 'agent-repl-webhost-reload) (lambda () (push t reloaded))))
        ;; Act
        (agent-repl-webhost-on-link-handover agent-repl-test-wh--primary successor))
      ;; Assert
      (should (null reloaded))
      (should (equal (agent-repl-test-wh--sent "setDaemon")
                     (list (agent-repl--webhost-script "setDaemon" "http://host.localhost:2"))))
      (should (equal agent-repl--webhost-daemon-origin "http://host.localhost:2")))))

(ert-deftest agent-repl-test-wh-a-page-reloaded-on-the-daemon-being-left-keeps-the-host-on-the-successor ()
  "After the handover moved the host, a page still on the daemon being left moves nothing back."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((successor (agent-repl-test-wh--conn "127.0.0.1:2")))
      (setq agent-repl-test-wh--successor successor)
      (agent-repl-webhost-on-link-handover agent-repl-test-wh--primary successor)
      (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
                 (lambda (_ws) "http://ws-alpha.localhost:1/?moved=1")))
        ;; Act
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (= 1 (length (agent-repl-test-wh--sent "setDaemon"))))
      (should (equal agent-repl--webhost-daemon-origin "http://host.localhost:2")))))

(ert-deftest agent-repl-test-wh-the-hosts-calls-move-once-per-daemon ()
  "The handover's acceptance and its promotion name one successor; the host is told it once."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((leaving agent-repl-test-wh--primary)
          (successor (agent-repl-test-wh--conn "127.0.0.1:2")))
      (setq agent-repl-test-wh--successor successor)
      ;; Act
      (agent-repl-webhost-on-link-handover leaving successor)
      (setq agent-repl-test-wh--primary successor
            agent-repl-test-wh--successor nil)
      (agent-repl-webhost-on-link-promote leaving successor)
      ;; Assert
      (should (= 1 (length (agent-repl-test-wh--sent "setDaemon")))))))

(ert-deftest agent-repl-test-wh-a-promotion-moves-a-host-loaded-on-the-daemon-being-left ()
  "A host still on the daemon being left when the successor is promoted is moved then."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((leaving agent-repl-test-wh--primary)
          (successor (agent-repl-test-wh--conn "127.0.0.1:2")))
      (setq agent-repl-test-wh--primary successor)
      ;; Act
      (agent-repl-webhost-on-link-promote leaving successor)
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "setDaemon")
                     (list (agent-repl--webhost-script "setDaemon" "http://host.localhost:2")))))))

(ert-deftest agent-repl-test-wh-the-hosts-own-daemon-moves-nothing ()
  "Following the daemon that served the host tells the host nothing."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1"
          agent-repl--webhost-daemon-origin nil)
    ;; Act
    (agent-repl-webhost-follow-daemon)
    ;; Assert
    (should-not (agent-repl-test-wh--sent "setDaemon"))))

(ert-deftest agent-repl-test-wh-a-link-up-moves-the-hosts-calls-to-the-restarted-daemon ()
  "A daemon relinked to after a restart, on a fresh port, takes the host's calls."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    (let ((restarted (agent-repl-test-wh--conn "127.0.0.1:5")))
      (setq agent-repl-test-wh--primary restarted)
      ;; Act
      (agent-repl-webhost-on-link-up restarted)
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "setDaemon")
                     (list (agent-repl--webhost-script "setDaemon" "http://host.localhost:5")))))))

(ert-deftest agent-repl-test-wh-a-link-up-on-the-hosts-own-daemon-moves-nothing ()
  "A link-up on the daemon that served the host tells the host nothing."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    ;; Act
    (agent-repl-webhost-on-link-up agent-repl-test-wh--primary)
    ;; Assert
    (should-not (agent-repl-test-wh--sent "setDaemon"))))

(ert-deftest agent-repl-test-wh-the-host-follows-the-links-handover-and-promotion ()
  "The host's calls are moved by the link's own edges, as the roster's are (roster.el)."
  (should (memq #'agent-repl-webhost-on-link-up agent-repl-link-up-functions))
  (should (memq #'agent-repl-webhost-on-link-handover agent-repl-link-handover-functions))
  (should (memq #'agent-repl-webhost-on-link-promote agent-repl-link-promote-functions)))

(ert-deftest agent-repl-test-wh-a-host-reload-forgets-where-its-calls-were-moved ()
  "A host loaded on a daemon dials that daemon, so a later move is measured from there."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-daemon-origin "http://host.localhost:2")
    (cl-letf (((symbol-function 'agent-repl-webhost-url) (lambda (_conn) "http://host.localhost:3/?host=1"))
              ((symbol-function 'agent-repl--frontend-webview-navigate-widget) (lambda (_xw _url) nil)))
      ;; Act
      (agent-repl-test-wh--reload-and-answer 'conn))
    ;; Assert
    (should-not agent-repl--webhost-daemon-origin)))

(ert-deftest agent-repl-test-wh-a-reload-navigates-onto-the-successor ()
  "A reload mid-handover navigates the host onto the successor, never the daemon being left."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated)
      (setq agent-repl-test-wh--successor (agent-repl-test-wh--conn "127.0.0.1:2"))
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri))))
        ;; Act
        (agent-repl--webhost-navigate))
      ;; Assert
      (should (equal navigated "http://host.localhost:2/?host=1&reload=1")))))

(ert-deftest agent-repl-test-wh-a-reload-with-no-link-leaves-the-host-at-warn ()
  "No link standing: neither the host nor the sidebar is navigated, and the skip is a WARN."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((navigated nil) (warned nil))
      (setq agent-repl-test-wh--primary nil)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri navigated)))
                ((symbol-function 'agent-repl-sidebar-view-navigate)
                 (lambda (conn) (push conn navigated)))
                ((symbol-function 'agent-repl--emit-warn) (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl--webhost-navigate))
      ;; Assert
      (should-not navigated)
      (should (equal warned '("elisp.webhost.reload-skipped reason=no-link pages=0")))
      (should-not agent-repl--webhost-url))))

(ert-deftest agent-repl-test-wh-a-page-moved-to-the-hosts-own-daemon-is-re-pointed ()
  "A page moved onto the daemon the host already talks to is re-pointed, the host left alone."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl--webhost-url "http://host.localhost:2/?host=1")
    (let ((reloaded nil)
          (successor (agent-repl-test-wh--conn "127.0.0.1:2")))
      (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
                 (lambda (_ws) "http://ws-alpha.localhost:2/"))
                ((symbol-function 'agent-repl-host-conn) (lambda (_ws) successor))
                ((symbol-function 'agent-repl-webhost-reload) (lambda () (push t reloaded))))
        ;; Act
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (null reloaded))
      (should (= 2 (length (agent-repl-test-wh--sent "ensure")))))))

(ert-deftest agent-repl-test-wh-a-host-reload-records-the-daemon-it-loads-from ()
  "The host's URL is what a later handover is compared against."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget) (lambda (_xw _url) nil)))
      ;; Act
      (agent-repl-test-wh--reload-and-answer (agent-repl-test-wh--conn "127.0.0.1:7")))
    ;; Assert
    (should (equal agent-repl--webhost-url "http://host.localhost:7/?host=1"))))

(ert-deftest agent-repl-test-wh-killing-the-host-forgets-its-daemon ()
  "A killed host talks to no daemon; the next one records its own."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((buf (generate-new-buffer " host")))
      (setq agent-repl--webhost-buffer buf
            agent-repl--webhost-url "http://host.localhost:1/?host=1")
      (cl-letf (((symbol-function 'agent-repl--frontend-kill-webview) #'kill-buffer))
        ;; Act
        (agent-repl-webhost-kill))
      ;; Assert
      (should (null agent-repl--webhost-url)))))

(ert-deftest agent-repl-test-wh-a-gate-dock-is-kept-for-reloads ()
  "The gate's slot is recorded, so a reloaded host gets it again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    ;; Assert
    (should (equal (gethash "id-alpha" agent-repl--webhost-gate-docks) 90))))

(ert-deftest agent-repl-test-wh-a-gate-dock-sends-its-height-alone ()
  "The host is told the slot's height and nothing else (owner request, 2026-10-28)."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    ;; Assert
    (should (equal (mapcar (lambda (script) (and (string-search "h.setGateDock(\"id-alpha\",90)" script) t))
                           (agent-repl-test-wh--sent "setGateDock"))
                   '(t)))))

(ert-deftest agent-repl-test-wh-held-ingress-entries-are-sent-and-kept-for-reloads ()
  "The editor's ingress entries reach the page, and a reloaded host gets them again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-set-held-ingress "alpha" [])
    ;; Assert
    (should (equal (gethash "id-alpha" agent-repl--webhost-held-ingress) []))
    (should (= 1 (length (agent-repl-test-wh--sent "setHeldIngress"))))))

(ert-deftest agent-repl-test-wh-removing-a-page-forgets-its-held-ingress ()
  "A page dropped from the host takes its ingress entries with it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-set-held-ingress "alpha" [])
    ;; Act
    (agent-repl-webhost-remove "alpha")
    ;; Assert
    (should-not (gethash "id-alpha" agent-repl--webhost-held-ingress))))

(ert-deftest agent-repl-test-wh-dismissing-a-digest-asks-the-page ()
  "The host relays the close to the workspace's page."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-dismiss-digest "alpha")
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "dismissDigest"))))))

(ert-deftest agent-repl-test-wh-emacs-moving-its-focus-tells-the-pages ()
  "The selected window changing is relayed to every page of the host as a window's."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-focus-moved (selected-frame))
    ;; Assert
    (let ((sent (agent-repl-test-wh--sent "focusMoved")))
      (should (= 1 (length sent)))
      (should (string-search "h.focusMoved(\"window\")" (car sent))))))

(ert-deftest agent-repl-test-wh-using-the-composer-tells-the-pages ()
  "A key or a click in the composer is relayed to every page as the composer's."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-composer-used)
    ;; Assert
    (let ((sent (agent-repl-test-wh--sent "focusMoved")))
      (should (= 1 (length sent)))
      (should (string-search "h.focusMoved(\"composer\")" (car sent))))))

(ert-deftest agent-repl-test-wh-using-the-composer-with-no-host-sends-nothing ()
  "With no host there are no pages to tell of the composer, and no call is attempted."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl-test-wh--host nil)
          (attempted nil))
      (cl-letf (((symbol-function 'agent-repl--webhost-call)
                 (lambda (&rest args) (push args attempted))))
        ;; Act
        (agent-repl-webhost-composer-used)
        ;; Assert
        (should-not attempted)))))

(ert-deftest agent-repl-test-wh-emacs-moving-its-focus-with-no-host-sends-nothing ()
  "With no host there are no pages to tell, and no call is attempted."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl-test-wh--host nil)
          (attempted nil))
      (cl-letf (((symbol-function 'agent-repl--webhost-call)
                 (lambda (&rest args) (push args attempted))))
        ;; Act
        (agent-repl-webhost-focus-moved)
        ;; Assert
        (should-not attempted)))))

(ert-deftest agent-repl-test-wh-focus-moves-are-hooked ()
  "Both of Emacs's focus edges run the relay."
  ;; Assert
  (should (memq #'agent-repl-webhost-focus-moved
                (default-value 'window-selection-change-functions)))
  (should (advice-function-member-p #'agent-repl-webhost-focus-moved
                                    after-focus-change-function)))

;;;; ---- Replay ----

(defmacro agent-repl-test-wh--with-order (order current &rest body)
  "Run BODY with ORDER as the drawn tab order and CURRENT the current workspace."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'agent-repl-roster-drawn-tab-order) (lambda () ,order))
             ((symbol-function 'agent-repl--ws-current-name) (lambda () ,current))
             ((symbol-function 'agent-repl--ws-by-ref-id) (lambda (id) (substring id 3))))
     ,@body))

(defun agent-repl-test-wh--load (status)
  "Deliver the host's `load-changed' at STATUS, the stage riding the event."
  (let ((last-input-event (list 'xwidget-event 'host-xwidget 'load-changed status)))
    (agent-repl--webhost-on-load 'load-changed)))


(ert-deftest agent-repl-test-wh-the-quiet-state-reaches-the-host-and-the-sidebar ()
  "Entering and leaving the quiet state are each one setQuiet call."
  (agent-repl-test-wh--with-host
    (let ((sidebar nil))
      (cl-letf (((symbol-function 'agent-repl-sidebar-view-set-quiet) (lambda (q) (push q sidebar))))
        ;; Act
        (agent-repl-webhost-set-quiet t)
        (agent-repl-webhost-set-quiet nil)
        ;; Assert
        (should (equal (mapcar (lambda (call) (and (string-search "h.setQuiet(true)" call) t))
                               (agent-repl-test-wh--sent "setQuiet"))
                       '(t nil)))
        (should (equal (reverse sidebar) '(t nil)))))))

(ert-deftest agent-repl-test-wh-the-quiet-state-with-no-host-tells-only-the-sidebar ()
  "With no host the quiet state reaches the sidebar alone."
  (agent-repl-test-wh--with-host
    (let ((agent-repl-test-wh--host nil) (attempted nil) (sidebar nil))
      (cl-letf (((symbol-function 'agent-repl--webhost-call) (lambda (&rest args) (push args attempted)))
                ((symbol-function 'agent-repl-sidebar-view-set-quiet) (lambda (q) (push q sidebar))))
        ;; Act
        (agent-repl-webhost-set-quiet t)
        ;; Assert
        (should-not attempted)
        (should (equal sidebar '(t)))))))

(ert-deftest agent-repl-test-wh-the-quiet-state-is-followed ()
  "The host follows the persistent-wifi quiet hook."
  (should (memq #'agent-repl-webhost-set-quiet (default-value 'agent-repl-persistent-wifi-quiet-functions))))

(ert-deftest agent-repl-test-wh-a-load-replays-every-page ()
  "A loaded host starts empty, so every page is handed to it again, in time."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (= 2 (length (agent-repl-test-wh--sent "ensure"))))))

(ert-deftest agent-repl-test-wh-a-load-loads-the-shown-page-now-and-the-rest-in-turn ()
  "The shown page is ensured plainly and shown; every other page is ensured in turn."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (agent-repl-webhost-show "alpha")
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (equal (agent-repl-test-wh--sent "ensure")
                   (list (agent-repl--webhost-script "ensure" "id-alpha" "http://ws-alpha.localhost:1/" nil nil)
                         (agent-repl--webhost-script "ensure" "id-beta" "http://ws-beta.localhost:1/" "after" nil))))))

(ert-deftest agent-repl-test-wh-a-reload-hands-its-start-with-the-shown-page ()
  "A replay after a reload hands the shown page the reload's start, then forgets it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (agent-repl-webhost-show "alpha")
    (setq agent-repl-test-wh--calls nil
          agent-repl--webhost-reload-started-ms 1700000000500)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (equal (agent-repl-test-wh--sent "ensure")
                   (list (agent-repl--webhost-script "ensure" "id-alpha" "http://ws-alpha.localhost:1/" nil 1700000000500))))
    (should-not agent-repl--webhost-reload-started-ms)))

(defmacro agent-repl-test-wh--after-reload (held shown &rest body)
  "Hold pages for HELD, show SHOWN, reload the host, then run BODY.
The calls sent before BODY are forgotten, so BODY reads only its own."
  (declare (indent 2))
  `(agent-repl-test-wh--with-host
     (dolist (ws ,held) (agent-repl-webhost-ensure-page ws 'shown))
     (agent-repl-webhost-show ,shown)
     (setq agent-repl--webhost-reload-started-ms 1700000000500)
     (agent-repl-test-wh--load "load-committed")
     (setq agent-repl-test-wh--calls nil)
     ,@body))

(ert-deftest agent-repl-test-wh-a-reload-with-many-held-pages-boots-exactly-the-shown-one ()
  "A reload with N held pages hands the host one: the shown page."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (dolist (ws '("a" "b" "c" "d" "e")) (agent-repl-webhost-ensure-page ws 'shown))
    (agent-repl-webhost-show "c")
    (setq agent-repl-test-wh--calls nil
          agent-repl--webhost-reload-started-ms 1700000000500)
    (agent-repl-test-wh--with-order '("a" "b" "c" "d" "e") "c"
      ;; Act
      (agent-repl-test-wh--load "load-committed"))
    ;; Assert
    (should (equal (agent-repl-test-wh--ensured-lanes) '(("c" . nil))))))

(ert-deftest agent-repl-test-wh-a-reload-keeps-every-other-page-held-and-deferred ()
  "Every page not shown stays held across the reload, deferred until it is shown."
  (agent-repl-test-wh--after-reload '("alpha" "beta" "gamma") "alpha"
    ;; Assert
    (should (agent-repl-webhost-has-page-p "beta"))
    (should (agent-repl-webhost-has-page-p "gamma"))
    (should (agent-repl--webhost-deferred-p "id-beta"))
    (should-not (agent-repl--webhost-deferred-p "id-alpha"))
    (should (eq (agent-repl-webhost-page-reason "beta") 'shown))))

(ert-deftest agent-repl-test-wh-a-hidden-page-reloads-when-it-is-shown ()
  "Showing a deferred page hands it to the host, then shows it."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    ;; Act
    (agent-repl-webhost-show "beta")
    ;; Assert
    (should (equal (seq-filter (lambda (script) (or (string-search "h.ensure(" script) (string-search "h.show(" script)))
                               (reverse (mapcar #'car agent-repl-test-wh--calls)))
                   (list (agent-repl--webhost-script "ensure" "id-beta" "http://ws-beta.localhost:1/" nil nil)
                         (agent-repl--webhost-script "show" "id-beta" nil))))
    (should-not (agent-repl--webhost-deferred-p "id-beta"))))

(ert-deftest agent-repl-test-wh-a-handed-over-page-is-not-handed-over-again ()
  "A page shown once after the reload is the host's: showing it again ensures nothing."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    (agent-repl-webhost-show "beta")
    (agent-repl-webhost-show "alpha")
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-webhost-show "beta")
    ;; Assert
    (should-not (agent-repl-test-wh--sent "ensure"))))

(ert-deftest agent-repl-test-wh-a-deferred-page-is-re-pointed-without-a-host-call ()
  "A handover's re-point of a deferred page moves its URL here and boots nothing."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
               (lambda (ws) (format "http://ws-%s.localhost:2/" ws))))
      ;; Act
      (agent-repl-webhost-reload-page "beta"))
    ;; Assert
    (should-not (agent-repl-test-wh--sent "ensure"))
    (should-not (agent-repl-test-wh--sent "reload"))
    (should (equal (agent-repl--webhost-page-url "id-beta") "http://ws-beta.localhost:2/"))
    (should (agent-repl--webhost-deferred-p "id-beta"))))

(ert-deftest agent-repl-test-wh-an-ensure-of-a-deferred-page-hands-it-over ()
  "An ensure of a deferred page, for the same reason, hands it to the host."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    ;; Act
    (agent-repl-webhost-ensure-page "beta" 'shown)
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "ensure"))))
    (should-not (agent-repl--webhost-deferred-p "id-beta"))))

(defun agent-repl-test-wh--page-states-of (ws)
  "Every page-state report sent for WS, oldest first."
  (mapcar #'cadr (seq-filter (lambda (sent) (equal (car sent) ws))
                             (reverse agent-repl-test-wh--page-states))))

(ert-deftest agent-repl-test-wh-a-reload-restates-each-page-it-deferred-not-held ()
  "A reload restates every page it deferred not held: the host holds no frame for it.
2026-11-27: every handover restated a dozen deferred pages held against a
census of a few frames (daemon.server.host_frames cause=emacs_only)."
  (agent-repl-test-wh--after-reload '("alpha" "beta" "gamma") "alpha"
    ;; Assert
    (should (equal (agent-repl-test-wh--page-states-of "beta") '((:arm :not-held :value nil))))
    (should (equal (agent-repl-test-wh--page-states-of "gamma") '((:arm :not-held :value nil))))))

(ert-deftest agent-repl-test-wh-a-reload-restates-nothing-of-the-shown-page ()
  "The shown page is handed to the reloaded host at once, so nothing restates it."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    ;; Assert
    (should-not (agent-repl-test-wh--page-states-of "alpha"))))

(ert-deftest agent-repl-test-wh-a-handed-over-page-is-restated-held-with-its-reason ()
  "Showing a deferred page hands it over and restates it held, under its own reason."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    (setq agent-repl-test-wh--page-states nil)
    ;; Act
    (agent-repl-webhost-show "beta")
    ;; Assert
    (should (equal (agent-repl-test-wh--page-states-of "beta") '((:arm :held :value :shown))))))

(ert-deftest agent-repl-test-wh-a-deferred-page-of-no-known-workspace-restates-nothing ()
  "A page whose workspace its id does not name has no ref, and restates nothing."
  (agent-repl-test-wh--with-host
    ;; Arrange
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id) #'ignore))
      ;; Act
      (agent-repl--webhost-defer-page "id-alpha"))
    ;; Assert
    (should (agent-repl--webhost-deferred-p "id-alpha"))
    (should-not agent-repl-test-wh--page-states)))

(ert-deftest agent-repl-test-wh-a-deferred-page-answers-deferred ()
  "A page a reload deferred answers deferred by its workspace; the shown one does not."
  (agent-repl-test-wh--after-reload '("alpha" "beta") "alpha"
    ;; Assert
    (should (agent-repl-webhost-page-deferred-p "beta"))
    (should-not (agent-repl-webhost-page-deferred-p "alpha"))))

(ert-deftest agent-repl-test-wh-ws-of-names-the-workspace-of-a-known-id ()
  "A page id resolves to the workspace whose ref carries it."
  (agent-repl-test-wh--with-host
    ;; Act / Assert
    (should (equal (agent-repl--webhost-ws-of "id-alpha") "alpha"))))

(ert-deftest agent-repl-test-wh-ws-of-answers-nil-for-an-unknown-id ()
  "An id no workspace's ref carries resolves to nil."
  (agent-repl-test-wh--with-host
    (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id) #'ignore))
      ;; Act / Assert
      (should-not (agent-repl--webhost-ws-of "id-alpha")))))

(ert-deftest agent-repl-test-wh-ws-of-is-the-one-id-lookup-in-webhost ()
  "Every id-to-workspace lookup in webhost.el goes through `agent-repl--webhost-ws-of'."
  (let ((source (with-temp-buffer
                  (insert-file-contents (expand-file-name "webhost.el" agent-repl-test-wh--lisp-dir))
                  (buffer-string)))
        (hits 0)
        (start 0))
    (while (string-match "(agent-repl--ws-by-ref-id " source start)
      (setq hits (1+ hits) start (match-end 0)))
    ;; Assert: the helper's own call is the one.
    (should (= hits 1))))

(ert-deftest agent-repl-test-wh-a-reload-records-the-pages-it-deferred ()
  "A reload's replay records how many pages it deferred."
  (let ((logged nil))
    (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into logged)))
      (agent-repl-test-wh--after-reload '("alpha" "beta" "gamma") "alpha"
        nil))
    (should (seq-some (lambda (text) (string-search "elisp.webhost.replay-shown-only deferred=2 adopting=0" text)) logged))))

(ert-deftest agent-repl-test-wh-a-reload-loads-a-mid-adopt-page-at-once ()
  "A reload still hands over at once a page whose workspace waits on its adopt."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (dolist (ws '("a" "b" "c")) (agent-repl-webhost-ensure-page ws 'shown))
    (agent-repl-webhost-show "a")
    (setq agent-repl-test-wh--calls nil
          agent-repl--webhost-reload-started-ms 1700000000500)
    (cl-letf (((symbol-function 'agent-repl-host-adopting-p) (lambda (ws) (equal ws "c"))))
      ;; Act
      (agent-repl-test-wh--load "load-committed"))
    ;; Assert
    (should (equal (agent-repl-test-wh--ensured-lanes) '(("a" . nil) ("c" . nil))))
    (should (agent-repl--webhost-deferred-p "id-b"))))

(ert-deftest agent-repl-test-wh-a-reload-of-the-host-records-its-start ()
  "Navigating the host for a reload records the instant the reload began."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000500))
              ((symbol-function 'agent-repl-webhost-url) (lambda (_conn) "http://host.localhost:2/?host=1"))
              ((symbol-function 'agent-repl--frontend-webview-navigate-widget) (lambda (_xw _url) nil)))
      ;; Act
      (agent-repl-test-wh--reload-and-answer 'conn))
    ;; Assert
    (should (equal agent-repl--webhost-reload-started-ms 1700000000500))))

(defun agent-repl-test-wh--ensured-lanes ()
  "Each ensure sent, as (WORKSPACE . LANE), LANE nil for a plain ensure."
  (mapcar (lambda (script)
            (string-match "\"id-\\([a-z0-9]+\\)\",\"[^\"]*\",\\(?:null\\|\"\\([a-z]+\\)\"\\),\\(?:null\\|[0-9]+\\))" script)
            (cons (match-string 1 script) (match-string 2 script)))
          (agent-repl-test-wh--sent "ensure")))

(ert-deftest agent-repl-test-wh-the-in-turn-pages-are-handed-over-in-two-lanes ()
  "The pages after the current tab go in one lane, those before it in the other.
The current tab's page, not shown here, is the nearest of all."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (dolist (ws '("a" "b" "c" "d" "e")) (agent-repl-webhost-ensure-page ws 'shown))
    (setq agent-repl-test-wh--calls nil)
    (agent-repl-test-wh--with-order '("a" "b" "c" "d" "e") "c"
      ;; Act
      (agent-repl-test-wh--load "load-committed"))
    ;; Assert
    (should (equal (agent-repl-test-wh--ensured-lanes)
                   '(("c" . "after") ("d" . "after") ("e" . "after") ("b" . "before") ("a" . "before"))))))

(ert-deftest agent-repl-test-wh-the-lanes-halve-the-ring ()
  "The lanes wrap around the ring, and the lane after takes the odd one out."
  ;; Arrange
  (let ((tabs (mapcar #'number-to-string (number-sequence 1 11))))
    (dolist (case `((,tabs "10" ("11" "1" "2" "3" "4") ("9" "8" "7" "6" "5"))
                    (,tabs "1" ("2" "3" "4" "5" "6") ("11" "10" "9" "8" "7"))
                    (,(butlast tabs) "10" ("1" "2" "3" "4" "5") ("9" "8" "7" "6"))
                    (("1" "2") "1" ("2") ())
                    (("1") "1" () ())))
      (agent-repl-test-wh--with-host
        (agent-repl-test-wh--with-order (nth 0 case) (nth 1 case)
          ;; Act
          (let* ((ids (lambda (names) (mapcar (lambda (ws) (concat "id-" ws)) names)))
                 (lanes (agent-repl--webhost-replay-lanes
                         (funcall ids (remove (nth 1 case) (nth 0 case))))))
            ;; Assert
            (should (equal lanes (cons (funcall ids (nth 2 case))
                                       (funcall ids (nth 3 case)))))))))))

(ert-deftest agent-repl-test-wh-a-lane-skips-a-tab-with-no-page ()
  "A tab whose page the host does not hold keeps its place in its lane, empty."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-order '("a" "b" "c" "d" "e") "a"
      ;; Act
      (let ((lanes (agent-repl--webhost-replay-lanes '("id-c" "id-e"))))
        ;; Assert
        (should (equal lanes '(("id-c") . ("id-e"))))))))

(ert-deftest agent-repl-test-wh-a-page-with-no-tab-goes-to-the-shorter-lane ()
  "A page whose workspace has no drawn tab goes after the tabbed ones, in the shorter lane."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-order '("a" "b") "a"
      ;; Act
      (let ((lanes (agent-repl--webhost-replay-lanes '("id-y" "id-b" "id-z"))))
        ;; Assert
        (should (equal lanes '(("id-b" "id-z") . ("id-y"))))))))

(ert-deftest agent-repl-test-wh-with-no-current-tab-every-page-alternates-lanes ()
  "With no current tab every page goes to the shorter lane, in the order given."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-order '("a" "b" "c") nil
      ;; Act
      (let ((lanes (agent-repl--webhost-replay-lanes '("id-a" "id-b" "id-c"))))
        ;; Assert
        (should (equal lanes '(("id-a" "id-c") . ("id-b"))))))))

(ert-deftest agent-repl-test-wh-a-load-loads-a-mid-adopt-page-at-once ()
  "A page whose workspace waits on its adopt is ensured plainly, out of every lane."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (dolist (ws '("a" "b" "c")) (agent-repl-webhost-ensure-page ws 'shown))
    (setq agent-repl-test-wh--calls nil)
    (agent-repl-test-wh--with-order '("a" "b" "c") "a"
      (cl-letf (((symbol-function 'agent-repl-host-adopting-p) (lambda (ws) (equal ws "c"))))
        ;; Act
        (agent-repl-test-wh--load "load-committed")))
    ;; Assert
    (should (equal (agent-repl-test-wh--ensured-lanes)
                   '(("c" . nil) ("a" . "after") ("b" . "after"))))))

(ert-deftest agent-repl-test-wh-the-replay-records-the-mid-adopt-pages ()
  "A load records how many pages it loaded at once for their adopts."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (let ((logged nil))
      (agent-repl-test-wh--with-order '("alpha") nil
        (cl-letf (((symbol-function 'agent-repl-host-adopting-p) (lambda (_ws) t))
                  ((symbol-function 'agent-repl--emit-info)
                   (agent-repl-test--record-into logged)))
          ;; Act
          (agent-repl-test-wh--load "load-committed")))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "elisp.webhost.replay-in-turn after=0 before=0 adopting=1" text)) logged)))))

(ert-deftest agent-repl-test-wh-the-replay-records-the-pages-handed-over-in-turn ()
  "A load records how many pages it handed over in turn."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-test-wh--load "load-committed"))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "elisp.webhost.replay-in-turn after=1 before=0" text)) logged)))))

(ert-deftest agent-repl-test-wh-a-load-replays-the-shown-page ()
  "A loaded host shows the page Emacs stands on again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "show"))))))

;;;; ---- A held-back page ----

(ert-deftest agent-repl-test-wh-hold-back-tells-the-host-the-page-and-its-dir ()
  "Holding a page back hands the host its id and the dir its load button names."
  ;; Arrange
  (agent-repl-test-wh--with-host
    ;; Act
    (agent-repl-webhost-hold-back "alpha")
    ;; Assert
    (should (equal (agent-repl-test-wh--sent "holdBack")
                   (list (agent-repl--webhost-script "holdBack" "id-alpha" "/tmp/alpha"))))
    (should (agent-repl-webhost-held-back-p "alpha"))))

(ert-deftest agent-repl-test-wh-hold-back-is-recorded-once ()
  "Holding the same page back again records nothing new."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-webhost-hold-back "alpha")
        (agent-repl-webhost-hold-back "alpha"))
      ;; Assert
      (should (= 1 (seq-count (lambda (text) (string-search "elisp.webhost.page-held-back ws=alpha" text))
                              logged))))))

(ert-deftest agent-repl-test-wh-hold-back-of-an-unregistered-workspace-signals ()
  "A workspace with no ref has no page to hold back: an error, recorded at ERROR."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl-host-ref) (lambda (_ws) nil))
                ((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into logged)))
        ;; Act / Assert
        (should-error (agent-repl-webhost-hold-back "alpha"))
        (should (seq-some (lambda (text) (string-search "elisp.webhost.hold-back-unregistered ws=alpha" text))
                          logged))
        (should-not (agent-repl-test-wh--sent "holdBack"))))))

(ert-deftest agent-repl-test-wh-ensuring-a-held-back-page-ends-the-hold ()
  "A page the host is asked to hold is held back no longer."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-hold-back "alpha")
    ;; Act
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should-not (agent-repl-webhost-held-back-p "alpha"))))

(ert-deftest agent-repl-test-wh-removing-a-held-back-page-ends-the-hold ()
  "A removed workspace's page is held back no longer."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-hold-back "alpha")
    ;; Act
    (agent-repl-webhost-remove "alpha")
    ;; Assert
    (should-not (agent-repl-webhost-held-back-p "alpha"))))

(ert-deftest agent-repl-test-wh-a-load-replays-a-shown-held-back-page-before-its-show ()
  "A loaded host is told the shown page is held back, then shown it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (cl-letf (((symbol-function 'agent-repl-page-unload-note-shown) #'ignore))
      (agent-repl-webhost-hold-back "alpha")
      (agent-repl-webhost-show "alpha"))
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (let ((scripts (reverse (mapcar #'car agent-repl-test-wh--calls))))
      (should (equal (seq-filter (lambda (script) (or (string-search "h.holdBack(" script)
                                                      (string-search "h.show(" script)))
                                 scripts)
                     (list (agent-repl--webhost-script "holdBack" "id-alpha" "/tmp/alpha")
                           (agent-repl--webhost-script "show" "id-alpha")))))))

(ert-deftest agent-repl-test-wh-a-load-replays-no-hold-for-a-page-not-shown ()
  "A page held back and left is not handed to a host that loads."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-hold-back "alpha")
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should-not (agent-repl-test-wh--sent "holdBack"))))

;;;; ---- The sidebar's web view follows the host (sidebar-view.el) ----

(defmacro agent-repl-test-wh--with-sidebar-told (&rest body)
  "Run BODY with every call the host makes on the sidebar recorded in `told'.
`told' holds (FUNCTION . ARGS), newest first."
  (declare (indent 0))
  `(let ((told nil))
     (cl-letf (((symbol-function 'agent-repl-sidebar-view-mark-shown)
                (lambda (&rest args) (push (cons 'mark-shown args) told)))
               ((symbol-function 'agent-repl-sidebar-view-follow-daemon)
                (lambda (&rest args) (push (cons 'follow-daemon args) told)))
               ((symbol-function 'agent-repl-sidebar-view-set-log-level)
                (lambda (&rest args) (push (cons 'set-log-level args) told)))
               ((symbol-function 'agent-repl-sidebar-view-focus-moved)
                (lambda (&rest args) (push (cons 'focus-moved args) told)))
               ((symbol-function 'agent-repl-sidebar-view-navigate)
                (lambda (&rest args) (push (cons 'navigate args) told)))
               ((symbol-function 'agent-repl-sidebar-view-kill)
                (lambda (&rest args) (push (cons 'kill args) told))))
       ,@body)))

(ert-deftest agent-repl-test-wh-showing-a-page-marks-its-row-in-the-sidebar ()
  "The sidebar's highlight moves with the page the host shows."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (agent-repl-webhost-show "alpha")
      (should (equal told '((mark-shown "id-alpha")))))))

(ert-deftest agent-repl-test-wh-showing-the-shown-page-marks-nothing-again ()
  "A show of the page already shown leaves the sidebar alone too."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (agent-repl-webhost-show "alpha")
      (agent-repl-webhost-show "alpha")
      (should (equal told '((mark-shown "id-alpha")))))))

(ert-deftest agent-repl-test-wh-following-a-daemon-points-the-sidebar-at-it ()
  "A handover points the sidebar at the daemon the host follows."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (setq agent-repl-test-wh--successor (agent-repl-test-wh--conn "127.0.0.1:2"))
      (agent-repl-webhost-follow-daemon)
      (should (equal told '((follow-daemon "http://host.localhost:2")))))))

(ert-deftest agent-repl-test-wh-a-log-level-reaches-the-sidebar ()
  "A log level window raises the sidebar with the host."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (let ((agent-repl--webhost-log-level nil))
        (agent-repl-webhost-set-log-level 'debug 1792000000000)
        (should (equal told '((set-log-level debug 1792000000000))))))))

(ert-deftest agent-repl-test-wh-a-focus-move-reaches-the-sidebar ()
  "Emacs moving its focus is told to the sidebar as to the pages."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (agent-repl-webhost-focus-moved)
      (should (equal told '((focus-moved "window")))))))

(ert-deftest agent-repl-test-wh-using-the-composer-reaches-the-sidebar ()
  "A key or a click in the composer is told to the sidebar as to the pages."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (agent-repl-webhost-composer-used)
      (should (equal told '((focus-moved "composer")))))))

(ert-deftest agent-repl-test-wh-a-host-reload-reloads-the-sidebar-on-the-same-daemon ()
  "The sidebar reloads with the host, onto the daemon the host reloads onto."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget) #'ignore))
        (let ((conn (agent-repl-test-wh--conn "127.0.0.1:3")))
          (setq agent-repl-test-wh--primary conn)
          (agent-repl--webhost-navigate)
          (should (equal told (list (list 'navigate conn)))))))))

(ert-deftest agent-repl-test-wh-killing-the-host-kills-the-sidebar ()
  "The sidebar goes with the host."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-sidebar-told
      (let ((agent-repl--webhost-buffer (generate-new-buffer " *wh-kill*")))
        (cl-letf (((symbol-function 'agent-repl--frontend-kill-webview) #'kill-buffer))
          (agent-repl-webhost-kill))
        (should (equal told '((kill))))))))

;;;; ---- The sidebar's offset ----

(ert-deftest agent-repl-test-wh-the-sidebar-offset-is-told-to-the-host ()
  "A measured offset is handed to the host."
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-set-sidebar-offset 12)
    (should (equal (agent-repl-test-wh--sent "setSidebarOffset")
                   (list (agent-repl--webhost-script "setSidebarOffset" 12))))))

(ert-deftest agent-repl-test-wh-the-same-sidebar-offset-is-told-once ()
  "An offset the host already has sends nothing."
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-set-sidebar-offset 12)
    (agent-repl-webhost-set-sidebar-offset 12)
    (should (= 1 (length (agent-repl-test-wh--sent "setSidebarOffset"))))))

(ert-deftest agent-repl-test-wh-a-loading-host-is-handed-the-sidebar-offset ()
  "A host that loads is handed the offset it lost."
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-sidebar-offset 9)
    (agent-repl--webhost-replay)
    (should (equal (agent-repl-test-wh--sent "setSidebarOffset")
                   (list (agent-repl--webhost-script "setSidebarOffset" 9))))))

(ert-deftest agent-repl-test-wh-a-loading-host-is-handed-no-level-offset ()
  "Both windows level, the host's own zero stands and nothing is sent."
  (agent-repl-test-wh--with-host
    (agent-repl--webhost-replay)
    (should-not (agent-repl-test-wh--sent "setSidebarOffset"))))

;;;; ---- The log level window ----

(ert-deftest agent-repl-test-wh-set-log-level-tells-the-host-the-window ()
  "A raised level is sent to the host with its window's end."
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-log-level nil))
      (agent-repl-webhost-set-log-level 'debug 1792000000000)
      (should (equal (agent-repl-test-wh--sent "setLogLevel")
                     (list (agent-repl--webhost-script "setLogLevel" "debug" 1792000000000)))))))

(ert-deftest agent-repl-test-wh-set-log-level-info-closes-the-window ()
  "Info, with no end, is sent as the close and forgets the window."
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-log-level '(debug . 1792000000000)))
      (agent-repl-webhost-set-log-level 'info nil)
      (should (null agent-repl--webhost-log-level))
      (should (string-search "h.setLogLevel(\"info\",null)" (car (agent-repl-test-wh--sent "setLogLevel")))))))

(ert-deftest agent-repl-test-wh-a-load-replays-a-standing-log-level-window ()
  "A host that loads while a window stands is raised again."
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-log-level nil))
      (agent-repl-webhost-set-log-level 'debug (round (* 1000 (+ (float-time) 60))))
      (setq agent-repl-test-wh--calls nil)
      (agent-repl-test-wh--load "load-committed")
      (should (= 1 (length (agent-repl-test-wh--sent "setLogLevel")))))))

(ert-deftest agent-repl-test-wh-a-load-replays-no-ended-log-level-window ()
  "A window that has ended is not handed to a host that loads after it."
  (agent-repl-test-wh--with-host
    (let ((agent-repl--webhost-log-level (cons 'debug (round (* 1000 (- (float-time) 1))))))
      (agent-repl-test-wh--load "load-committed")
      (should (null (agent-repl-test-wh--sent "setLogLevel"))))))

(ert-deftest agent-repl-test-wh-a-load-replays-each-pages-state ()
  "A loaded host gets every page's gate slot again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    (agent-repl-webhost-set-held-ingress "alpha" [])
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "setGateDock"))))
    (should (= 1 (length (agent-repl-test-wh--sent "setHeldIngress"))))))

(ert-deftest agent-repl-test-wh-a-load-replays-the-gate-slot-of-a-workspace-with-no-page ()
  "A loaded host gets the gate slot of a workspace whose page is unloaded."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-set-gate-dock "alpha" 90)
    (agent-repl-webhost-remove "alpha" 'unloading)
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "setGateDock"))))))

(ert-deftest agent-repl-test-wh-a-load-replays-once-at-commit ()
  "Of a navigation's stages only the commit replays."
  (dolist (case '(("load-started" . 0) ("load-redirected" . 0)
                  ("load-committed" . 1) ("load-finished" . 0)))
    ;; Arrange
    (agent-repl-test-wh--with-host
      (agent-repl-webhost-ensure-page "alpha" 'shown)
      (setq agent-repl-test-wh--calls nil)
      ;; Act
      (agent-repl-test-wh--load (car case))
      ;; Assert
      (should (= (cdr case) (length (agent-repl-test-wh--sent "ensure")))))))

(ert-deftest agent-repl-test-wh-another-event-replays-nothing ()
  "Only a load replays."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl-test-wh--calls nil)
    ;; Act
    (let ((last-input-event '(xwidget-event host-xwidget decide-policy)))
      (agent-repl--webhost-on-load 'decide-policy))
    ;; Assert
    (should (null agent-repl-test-wh--calls))))

(ert-deftest agent-repl-test-wh-the-load-handler-takes-the-one-argument-live-hosts-pass ()
  "A host's installed callback outlives a hot reload and calls the handler with one argument."
  ;; Act
  (let ((arity (func-arity #'agent-repl--webhost-on-load)))
    ;; Assert
    (should (equal arity '(1 . 1)))))

(ert-deftest agent-repl-test-wh-the-load-watch-keeps-the-prior-handler ()
  "The xwidget's own handler still gets every event."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((props nil) (seen nil))
      (cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (plist-get props prop)))
                ((symbol-function 'xwidget-put) (lambda (_xw prop value) (setq props (plist-put props prop value)))))
        (setq props (list 'callback (lambda (_xw event) (push event seen))))
        (agent-repl--webhost-watch-load 'host-xwidget)
        ;; Act
        (let ((last-input-event '(xwidget-event host-xwidget load-changed "load-finished")))
          (funcall (plist-get props 'callback) 'host-xwidget 'load-changed)))
      ;; Assert
      (should (equal seen '(load-changed))))))

(ert-deftest agent-repl-test-wh-the-load-watch-replays-at-the-events-commit ()
  "The watch reads the load's status off the event and replays at its commit."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl-test-wh--calls nil)
    (let ((props nil))
      (cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (plist-get props prop)))
                ((symbol-function 'xwidget-put) (lambda (_xw prop value) (setq props (plist-put props prop value)))))
        (agent-repl--webhost-watch-load 'host-xwidget)
        ;; Act
        (let ((last-input-event '(xwidget-event host-xwidget load-changed "load-committed")))
          (funcall (plist-get props 'callback) 'host-xwidget 'load-changed))))
    ;; Assert
    (should (= 1 (length (agent-repl-test-wh--sent "ensure"))))))

;;;; ---- The boot, read at the load ----

(defun agent-repl-test-wh--boot-reads ()
  "The boot reads sent, each as (SCRIPT . CALLBACK), oldest first."
  (seq-filter (lambda (call) (equal (car call) (agent-repl--webview-boot-script "agentReplHost")))
              (reverse agent-repl-test-wh--calls)))

(ert-deftest agent-repl-test-wh-a-finished-load-reads-the-hosts-boot ()
  "At the host's load-finished its boot is asked for, answered by symbol."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    ;; Act
    (agent-repl-test-wh--load "load-finished")
    ;; Assert
    (should (equal (agent-repl-test-wh--boot-reads)
                   (list (cons (agent-repl--webview-boot-script "agentReplHost") 'agent-repl--webhost-on-boot))))))

(ert-deftest agent-repl-test-wh-a-committed-load-reads-no-boot ()
  "The commit replays; only the finish reads the boot."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
    ;; Act
    (agent-repl-test-wh--load "load-committed")
    ;; Assert
    (should-not (agent-repl-test-wh--boot-reads))))

(ert-deftest agent-repl-test-wh-the-blank-documents-finish-reads-no-boot ()
  "WebKit's about:blank is not the host's page, so it has no boot to read."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "about:blank"
      ;; Act
      (agent-repl-test-wh--load "load-finished")
      ;; Assert
      (should-not (agent-repl-test-wh--boot-reads)))))

(ert-deftest agent-repl-test-wh-a-strayed-documents-finish-reads-no-boot ()
  "An outward site the host strayed to is not the host's page."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "https://example.com/"
      ;; Act
      (agent-repl-test-wh--load "load-finished")
      ;; Assert
      (should-not (agent-repl-test-wh--boot-reads)))))

(ert-deftest agent-repl-test-wh-the-boot-script-asks-for-the-pages-own-global ()
  "Each web view's page is asked whether the global it hands Emacs is defined."
  ;; Act
  (let ((script (agent-repl--webview-boot-script "agentReplSidebar")))
    ;; Assert
    (should (string-prefix-p "JSON.stringify({started:!!window.agentReplSidebar," script))))

(defun agent-repl-test-wh--boot-logged (raw)
  "Record the host's RAW boot answer and return (LEVEL . LINE) for every line logged."
  (agent-repl-test-wh--leveled (lambda () (agent-repl--webhost-on-boot raw))))

(ert-deftest agent-repl-test-wh-a-boot-that-threw-is-recorded-at-error-naming-each-error ()
  "Every error the page kept is named, at ERROR."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--boot-logged
                   "{\"started\":false,\"hooked\":true,\"errors\":[\"error: ReferenceError: Cannot access uninitialized variable. at http://h/assets/app-1.js:1:15005\"]}")))
      ;; Assert
      (should (equal logged
                     '((error . "elisp.webview.boot-errors view=host started=nil errors=(\"error: ReferenceError: Cannot access uninitialized variable. at http://h/assets/app-1.js:1:15005\")")))))))

(ert-deftest agent-repl-test-wh-a-boot-without-errors-is-recorded-at-info ()
  "A host that threw nothing is recorded at INFO, started or not yet."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--boot-logged "{\"started\":true,\"hooked\":true,\"errors\":[]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webview.boot-state view=host started=t hooked=t")))))))

(ert-deftest agent-repl-test-wh-a-page-without-the-error-hook-says-so ()
  "A page from a build before the hook has kept no errors, and the record says so."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--boot-logged "{\"started\":false,\"hooked\":false,\"errors\":[]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webview.boot-state view=host started=nil hooked=nil")))))))

(ert-deftest agent-repl-test-wh-an-unreadable-boot-answer-is-recorded-at-error ()
  "An answer that is not JSON is an ERROR naming it, never dropped."
  (agent-repl-test--with-clean-state
    ;; Act
    (let ((logged (agent-repl-test-wh--boot-logged "not json")))
      ;; Assert
      (should (equal (mapcar #'car logged) '(error)))
      (should (string-prefix-p "elisp.webview.boot-unreadable view=host raw=\"not json\"" (cdar logged))))))

;;;; ---- The callback by name ----

(defmacro agent-repl-test-wh--with-props (props &rest body)
  "Run BODY with the xwidget's properties held in the plist variable PROPS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (plist-get ,props prop)))
             ((symbol-function 'xwidget-put)
              (lambda (_xw prop value) (setq ,props (plist-put ,props prop value)))))
     ,@body))

(ert-deftest agent-repl-test-wh-the-load-watch-installs-the-callback-by-name ()
  "The host's callback is a symbol, so a hot reload reaches it."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((props (list 'callback 'xwidget-webkit-callback)))
      (agent-repl-test-wh--with-props props
        ;; Act
        (agent-repl--webhost-watch-load 'host-xwidget))
      ;; Assert
      (should (eq (plist-get props 'callback) 'agent-repl--webhost-callback)))))

(ert-deftest agent-repl-test-wh-the-installed-callback-reaches-a-redefined-handler ()
  "A handler redefined after the host was watched is the one a load runs."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((props nil) (seen nil))
      (agent-repl-test-wh--with-props props
        (agent-repl--webhost-watch-load 'host-xwidget)
        (cl-letf (((symbol-function 'agent-repl--webhost-on-load)
                   (lambda (event-type &optional _status) (push event-type seen))))
          ;; Act
          (funcall (plist-get props 'callback) 'host-xwidget 'load-changed)))
      ;; Assert
      (should (equal seen '(load-changed))))))

(ert-deftest agent-repl-test-wh-a-rewatch-replaces-an-earlier-builds-closure ()
  "A host an earlier build wrapped in a closure is put back on the callback by name."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((props (list 'callback (lambda (_xw _event) 'earlier-build))))
      (agent-repl-test-wh--with-props props
        ;; Act
        (agent-repl--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'callback) 'agent-repl--webhost-callback)))))

(ert-deftest agent-repl-test-wh-a-rewatch-restores-the-creators-handler-as-prior ()
  "The closure held the creator's handler, so that handler runs first again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((props (list 'callback (lambda (_xw _event) 'earlier-build))))
      (agent-repl-test-wh--with-props props
        ;; Act
        (agent-repl--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'agent-repl-prior-callback) 'xwidget-webkit-callback)))))

(ert-deftest agent-repl-test-wh-a-rewatch-keeps-a-host-already-called-by-name ()
  "A host already on the callback by name keeps the prior handler it was watched with."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let* ((prior (lambda (_xw _event) 'prior))
           (props (list 'callback prior)))
      (agent-repl-test-wh--with-props props
        (agent-repl--webhost-watch-load 'host-xwidget)
        ;; Act
        (agent-repl--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'agent-repl-prior-callback) prior)))))

(ert-deftest agent-repl-test-wh-a-rewatch-without-a-host-touches-nothing ()
  "With no host there is no callback to put back."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((agent-repl-test-wh--host nil) (props nil))
      (agent-repl-test-wh--with-props props
        ;; Act
        (agent-repl--webhost-rewatch))
      ;; Assert
      (should (null props)))))

(ert-deftest agent-repl-test-wh-a-rewatch-is-logged ()
  "Putting a host back on the callback by name is recorded with what it replaced."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let* ((closure (lambda (_xw _event) 'earlier-build))
           (props (list 'callback closure))
           (logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        (agent-repl-test-wh--with-props props
          ;; Act
          (agent-repl--webhost-rewatch)))
      ;; Assert
      (should (member (format "elisp.webhost.rewatched replaced=%s" (type-of closure)) logged)))))

;;;; ---- Reload ----

(ert-deftest agent-repl-test-wh-a-reload-burst-reloads-the-host-once ()
  "A rollout's burst of pushes reloads the host once, on the next turn."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((armed 0))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (setq armed (1+ armed)) 'reload-timer)))
        ;; Act
        (agent-repl-webhost-reload)
        (agent-repl-webhost-reload))
      ;; Assert
      (should (= armed 1)))))

(ert-deftest agent-repl-test-wh-a-deploy-reloads-the-host-once-per-build ()
  "Pushes naming one build, over several turns, reload the host once; a new build again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let ((reloads nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (push agent-repl--webhost-build reloads) 'reload-timer)))
        ;; Act
        (dolist (build '("Web2" "Web2" "Web2" "Web3"))
          (setq agent-repl--webhost-reload-timer nil)
          (agent-repl-webhost-reload-onto build)))
      ;; Assert
      (should (equal (length reloads) 2))
      (should (equal agent-repl--webhost-build "Web3")))))

(ert-deftest agent-repl-test-wh-a-reload-of-unnamed-build-forgets-the-deploys ()
  "A reload nobody named a build for (a handover's) forgets the deploy's build."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) 'reload-timer)))
      (agent-repl-webhost-reload-onto "Web2")
      (setq agent-repl--webhost-reload-timer nil)
      ;; Act
      (agent-repl-webhost-reload))
    ;; Assert
    (should (null agent-repl--webhost-build))))

(ert-deftest agent-repl-test-wh-a-reload-navigates-the-host-to-its-url ()
  "The host is navigated to the host page on the daemon."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri))))
        ;; Act
        (agent-repl-test-wh--reload-and-answer (agent-repl-test-wh--conn "127.0.0.1:4242")))
      ;; Assert
      (should (equal navigated "http://host.localhost:4242/?host=1&reload=1")))))

(ert-deftest agent-repl-test-wh-a-reload-clears-the-burst ()
  "Once the host reloaded, the next rollout reloads it again."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (setq agent-repl--webhost-reload-timer 'reload-timer)
    (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget) #'ignore))
      ;; Act
      (setq agent-repl-test-wh--primary (agent-repl-test-wh--conn "127.0.0.1:4242"))
      (agent-repl--webhost-reload-now))
    ;; Assert
    (should (null agent-repl--webhost-reload-timer))))

;;;; ---- The host's address ----

(ert-deftest agent-repl-test-wh-the-host-url-is-on-the-daemons-port ()
  "The host page is served by the daemon, at a host name of its own."
  ;; Arrange
  (let ((conn (agent-repl-test-wh--conn "127.0.0.1:5151")))
    ;; Act / Assert
    (should (equal (agent-repl-webhost-url conn) "http://host.localhost:5151/?host=1"))))

(ert-deftest agent-repl-test-wh-a-host-url-without-an-address-signals ()
  "A host addressed at nothing is refused loudly."
  ;; Arrange
  (let ((conn (agent-repl-test-wh--conn nil)))
    ;; Act / Assert
    (should-error (agent-repl-webhost-url conn))))

;;;; ---- The host's buffer ----

(ert-deftest agent-repl-test-wh-the-host-buffer-refuses-a-foreign-kill ()
  "A perspective killing its buffers must not take every page with it."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (cl-letf (((symbol-function 'agent-repl--emit-info) #'ignore))
      ;; Act / Assert
      (should-not (agent-repl--webhost-refuse-kill)))))

(ert-deftest agent-repl-test-wh-a-refused-kill-is-recorded-at-info ()
  "The refusal is recorded at info, never silent and never warn."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let (informed warned)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into informed))
                ((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warned)))
        ;; Act
        (agent-repl--webhost-refuse-kill))
      ;; Assert
      (should (string-prefix-p "elisp.webhost.kill-refused" (car informed)))
      (should-not warned))))

(ert-deftest agent-repl-test-wh-the-host-buffer-allows-its-own-kill ()
  "This module's own kill goes through."
  ;; Arrange
  (let ((agent-repl--webhost-killing t))
    ;; Act / Assert
    (should (agent-repl--webhost-refuse-kill))))

;;;; ---- The host's reload generation ----

(ert-deftest agent-repl-test-wh-every-host-load-is-the-next-generation ()
  "Each load of the host states one generation more than the last."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated)
      (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri navigated))))
        ;; Act
        (agent-repl--webhost-load 'host-xwidget)
        (agent-repl--webhost-load 'host-xwidget))
      ;; Assert
      (should (equal (reverse navigated) '("http://host.localhost:1/?host=1&reload=1"
                                           "http://host.localhost:1/?host=1&reload=2")))
      (should (= agent-repl--webhost-reload-generation 2)))))

(ert-deftest agent-repl-test-wh-a-document-url-states-the-current-generation ()
  "A host or sidebar URL is loaded at the host's current generation."
  ;; Arrange
  (let ((agent-repl--webhost-reload-generation 7))
    ;; Act / Assert
    (should (equal (agent-repl-webhost-document-url "http://host.localhost:1/?sidebar=1")
                   "http://host.localhost:1/?sidebar=1&reload=7"))))

(ert-deftest agent-repl-test-wh-a-new-host-starts-at-generation-zero ()
  "The host created after another is generation 0 again."
  ;; Arrange
  (agent-repl-test--with-clean-state
    (let ((agent-repl--webhost-reload-generation 5)
          (agent-repl--webhost-buffer nil)
          (agent-repl--webhost-url nil)
          made)
      (cl-letf (((symbol-function 'agent-repl-webhost-xwidget) (lambda () nil))
                ((symbol-function 'agent-repl-webhost-daemon-conn)
                 (lambda () (agent-repl-test-wh--conn "127.0.0.1:3")))
                ((symbol-function 'agent-repl--webview-make-hidden)
                 (lambda (url &rest _) (setq made url) (generate-new-buffer " host-test")))
                ((symbol-function 'agent-repl--frontend-webview-live-widget) (lambda (_buf) 'host-xwidget))
                ((symbol-function 'agent-repl--webhost-watch-load) #'ignore)
                ((symbol-function 'agent-repl--emit-info) #'ignore))
        ;; Act
        (agent-repl-webhost-ensure))
      ;; Assert
      (should (equal made "http://host.localhost:3/?host=1&reload=0"))
      (should (equal agent-repl--webhost-url "http://host.localhost:3/?host=1"))
      (kill-buffer agent-repl--webhost-buffer))))

;;; test-webhost.el ends here

;;;; ---- A reload retires the pages before it navigates ----

(ert-deftest agent-repl-test-wh-a-reload-retires-the-pages-before-it-navigates ()
  "The host is asked to end its pages, and nothing navigates until it answers.
2026-10-24: a navigation cancelled every frame's loads before their pages saw
`pagehide', and each page drew the unreachable chip."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri))))
        ;; Act
        (setq agent-repl-test-wh--primary (agent-repl-test-wh--conn "127.0.0.1:4242"))
        (agent-repl--webhost-reload-now))
      ;; Assert
      (should (= 1 (length (agent-repl-test-wh--sent "retireAll"))))
      (should-not navigated))))

(ert-deftest agent-repl-test-wh-the-retired-answer-navigates-and-is-recorded ()
  "The host's answer to `retireAll' navigates the host, recorded at INFO."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated infos)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri)))
                ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-test-wh--reload-and-answer (agent-repl-test-wh--conn "127.0.0.1:4242")))
      ;; Assert
      (should (equal navigated "http://host.localhost:4242/?host=1&reload=1"))
      (should (member "elisp.webhost.retired outcome=retired pages=2" infos)))))

(ert-deftest agent-repl-test-wh-an-unreadable-retired-answer-is-an-error-and-still-navigates ()
  "An answer that cannot be read is recorded at ERROR; the reload still runs."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated errors)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri)))
                ((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl-test-wh--reload-and-answer (agent-repl-test-wh--conn "127.0.0.1:4242") "not json"))
      ;; Assert
      (should (equal navigated "http://host.localhost:4242/?host=1&reload=1"))
      (should (seq-some (lambda (e) (string-prefix-p "elisp.webhost.retire-answer-unreadable" e)) errors)))))

(ert-deftest agent-repl-test-wh-a-host-predating-retire-all-is-not-navigated-twice ()
  "A host older than `retireAll' is reloaded by the predates path alone."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated predated)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri navigated)))
                ((symbol-function 'agent-repl--webhost-predates-call)
                 (lambda (op) (push op predated))))
        ;; Act
        (agent-repl-test-wh--reload-and-answer
         (agent-repl-test-wh--conn "127.0.0.1:4242")
         "{\"op\":\"retireAll\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}"))
      ;; Assert
      (should (equal predated '("retireAll")))
      (should-not navigated))))

(ert-deftest agent-repl-test-wh-a-booting-host-is-navigated ()
  "A host still booting answers `queued', holds no page, and is navigated."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (let (navigated)
      (cl-letf (((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri navigated))))
        ;; Act
        (agent-repl-test-wh--reload-and-answer
         (agent-repl-test-wh--conn "127.0.0.1:4242")
         "{\"op\":\"retireAll\",\"id\":null,\"outcome\":\"queued\",\"notes\":[]}"))
      ;; Assert
      (should (equal navigated '("http://host.localhost:4242/?host=1&reload=1"))))))

;;;; ---- A reload tells the daemon its pages are unloading first ----

(ert-deftest agent-repl-test-wh-a-reload-reports-every-page-unloading-before-it-retires ()
  "Every page's unload is reported before the host is asked to retire them.
2026-10-24: a page's web stream ending with the reload read as a hop down,
and seven rows drew severed on every webapp deploy."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (let (order)
      (cl-letf (((symbol-function 'agent-repl-host-report-page-unloading)
                 (lambda (ws on-reported _n) (push (list 'report ws) order) (funcall on-reported)))
                ((symbol-function 'agent-repl-webhost-read)
                 (lambda (method _args _cb) (push (list 'read method) order) t)))
        ;; Act
        (agent-repl--webhost-reload-now))
      ;; Assert
      (should (equal (reverse order) '((report "alpha") (report "beta") (read "retireAll")))))))

(ert-deftest agent-repl-test-wh-a-reload-retires-only-once-every-report-answered ()
  "The retire waits for the last report's answer."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (let (pending)
      (cl-letf (((symbol-function 'agent-repl-host-report-page-unloading)
                 (lambda (_ws on-reported _n) (push on-reported pending))))
        ;; Act
        (agent-repl--webhost-reload-now)
        (funcall (car pending))
        (let ((before (length (agent-repl-test-wh--sent "retireAll"))))
          (funcall (cadr pending))
          ;; Assert
          (should (equal (list before (length (agent-repl-test-wh--sent "retireAll"))) '(0 1))))))))

(ert-deftest agent-repl-test-wh-a-page-whose-report-did-not-land-is-recorded-and-the-reload-goes-on ()
  "A report that did not land is recorded, and the host still retires."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (let (infos)
      (cl-letf (((symbol-function 'agent-repl-host-report-page-unloading)
                 (lambda (_ws _on-reported on-not-reported) (funcall on-not-reported)))
                ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl--webhost-reload-now))
      ;; Assert
      (should (member "elisp.webhost.reload-unloading-unreported ws=alpha" infos))
      (should (= 1 (length (agent-repl-test-wh--sent "retireAll")))))))

;;;; ---- An outward link never opens in the host ----

(defmacro agent-repl-test-wh--with-committed-uri (uri &rest body)
  "Run BODY with the host showing URI and its navigations recorded in `navigated'."
  (declare (indent 1))
  `(let ((navigated nil))
     (setq agent-repl--webhost-url "http://host.localhost:1/?host=1")
     (cl-letf (((symbol-function 'xwidget-webkit-uri) (lambda (_xw) ,uri))
               ((symbol-function 'agent-repl--frontend-webview-navigate-widget)
                (lambda (_xw url) (push url navigated))))
       ,@body)))

(ert-deftest agent-repl-test-wh-a-host-that-strays-is-taken-back ()
  "A host committed outside its origin is navigated back to its own page."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (equal navigated '("http://host.localhost:1/?host=1&reload=1"))))))

(ert-deftest agent-repl-test-wh-a-host-that-strays-is-recorded-at-error ()
  "The stray navigation is recorded at ERROR, naming the URI."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      (let (errors)
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl-test-wh--load "load-committed"))
        ;; Assert
        (should (seq-some (lambda (line) (string-prefix-p "elisp.webhost.navigated-away uri=https://github.com/x/y/pull/1" line))
                          errors))))))

(ert-deftest agent-repl-test-wh-a-host-that-strays-replays-no-page-into-the-site ()
  "Nothing is replayed into the site the host strayed to."
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl-test-wh--calls nil)
    (agent-repl-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (null (agent-repl-test-wh--sent "ensure"))))))

(ert-deftest agent-repl-test-wh-the-hosts-own-page-is-not-taken-back ()
  "The host's own page commits as before: nothing is navigated."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "http://host.localhost:1/?host=1"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (null navigated)))))

(ert-deftest agent-repl-test-wh-the-blank-document-is-not-taken-back ()
  "WebKit's about:blank commit ahead of the first load navigates nothing."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "about:blank"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (null navigated)))))

(ert-deftest agent-repl-test-wh-the-blank-document-is-not-recorded-at-error ()
  "The about:blank commit is no outward link, so nothing is recorded at ERROR."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "about:blank"
      (let (errors)
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl-test-wh--load "load-committed"))
        ;; Assert
        (should (null errors))))))

(ert-deftest agent-repl-test-wh-the-blank-document-replays-no-page ()
  "The blank document is not the host's page: nothing is replayed into it."
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (setq agent-repl-test-wh--calls nil)
    (agent-repl-test-wh--with-committed-uri "about:blank"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (null (agent-repl-test-wh--sent "ensure"))))))

(ert-deftest agent-repl-test-wh-another-port-on-the-host-name-is-taken-back ()
  "Only the host's exact origin is its own: another port strayed."
  (agent-repl-test-wh--with-host
    (agent-repl-test-wh--with-committed-uri "http://host.localhost:9/?host=1"
      ;; Act
      (agent-repl-test-wh--load "load-committed")
      ;; Assert
      (should (equal navigated '("http://host.localhost:1/?host=1&reload=1"))))))

;;;; ---- Downtime of the viewed workspace across a daemon change ----

(defvar agent-repl-test-wh--walk-start nil
  "The downtime start the stubbed walk of every workspace carries, or nil.")

(defmacro agent-repl-test-wh--with-walk-start (ms &rest body)
  "Run BODY with every walk carrying downtime start MS, given up once."
  (declare (indent 1))
  `(let ((agent-repl-test-wh--walk-start ,ms))
     (cl-letf (((symbol-function 'agent-repl-host-take-downtime)
                (lambda (_ws) (prog1 agent-repl-test-wh--walk-start
                                (setq agent-repl-test-wh--walk-start nil)))))
       ,@body)))

(ert-deftest agent-repl-test-wh-a-walk-carrying-a-start-hands-it-with-the-reload ()
  "THE START OF `viewed_downtime' rides the reload of the page the user is viewing."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (agent-repl-test-wh--with-walk-start 1700000000400
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000500)))
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "reload")
                     (list (agent-repl--webhost-script "reload" "id-alpha" 1700000000500 1700000000400)))))))

(ert-deftest agent-repl-test-wh-a-walk-carrying-a-start-hands-it-with-a-re-pointing-ensure ()
  "A handover re-points the page at the successor; the ensure carries the downtime start."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (agent-repl-test-wh--with-walk-start 1700000000400
      ;; Act
      (cl-letf (((symbol-function 'agent-repl-frontend-webview-url)
                 (lambda (_ws) "http://ws-alpha.localhost:2/"))
                ((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000500)))
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (equal (cadr (agent-repl-test-wh--sent "ensure"))
                     (agent-repl--webhost-script "ensure" "id-alpha" "http://ws-alpha.localhost:2/" nil
                                                 1700000000500 1700000000400))))))

(ert-deftest agent-repl-test-wh-a-host-replay-hands-the-viewed-pages-downtime-start ()
  "A replay after a host reload loads the shown page with the start its walk carries."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (agent-repl-test-wh--with-walk-start 1700000000400
      (setq agent-repl-test-wh--calls nil)
      ;; Act
      (agent-repl--webhost-replay-page "id-alpha" nil)
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "ensure")
                     (list (agent-repl--webhost-script "ensure" "id-alpha" "http://ws-alpha.localhost:1/" nil nil
                                                       1700000000400)))))))

(ert-deftest agent-repl-test-wh-the-downtime-start-is-handed-once ()
  "A later load of the page carries no start: the walk gave it up once."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (agent-repl-test-wh--with-walk-start 1700000000400
      (agent-repl-webhost-reload-page "alpha")
      (setq agent-repl-test-wh--calls nil)
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000900)))
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "reload")
                     (list (agent-repl--webhost-script "reload" "id-alpha" 1700000000900)))))))

(ert-deftest agent-repl-test-wh-a-load-with-no-walk-start-sends-the-call-as-it-always-was ()
  "A load that no outage preceded asks for no downtime."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    (agent-repl-test-wh--with-walk-start nil
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000900)))
        (agent-repl-webhost-reload-page "alpha"))
      ;; Assert
      (should (equal (agent-repl-test-wh--sent "reload")
                     (list (agent-repl--webhost-script "reload" "id-alpha" 1700000000900)))))))

(ert-deftest agent-repl-test-wh-the-downtime-start-of-the-shown-workspace-is-now ()
  "The start answered for the workspace the user is viewing is the instant of the call."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-show "alpha")
    ;; Act
    (let ((started (cl-letf (((symbol-function 'agent-repl--now-unix-ms) (lambda () 1700000000400)))
                     (agent-repl-webhost-downtime-start "alpha"))))
      ;; Assert
      (should (= started 1700000000400)))))

(ert-deftest agent-repl-test-wh-a-workspace-the-user-is-not-viewing-has-no-downtime-start ()
  "Only the shown page's workspace is the one whose downtime the user feels."
  ;; Arrange
  (agent-repl-test-wh--with-host
    (agent-repl-webhost-ensure-page "alpha" 'shown)
    (agent-repl-webhost-ensure-page "beta" 'shown)
    (agent-repl-webhost-show "beta")
    ;; Act / Assert
    (should (null (agent-repl-webhost-downtime-start "alpha")))))

