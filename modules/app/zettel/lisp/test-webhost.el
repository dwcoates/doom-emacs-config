;;; test-webhost.el --- ERT tests for webhost.el -*- lexical-binding: t; -*-

;;; Commentary:

;; The one web view that holds every workspace's page: the call scripts and
;; their queueing, the answers and their notes, the desired state Emacs keeps
;; and replays, the coalesced reload, and the guard on the host's buffer.
;;
;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-webhost.el -f ert-run-tests-batch-and-exit

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

(require 'cl-lib)

;;;; ---- Harness ----

(defvar zettel-workspace-test-wh--calls nil
  "Scripts the host was sent, as (SCRIPT . CALLBACK), newest first.")

(defvar zettel-workspace-test-wh--host 'host-xwidget
  "What the stubbed host lookup answers: the host, or nil.")

(defvar zettel-workspace-test-wh--reported nil
  "The workspaces a reload reported unloading, newest first.")

(defvar zettel-workspace-test-wh--page-states nil
  "Every page-state report sent, newest first, each (WS REPORT).")

(defvar zettel-workspace-test-wh--primary nil
  "What the stubbed `zettel-workspace-link-live' answers: the primary, or nil.")

(defvar zettel-workspace-test-wh--successor nil
  "What the stubbed `zettel-workspace-link-successor' answers: the successor, or
nil.")

(defvar zettel-workspace-test-wh--views nil
  "Every page view buffer the harness made, newest first, as (URL . BUFFER).")

(defvar zettel-workspace-test-wh--dead-deleted nil
  "Every dead-view deletion the harness saw, newest first, as (XW .
ATTACHES-BEFORE).")

(defvar zettel-workspace-test-wh--in-dead-window nil
  "The xwidgets whose only view the harness keeps in a deleted window.")

(defvar zettel-workspace-test-wh--attached nil
  "Every attach-hidden the harness saw, newest first, as (XW . WINDOW).")

(defvar zettel-workspace-test-wh--navigated nil
  "Every navigation of a page view, newest first, as (XW . URI).")

(defvar zettel-workspace-test-wh--pids nil
  "XW -> the pid the stubbed process read answers.")

(defvar zettel-workspace-test-wh--timers nil
  "Every timer a page view armed, newest first, as (SECONDS FUNCTION . ARGS).")

(defvar zettel-workspace-test-wh--cancelled nil
  "Every timer cancelled, newest first.")

(defun zettel-workspace-test-wh--fire (function)
  "Run the newest armed timer whose function is FUNCTION, as its expiry would."
  (let ((timer (seq-find (lambda (timer) (eq (nth 1 timer) function)) zettel-workspace-test-wh--timers)))
    (unless timer (error "no timer armed for %S" function))
    (apply (nth 1 timer) (nthcdr 2 timer))))

(defvar zettel-workspace-test-wh--xw-props nil
  "XW -> its stubbed xwidget property plist.")

(defvar zettel-workspace-test-wh--in-window nil
  "The xwidgets the stubbed view-window lookup finds in a window.")

(defun zettel-workspace-test-wh--xw (buf)
  "The stand-in xwidget of page view buffer BUF."
  (intern (format "xw-%s" (buffer-name buf))))

(defun zettel-workspace-test-wh--view-xw (ws)
  "The stand-in xwidget of WS's page view, or nil."
  (let ((view (gethash (concat "id-" ws) zettel-workspace--webhost-views)))
    (and view (zettel-workspace-test-wh--xw (zettel-workspace-webhost-view-buffer view)))))

(defun zettel-workspace-test-wh--posts (ws)
  "The messages posted to WS's page view, oldest first, as parsed plists."
  (let ((xw (zettel-workspace-test-wh--view-xw ws)))
    (zettel-workspace-test-wh--posts-to xw)))

(defun zettel-workspace-test-wh--posts-to (xw)
  "The messages posted to page view XW, oldest first, as parsed plists."
  (let (out)
    (dolist (call (reverse zettel-workspace-test-wh--calls))
      (when (and (eq (nth 2 call) xw) (string-search "h.post(" (car call)))
        (let ((json (progn (string-match "h\\.post(\\(.*\\))\\:" (car call)) (match-string 1 (car call)))))
          (push (json-parse-string json :object-type 'plist :false-object nil :null-object nil) out))))
    (nreverse out)))

(defun zettel-workspace-test-wh--kinds (ws)
  "The kinds of the messages posted to WS's page view, oldest first."
  (mapcar (lambda (m) (plist-get m :kind)) (zettel-workspace-test-wh--posts ws)))

(defun zettel-workspace-test-wh--message (ws kind &rest fields)
  "Deliver to Emacs a message of KIND with FIELDS that WS's page view posted."
  (let ((xw (zettel-workspace-test-wh--view-xw ws)))
    (zettel-workspace-test-wh--message-from xw kind fields)))

(defun zettel-workspace-test-wh--message-from (xw kind fields)
  "Deliver to Emacs a message of KIND with FIELDS that view XW posted."
  (let ((last-input-event
         (list 'xwidget-event 'script-message xw
               (json-encode (append (list :channel "zettel-workspace-host" :kind kind) fields)))))
    (zettel-workspace--webhost-page-callback xw 'script-message)))

(defmacro zettel-workspace-test-wh--with-host (&rest body)
  "Run BODY with a host present, its scripts recorded, and refs for two workspaces.
Page views are stand-ins: each a temporary buffer whose xwidget is a symbol."
  (declare (indent 0))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace-test-wh--views nil)
           (zettel-workspace-test-wh--attached nil)
           (zettel-workspace-test-wh--navigated nil)
           (zettel-workspace-test-wh--pids nil)
           (zettel-workspace-test-wh--xw-props nil)
           (zettel-workspace-test-wh--in-window nil)
           (zettel-workspace-test-wh--in-dead-window nil)
           (zettel-workspace-test-wh--dead-deleted nil)
           (zettel-workspace-test-wh--timers nil)
           (zettel-workspace-test-wh--cancelled nil)
           (zettel-workspace-test-wh--calls nil)
           (zettel-workspace-test-wh--reported nil)
           (zettel-workspace-test-wh--page-states nil)
           (zettel-workspace-test-wh--host 'host-xwidget)
           (zettel-workspace--webhost-url nil)
           ;; Each load the scenario makes is the host's next generation, from 0.
           (zettel-workspace--webhost-reload-generation 0)
           (zettel-workspace--webhost-daemon-origin nil)
           (zettel-workspace--webhost-reload-started-ms nil)
           (zettel-workspace-test-wh--primary (zettel-workspace-test-wh--conn "127.0.0.1:1"))
           (zettel-workspace-test-wh--successor nil))
       (cl-letf (((symbol-function 'zettel-workspace-webhost-xwidget)
                  (lambda () zettel-workspace-test-wh--host))
                 ;; EACH CALL IS RECORDED AS (SCRIPT CALLBACK XW): `car' and
                 ;; `cadr' are the script and its callback, as they always were.
                 ((symbol-function 'zettel-workspace--frontend-webview-execute-script-value)
                  (lambda (xw script callback) (push (list script callback xw) zettel-workspace-test-wh--calls)))
                 ((symbol-function 'zettel-workspace--frontend-make-webview-buffer)
                  (lambda (url)
                    (let ((buf (generate-new-buffer "page-view")))
                      (push (cons url buf) zettel-workspace-test-wh--views)
                      buf)))
                 ((symbol-function 'zettel-workspace--frontend-owned-widget)
                  (lambda (buf) (and (buffer-live-p buf) (zettel-workspace-test-wh--xw buf))))
                 ((symbol-function 'zettel-workspace-dividers-fix-fringes) #'ignore)
                 ;; A PAGE VIEW'S BOUNDS ARE RECORDED, never armed: a test fires
                 ;; one by hand (`zettel-workspace-test-wh--fire').
                 ((symbol-function 'run-at-time)
                  (lambda (seconds _repeat function &rest args)
                    (let ((timer (cl-list* seconds function args)))
                      (push timer zettel-workspace-test-wh--timers)
                      timer)))
                 ((symbol-function 'cancel-timer)
                  (lambda (timer) (push timer zettel-workspace-test-wh--cancelled)))
                 ((symbol-function 'zettel-workspace--frontend-resize-widget) #'ignore)
                 ((symbol-function 'zettel-workspace--frontend-attach-hidden)
                  (lambda (xw window) (push (cons xw window) zettel-workspace-test-wh--attached)))
                 ((symbol-function 'zettel-workspace--frontend-widget-view-window)
                  (lambda (xw) (and (memq xw zettel-workspace-test-wh--in-window) (selected-window))))
                 ((symbol-function 'zettel-workspace--frontend-delete-dead-views)
                  (lambda (xw)
                    ;; Recorded with how many attaches came before it.
                    (push (cons xw (length zettel-workspace-test-wh--attached)) zettel-workspace-test-wh--dead-deleted)
                    (if (memq xw zettel-workspace-test-wh--in-dead-window)
                        (progn (setq zettel-workspace-test-wh--in-dead-window
                                     (delq xw zettel-workspace-test-wh--in-dead-window))
                               1)
                      0)))
                 ((symbol-function 'zettel-workspace--frontend-webview-process-id)
                  (lambda (xw) (alist-get xw zettel-workspace-test-wh--pids)))
                 ((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                  (lambda (xw uri) (push (cons xw uri) zettel-workspace-test-wh--navigated) uri))
                 ((symbol-function 'xwidget-get)
                  (lambda (xw prop) (plist-get (alist-get xw zettel-workspace-test-wh--xw-props) prop)))
                 ((symbol-function 'xwidget-put)
                  (lambda (xw prop value)
                    (setf (alist-get xw zettel-workspace-test-wh--xw-props)
                          (plist-put (alist-get xw zettel-workspace-test-wh--xw-props) prop value))))
                 ((symbol-function 'zettel-workspace-host-ref)
                  (lambda (ws) (list :id (concat "id-" ws) :dir (concat "/tmp/" ws))))
                 ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'conn))
                 ((symbol-function 'zettel-workspace--ws-by-ref-id)
                  (lambda (id) (and (string-prefix-p "id-" id) (substring id 3))))
                 ((symbol-function 'zettel-workspace-host-report-page-unloading)
                  (lambda (ws on-reported _on-not-reported)
                    (push ws zettel-workspace-test-wh--reported)
                    (funcall on-reported)))
                 ;; EVERY PAGE-STATE REPORT IS RECORDED AND ANSWERED AT ONCE, so
                 ;; a workspace's next report is never held behind the last.
                 ((symbol-function 'zettel-workspace-host--send-subject-verb)
                  (lambda (ws op _rpc on-success _on-not-sent &optional extra)
                    (should (equal op "page-state"))
                    (push (list ws (plist-get extra :report)) zettel-workspace-test-wh--page-states)
                    (funcall on-success)))
                 ((symbol-function 'zettel-workspace-webhost-ensure) (lambda () 'host-xwidget))
                 ((symbol-function 'zettel-workspace-link-live) (lambda () zettel-workspace-test-wh--primary))
                 ((symbol-function 'zettel-workspace-link-successor) (lambda () zettel-workspace-test-wh--successor))
                 ;; The host shows its own page unless a test says otherwise.
                 ((symbol-function 'xwidget-webkit-uri) (lambda (_xw) zettel-workspace--webhost-url))
                 ((symbol-function 'zettel-workspace-frontend-webview-url)
                  (lambda (ws) (concat "http://ws-" ws ".localhost:1/"))))
         (unwind-protect
             (progn ,@body)
           (let ((zettel-workspace--webhost-killing t))
             (dolist (view zettel-workspace-test-wh--views)
               (when (buffer-live-p (cdr view)) (kill-buffer (cdr view))))))))))

(defun zettel-workspace-test-wh--conn (address)
  "A REAL connection at ADDRESS: struct accessors are inlined at load time,
so stubbing the accessor would not reach the code under test."
  (zettel-workspace-connect-connection-create :address address))

(defun zettel-workspace-test-wh--sent (method)
  "The scripts sent that call the host's METHOD, oldest first."
  (seq-filter (lambda (script) (string-search (format "h.%s(" method) script))
              (reverse (mapcar #'car zettel-workspace-test-wh--calls))))

;;;; ---- The call script ----

(ert-deftest zettel-workspace-test-wh-a-script-calls-the-method-with-encoded-arguments ()
  "Arguments are JSON-encoded, so nothing is spliced into the script unquoted."
  ;; Act
  (let ((script (zettel-workspace--webhost-script "ensure" "id-\"a\"" "http://x/")))
    ;; Assert
    (should (string-search "h.ensure(\"id-\\\"a\\\"\",\"http://x/\")" script))))

(ert-deftest zettel-workspace-test-wh-a-script-answers-unknown-call-for-a-method-the-host-lacks ()
  "A host from an older build answers `unknown-call' rather than throwing."
  ;; Act
  (let ((script (zettel-workspace--webhost-script "setDaemon" "http://host.localhost:2")))
    ;; Assert
    (should (string-search "typeof h[\"setDaemon\"]===\"function\"?h.setDaemon(" script))
    (should (string-search "outcome:\"unknown-call\"" script))))

;;;; ---- The shapes every one of Emacs's web views shares ----

(ert-deftest zettel-workspace-test-wh-a-view-script-calls-the-page-object-it-names ()
  "A web view's script calls METHOD on the page object at the global named."
  ;; Act
  (let ((script (zettel-workspace--webview-script "zettelSidebar" "__zettelSidebarPending" "markShown" '("id-a"))))
    ;; Assert
    (should (string-search "var h=window.zettelSidebar;" script))
    (should (string-search "h.markShown(\"id-a\")" script))))

(ert-deftest zettel-workspace-test-wh-a-view-script-queues-on-the-pending-list-it-names ()
  "A call made before the page started is queued on the pending list named."
  ;; Act
  (let ((script (zettel-workspace--webview-script "zettelSidebar" "__zettelSidebarPending" "markShown" '("id-a"))))
    ;; Assert
    (should (string-search "(window.__zettelSidebarPending=window.__zettelSidebarPending||[]).push(c);" script))))

(ert-deftest zettel-workspace-test-wh-the-host-script-is-the-view-script-on-the-host-globals ()
  "The host's call script is the shared view script, never a divergent copy."
  ;; Act
  (let ((host (zettel-workspace--webhost-script "ensure" "id-a" "http://x/"))
        (view (zettel-workspace--webview-script "zettelHost" "__zettelHostPending" "ensure" '("id-a" "http://x/"))))
    ;; Assert
    (should (equal host view))))

(ert-deftest zettel-workspace-test-wh-a-view-strays-off-its-own-origin ()
  "A URI on another origin than the view's own URL has strayed."
  (should (equal (zettel-workspace--webview-strayed-uri "http://host.localhost:1/?sidebar=1" "https://example.com/x")
                 "https://example.com/x")))

(ert-deftest zettel-workspace-test-wh-a-view-on-its-own-origin-has-not-strayed ()
  "A URI on the view's own origin, at any path, has not strayed."
  (should-not (zettel-workspace--webview-strayed-uri "http://host.localhost:1/?sidebar=1" "http://host.localhost:1/other")))

(ert-deftest zettel-workspace-test-wh-a-view-with-no-url-has-not-strayed ()
  "A view not yet loaded at a URL of its own has nothing to stray from."
  (should-not (zettel-workspace--webview-strayed-uri nil "https://example.com/x")))

(ert-deftest zettel-workspace-test-wh-the-host-strays-as-every-view-does ()
  "The host's stray check is the shared one over its own URL."
  (let ((zettel-workspace--webhost-url "http://host.localhost:1/?host=1"))
    (should (equal (zettel-workspace--webhost-strayed-uri "https://example.com/x")
                   (zettel-workspace--webview-strayed-uri zettel-workspace--webhost-url "https://example.com/x")))))

(defmacro zettel-workspace-test-wh--with-props (&rest body)
  "Run BODY with xwidget properties held in the alist `props'."
  (declare (indent 0))
  `(let ((props nil))
     (cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (alist-get prop props)))
               ((symbol-function 'xwidget-put) (lambda (_xw prop value) (setf (alist-get prop props) value))))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-watching-a-view-installs-its-callback-by-name ()
  "A watched view's callback is the symbol named, never a closure."
  (zettel-workspace-test-wh--with-props
    (setf (alist-get 'callback props) 'xwidget-webkit-callback)
    (zettel-workspace--webview-watch-load 'xw 'zettel-workspace--sidebar-view-callback)
    (should (eq (alist-get 'callback props) 'zettel-workspace--sidebar-view-callback))))

(ert-deftest zettel-workspace-test-wh-watching-a-view-keeps-its-prior-handler ()
  "A watched view keeps the handler it had, for the callback to hand on."
  (zettel-workspace-test-wh--with-props
    (setf (alist-get 'callback props) 'xwidget-webkit-callback)
    (zettel-workspace--webview-watch-load 'xw 'zettel-workspace--sidebar-view-callback)
    (should (eq (alist-get 'zettel-workspace-prior-callback props) 'xwidget-webkit-callback))))

(ert-deftest zettel-workspace-test-wh-a-view-hands-its-prior-handler-every-event ()
  "The prior handler is handed the xwidget and the event."
  (let ((handed nil))
    (zettel-workspace-test-wh--with-props
      (setf (alist-get 'zettel-workspace-prior-callback props) (lambda (xw ev) (push (list xw ev) handed)))
      (zettel-workspace--webview-call-prior 'xw 'load-changed)
      (should (equal handed '((xw load-changed)))))))

(ert-deftest zettel-workspace-test-wh-a-view-with-no-prior-handler-hands-nothing-on ()
  "A view whose prior handler is no function hands nothing on, and does not signal."
  (zettel-workspace-test-wh--with-props
    (should-not (zettel-workspace--webview-call-prior 'xw 'load-changed))))

(defconst zettel-workspace-test-wh--lisp-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory this suite and the sources it reads live in.")

(defmacro zettel-workspace-test-wh--with-answer-records (&rest body)
  "Run BODY binding `records' to every answer record, as (LEVEL SCOPE TEXT), newest
first."
  (declare (indent 0))
  `(let ((records nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                (lambda (scope fmt &rest args) (push (list 'log scope (zettel-workspace-log-site-render fmt args)) records)))
               ((symbol-function 'zettel-workspace--emit-warn)
                (lambda (scope fmt &rest args) (push (list 'warn scope (zettel-workspace-log-site-render fmt args)) records)))
               ((symbol-function 'zettel-workspace--emit-error)
                (lambda (scope fmt &rest args) (push (list 'error scope (zettel-workspace-log-site-render fmt args)) records))))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-a-view-answer-is-recorded-under-its-scope-and-prefix ()
  "An answer is recorded as PREFIX.answer under the scope its answer names."
  (zettel-workspace-test-wh--with-answer-records
    (zettel-workspace--webview-answered "{\"op\":\"show\",\"id\":\"id-a\",\"outcome\":\"shown\",\"notes\":[]}"
                                  "elisp.view" (lambda (answer) (plist-get answer :id)) 'central #'ignore)
    (should (equal records '((log "id-a" "elisp.view.answer op=show id=id-a outcome=shown"))))))

(ert-deftest zettel-workspace-test-wh-a-view-that-lacks-a-call-is-handed-to-its-predates ()
  "An `unknown-call' answer hands the call's name to the view's own handler."
  (zettel-workspace-test-wh--with-answer-records
    (let ((handed nil))
      (zettel-workspace--webview-answered "{\"op\":\"focusMoved\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}"
                                    "elisp.view" (lambda (_a) 'central) 'central (lambda (op) (push op handed)))
      (should (equal handed '("focusMoved"))))))

(ert-deftest zettel-workspace-test-wh-a-view-answer-s-notes-are-recorded-at-their-levels ()
  "Every note an answer carries is recorded at its own level, under the answer's
scope."
  (zettel-workspace-test-wh--with-answer-records
    (zettel-workspace--webview-answered
     "{\"op\":\"show\",\"id\":null,\"outcome\":\"shown\",\"notes\":[{\"level\":\"warn\",\"text\":\"odd\"}]}"
     "elisp.view" (lambda (_a) 'central) 'central #'ignore)
    (should (member '(warn central "elisp.webhost.note op=show note=odd") records))))

(ert-deftest zettel-workspace-test-wh-an-unreadable-view-answer-is-recorded-at-error-under-central ()
  "An answer that is not JSON is recorded at error, as PREFIX.answer-unreadable,
under the central scope."
  (zettel-workspace-test-wh--with-answer-records
    (zettel-workspace--webview-answered "not json" "elisp.view" (lambda (_a) 'nobody) 'central #'ignore)
    (should (equal (car (car records)) 'error))
    (should (eq (nth 1 (car records)) 'central))
    (should (string-prefix-p "elisp.view.answer-unreadable raw=\"not json\"" (nth 2 (car records))))))

(ert-deftest zettel-workspace-test-wh-a-page-entry-holds-its-url-and-reason-and-no-deferral ()
  "A page entry is held at its URL for its reason, handed to the host."
  (should (equal (zettel-workspace--webhost-page-entry "http://ws-a.localhost:1/" 'shown)
                 '(:url "http://ws-a.localhost:1/" :why shown))))

(defun zettel-workspace-test-wh--on-commit (status uri)
  "What `zettel-workspace--webview-on-commit' did for STATUS and URI on a view at
the host's URL."
  (let (did)
    (zettel-workspace--webview-on-commit status "http://host.localhost:1/?host=1" uri
                                   (lambda (strayed) (push (list 'take-back strayed) did))
                                   (lambda () (push 'replay did)))
    did))

(ert-deftest zettel-workspace-test-wh-a-view-s-own-committed-page-is-replayed ()
  "A committed load of the view's own page replays its state."
  (should (equal (zettel-workspace-test-wh--on-commit "load-committed" "http://host.localhost:1/?host=1") '(replay))))

(ert-deftest zettel-workspace-test-wh-a-view-s-strayed-commit-is-taken-back ()
  "A committed load off the view's origin is taken back, and nothing is replayed."
  (should (equal (zettel-workspace-test-wh--on-commit "load-committed" "https://example.com/")
                 '((take-back "https://example.com/")))))

(ert-deftest zettel-workspace-test-wh-a-view-s-blank-commit-does-nothing ()
  "The blank document WebKit commits first is neither replayed into nor taken back."
  (should-not (zettel-workspace-test-wh--on-commit "load-committed" "about:blank")))

(ert-deftest zettel-workspace-test-wh-a-view-s-other-load-stages-do-nothing ()
  "Only the commit acts: one replay per document."
  (should-not (zettel-workspace-test-wh--on-commit "load-finished" "http://host.localhost:1/?host=1")))

(defmacro zettel-workspace-test-wh--with-made-view (live &rest body)
  "Run BODY with web view creation stubbed: a fresh buffer, an xwidget when LIVE.
Binds `killed' to the buffers the kill function was handed."
  (declare (indent 1))
  `(let ((killed nil)
         (made (generate-new-buffer " *test-view*")))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace--frontend-make-webview-buffer) (lambda (_url) made))
                   ((symbol-function 'zettel-workspace--frontend-owned-widget) (lambda (_buf) (and ,live 'xw))))
           ,@body)
       (when (buffer-live-p made)
         (with-current-buffer made (setq kill-buffer-query-functions nil))
         (kill-buffer made)))))

(defun zettel-workspace-test-wh--refuse () "A kill guard for the made-view tests." nil)

(ert-deftest zettel-workspace-test-wh-a-new-page-view-takes-the-anchor-windows-body-size ()
  "A new page view is sized to the window body size the shared helper says."
  (zettel-workspace-test-wh--with-host
    (let ((resized nil))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-window-body-size) (lambda (_w) '(7 9)))
                ((symbol-function 'zettel-workspace--frontend-resize-widget)
                 (lambda (_xw w h) (push (list w h) resized))))
        ;; Act
        (zettel-workspace--webhost-make-view "id-alpha" "http://x/")
        ;; Assert
        (should (equal resized '((7 9))))))))

(ert-deftest zettel-workspace-test-wh-a-made-view-has-no-mode-line ()
  "A hidden web view shows no mode line in any window it is shown in."
  (zettel-workspace-test-wh--with-made-view t
    (let ((buf (zettel-workspace--webview-make-hidden "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse #'ignore "a view")))
      (should-not (buffer-local-value 'mode-line-format buf)))))

(ert-deftest zettel-workspace-test-wh-a-made-view-has-no-header-line ()
  "A hidden web view shows no header line."
  (zettel-workspace-test-wh--with-made-view t
    (let ((buf (zettel-workspace--webview-make-hidden "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse #'ignore "a view")))
      (should-not (buffer-local-value 'header-line-format buf)))))

(ert-deftest zettel-workspace-test-wh-a-made-view-has-no-fringes ()
  "A hidden web view has zero fringes, so its page meets the divider."
  (zettel-workspace-test-wh--with-made-view t
    (let ((buf (zettel-workspace--webview-make-hidden "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse #'ignore "a view")))
      (should (equal (buffer-local-value 'left-fringe-width buf) 0))
      (should (equal (buffer-local-value 'right-fringe-width buf) 0)))))

(ert-deftest zettel-workspace-test-wh-a-made-view-takes-its-name ()
  "A hidden web view's buffer carries the name it was made with."
  (zettel-workspace-test-wh--with-made-view t
    (let ((buf (zettel-workspace--webview-make-hidden "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse #'ignore "a view")))
      (should (equal (buffer-name buf) " *made-view*")))))

(ert-deftest zettel-workspace-test-wh-a-made-view-stands-its-kill-guard ()
  "A hidden web view's kill guard stands on its own kill query hook."
  (zettel-workspace-test-wh--with-made-view t
    (let ((buf (zettel-workspace--webview-make-hidden "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse #'ignore "a view")))
      (should (memq #'zettel-workspace-test-wh--refuse (buffer-local-value 'kill-buffer-query-functions buf))))))

(ert-deftest zettel-workspace-test-wh-a-made-view-without-an-xwidget-is-killed-and-signals ()
  "A view created without a live xwidget is killed through its kill function and
signals."
  (zettel-workspace-test-wh--with-made-view nil
    (let ((err (should-error (zettel-workspace--webview-make-hidden
                              "http://x/" " *made-view*" #'zettel-workspace-test-wh--refuse
                              (lambda (buf) (push buf killed)) "a view"))))
      (should (equal (length killed) 1))
      (should (string-search "a view was created without a live xwidget" (cadr err))))))

(defmacro zettel-workspace-test-wh--with-predates (link &rest body)
  "Run BODY with LINK as the live link and no successor, host reloads and records
captured.
Binds `reloads' (the daemon each reload was asked on) and `records', newest
first."
  (declare (indent 1))
  `(let ((reloads nil) (records nil)
         (zettel-workspace-test-wh--successor nil)
         (zettel-workspace--webhost-reloaded-for-call nil)
         (zettel-workspace--webhost-predates-reload-pending nil))
     (cl-letf (((symbol-function 'zettel-workspace-link-live) (lambda () ,link))
               ((symbol-function 'zettel-workspace-link-successor) (lambda () zettel-workspace-test-wh--successor))
               ((symbol-function 'zettel-workspace-webhost-reload)
                (lambda () (push (zettel-workspace-webhost-daemon-conn) reloads)))
               ((symbol-function 'zettel-workspace--emit-log) #'ignore)
               ((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-leveled-into records 'info))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-leveled-into records 'warn))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-leveled-into records 'error)))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-a-host-that-lacks-a-call-is-reloaded-on-the-live-daemon ()
  "An `unknown-call' answer reloads the host where Emacs is served now, at INFO."
  (let ((live (zettel-workspace-test-wh--conn "127.0.0.1:2")))
    (zettel-workspace-test-wh--with-predates live
      ;; Act
      (zettel-workspace--webhost-answered "{\"op\":\"setDaemon\",\"id\":null,\"outcome\":\"unknown-call\",\"notes\":[]}")
      ;; Assert
      (should (equal reloads (list live)))
      (should (assoc 'info records))
      (should (string-match-p "elisp.webhost.predates-call op=setDaemon action=reload url=http://host.localhost:2/\\?host=1"
                              (cdr (assoc 'info records)))))))

(ert-deftest zettel-workspace-test-wh-a-stale-host-is-reloaded-on-the-successor ()
  "Mid-handover the link's primary is the daemon being left; the host is reloaded
on the successor."
  (let ((leaving (zettel-workspace-test-wh--conn "127.0.0.1:1"))
        (successor (zettel-workspace-test-wh--conn "127.0.0.1:2")))
    (zettel-workspace-test-wh--with-predates leaving
      ;; Arrange
      (setq zettel-workspace-test-wh--successor successor)
      ;; Act
      (zettel-workspace--webhost-predates-call "setDaemon")
      ;; Assert
      (should (equal reloads (list successor))))))

;;;; ---- The daemon the host belongs on ----

(ert-deftest zettel-workspace-test-wh-the-host-belongs-on-the-live-primary ()
  "With no handover standing the host belongs on the link's live primary."
  (zettel-workspace-test-wh--with-host
    ;; Act / Assert
    (should (eq (zettel-workspace-webhost-daemon-conn) zettel-workspace-test-wh--primary))))

(ert-deftest zettel-workspace-test-wh-the-host-belongs-on-the-accepted-successor ()
  "Mid-handover the host belongs on the successor, never the daemon being left."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (setq zettel-workspace-test-wh--successor (zettel-workspace-test-wh--conn "127.0.0.1:2"))
    ;; Act / Assert
    (should (eq (zettel-workspace-webhost-daemon-conn) zettel-workspace-test-wh--successor))))

(ert-deftest zettel-workspace-test-wh-the-host-belongs-nowhere-without-a-link ()
  "No link standing: the host belongs on no daemon."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (setq zettel-workspace-test-wh--primary nil)
    ;; Act / Assert
    (should-not (zettel-workspace-webhost-daemon-conn))))

(ert-deftest zettel-workspace-test-wh-an-answer-from-the-document-being-left-asks-for-nothing ()
  "An unknown call answered before the reloaded host loads is the old document's:
INFO, no second reload."
  (let ((live (zettel-workspace-test-wh--conn "127.0.0.1:2")))
    (zettel-workspace-test-wh--with-predates live
      ;; Arrange
      (zettel-workspace--webhost-predates-call "setDaemon")
      ;; Act
      (zettel-workspace--webhost-predates-call "setDaemon")
      ;; Assert
      (should (= 1 (length reloads)))
      (should-not (assoc 'error records))
      (should (string-match-p "reason=reload-pending" (cdr (assoc 'info records)))))))

(ert-deftest zettel-workspace-test-wh-a-host-load-ends-the-pending-reload ()
  "The reloaded host's load committing means later answers are the new document's."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (let ((zettel-workspace--webhost-predates-reload-pending t))
      (cl-letf (((symbol-function 'zettel-workspace--webhost-replay) #'ignore))
        ;; Act
        (zettel-workspace-test-wh--load "load-committed"))
      ;; Assert
      (should-not zettel-workspace--webhost-predates-reload-pending))))

(ert-deftest zettel-workspace-test-wh-a-reloaded-host-that-still-lacks-the-call-is-an-error ()
  "A host freshly reloaded on the live daemon that still lacks a call is not stale:
ERROR, no second reload."
  (let ((live (zettel-workspace-test-wh--conn "127.0.0.1:2")))
    (zettel-workspace-test-wh--with-predates live
      ;; Arrange
      (zettel-workspace--webhost-predates-call "setDaemon")
      (setq zettel-workspace--webhost-predates-reload-pending nil)
      ;; Act
      (zettel-workspace--webhost-predates-call "setDaemon")
      ;; Assert
      (should (= 1 (length reloads)))
      (should (string-match-p "reason=served-webapp-predates-elisp" (cdr (assoc 'error records)))))))

(ert-deftest zettel-workspace-test-wh-a-host-that-lacks-a-call-with-no-link-waits-at-warn ()
  "With no live daemon there is nowhere to reload the host: WARN, nothing reloaded."
  (zettel-workspace-test-wh--with-predates nil
    ;; Act
    (zettel-workspace--webhost-predates-call "setDaemon")
    ;; Assert
    (should-not reloads)
    (should (string-match-p "reason=no-link" (cdr (assoc 'warn records))))))

(ert-deftest zettel-workspace-test-wh-a-script-queues-itself-when-the-host-has-not-started ()
  "A call made before the host's code started is queued on the page."
  ;; Act
  (let ((script (zettel-workspace--webhost-script "show" "id-a")))
    ;; Assert
    (should (string-search "window.__zettelHostPending" script))))

(ert-deftest zettel-workspace-test-wh-a-queued-answer-names-the-workspace ()
  "The queued answer names the id its first argument carries, so it can be asked
again."
  ;; Act
  (let ((script (zettel-workspace--webhost-script "drawn" "id-a")))
    ;; Assert
    (should (string-search "id:\"id-a\",outcome:\"queued\"" script))))

(ert-deftest zettel-workspace-test-wh-a-null-argument-is-encoded-as-null ()
  "A nil argument is sent as JSON null, not a string."
  ;; Act
  (let ((script (zettel-workspace--webhost-script "reload" "id-a" nil)))
    ;; Assert
    (should (string-search "h.reload(\"id-a\",null)" script))))

;;;; ---- Answers ----

(ert-deftest zettel-workspace-test-wh-an-answer-is-recorded ()
  "Every answer is logged with its call and outcome."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--webhost-answered "{\"op\":\"show\",\"id\":null,\"outcome\":\"shown\",\"notes\":[]}"))
      ;; Assert
      (should (equal logged '("elisp.webhost.answer op=show id=nil outcome=shown"))))))

(defun zettel-workspace-test-wh--leveled (fn)
  "Call FN and return (LEVEL . LINE) for every INFO, WARN and ERROR line it logged.
A DEBUG line (`zettel-workspace--log') is dropped."
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace--emit-info)
               (zettel-workspace-test--record-leveled-into logged 'info))
              ((symbol-function 'zettel-workspace--emit-warn)
               (zettel-workspace-test--record-leveled-into logged 'warn))
              ((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-leveled-into logged 'error)))
      (funcall fn))
    (nreverse logged)))

(defun zettel-workspace-test-wh--note-levels (raw)
  "Record the host's RAW answer and return (LEVEL . LINE) for every note logged."
  (zettel-workspace-test-wh--leveled (lambda () (zettel-workspace--webhost-answered raw))))

(ert-deftest zettel-workspace-test-wh-the-level-recorder-names-each-line-by-level ()
  "Every INFO, WARN and ERROR line is returned with its level, oldest first."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--leveled
                   (lambda ()
                     (zettel-workspace--info nil "a {value}" :value "i")
                     (zettel-workspace--warn nil "b")
                     (zettel-workspace--error nil "c")))))
      ;; Assert
      (should (equal logged '((info . "a i") (warn . "b") (error . "c")))))))

(ert-deftest zettel-workspace-test-wh-the-level-recorder-drops-debug-lines ()
  "A DEBUG line is not one of the levels a case reads."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--leveled (lambda () (zettel-workspace--log nil "d")))))
      ;; Assert
      (should (null logged)))))

(ert-deftest zettel-workspace-test-wh-an-info-note-is-recorded-at-info ()
  "What a working host does (a page cooling, a page mid-rollout) is INFO."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"info\",\"text\":\"b cold\"}]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webhost.note op=ids note=b cold")))))))

(ert-deftest zettel-workspace-test-wh-a-warn-note-is-recorded-at-warn ()
  "What a host should never see reaches the log at WARN, never dropped."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"warn\",\"text\":\"stray\"}]}")))
      ;; Assert
      (should (equal logged '((warn . "elisp.webhost.note op=ids note=stray")))))))

(ert-deftest zettel-workspace-test-wh-a-bare-note-from-an-older-host-is-recorded-at-warn ()
  "A host from before notes carried a level sends strings, recorded as it recorded
them."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[\"unreadable\"]}")))
      ;; Assert
      (should (equal logged '((warn . "elisp.webhost.note op=ids note=unreadable")))))))

(ert-deftest zettel-workspace-test-wh-a-note-of-an-unknown-level-is-an-error ()
  "A level this build does not know is an ERROR naming the note, never dropped."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--note-levels
                   "{\"op\":\"ids\",\"id\":null,\"outcome\":\"listed\",\"notes\":[{\"level\":\"loud\",\"text\":\"x\"}]}")))
      ;; Assert
      (should (eq 'error (car (car logged))))
      (should (string-prefix-p "elisp.webhost.note-unknown-level op=ids" (cdr (car logged)))))))

(ert-deftest zettel-workspace-test-wh-an-unreadable-answer-is-an-error ()
  "An answer that is not the host's JSON is recorded at ERROR."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace--webhost-answered "not json"))
      ;; Assert
      (should (string-prefix-p "elisp.webhost.answer-unreadable" (car errors))))))

;;;; ---- Parsing an answer ----

(ert-deftest zettel-workspace-test-wh-a-parsed-answer-reads-null-and-false-as-nil ()
  "JSON null and false both read as nil in a parsed answer."
  ;; Arrange / Act
  (let ((answer (zettel-workspace-webhost-parse-answer "{\"drawn\":null,\"focused\":false}")))
    ;; Assert
    (should (equal answer '(:drawn nil :focused nil)))))

(ert-deftest zettel-workspace-test-wh-a-parsed-answer-reads-arrays-as-lists ()
  "A JSON array in an answer reads as a list."
  ;; Arrange / Act
  (let ((answer (zettel-workspace-webhost-parse-answer "{\"ids\":[\"a\",\"b\"]}")))
    ;; Assert
    (should (equal (plist-get answer :ids) '("a" "b")))))

(ert-deftest zettel-workspace-test-wh-parsing-an-unreadable-answer-signals ()
  "An answer that is not JSON signals rather than reading as nothing."
  ;; Arrange / Act / Assert
  (should-error (zettel-workspace-webhost-parse-answer "not json") :type 'json-parse-error))

(ert-deftest zettel-workspace-test-wh-every-host-answer-reader-parses-through-the-one-helper ()
  "The webhost's own record parses with the helper."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((raw "{\"op\":\"drawn\",\"id\":\"none\",\"outcome\":\"absent\",\"notes\":[]}")
          (parsed nil)
          (real (symbol-function 'zettel-workspace-webhost-parse-answer)))
      (cl-letf (((symbol-function 'zettel-workspace-webhost-parse-answer)
                 (lambda (text) (push text parsed) (funcall real text)))
                ((symbol-function 'zettel-workspace--ws-by-ref-id) #'ignore)
                ((symbol-function 'zettel-workspace--emit-info) #'ignore)
                ((symbol-function 'zettel-workspace--emit-log) #'ignore))
        ;; Act
        (zettel-workspace--webhost-answered raw))
      ;; Assert
      (should (equal parsed (list raw))))))

;;;; ---- Calls without a host ----

(ert-deftest zettel-workspace-test-wh-a-call-without-a-host-sends-nothing ()
  "With no host there is nowhere to send; the desired state is replayed later."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace-test-wh--host nil)
    ;; Act
    (let ((sent (zettel-workspace--webhost-call "show" "id-a")))
      ;; Assert
      (should-not sent)
      (should (null zettel-workspace-test-wh--calls)))))

;;;; ---- Pages ----

(ert-deftest zettel-workspace-test-wh-ensuring-a-page-records-its-url ()
  "The host is meant to hold the page at the workspace's URL."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (equal (zettel-workspace--webhost-page-url "id-alpha") "http://ws-alpha.localhost:1/"))))

;;;; ---- The reason a page was loaded for ----

(ert-deftest zettel-workspace-test-wh-a-held-page-keeps-the-reason-it-was-loaded-for ()
  "The reason a page is loaded for is kept with the page itself."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'allocated)
    ;; Assert
    (should (eq (zettel-workspace-webhost-page-reason "alpha") 'allocated))))

(ert-deftest zettel-workspace-test-wh-a-page-loaded-again-holds-its-latest-reason ()
  "A held page loaded again, for another reason, holds the newer reason."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (eq (zettel-workspace-webhost-page-reason "alpha") 'shown))))

(ert-deftest zettel-workspace-test-wh-a-page-re-pointed-by-a-handover-keeps-its-reason ()
  "A handover re-points a held page at the successor; the page keeps its reason.
2026-11-24 06:21: seven held pages restated on the successor's host
streams with no reason (elisp.page-report.held-without-reason)."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url)
               (lambda (_ws) "http://ws-alpha.localhost:2/"))
              ((symbol-function 'zettel-workspace-host-conn)
               (let ((successor (zettel-workspace-test-wh--conn "127.0.0.1:2"))) (lambda (_ws) successor))))
      ;; Act
      (zettel-workspace-webhost-reload-page "alpha"))
    ;; Assert
    (should (equal (zettel-workspace--webhost-page-url "id-alpha") "http://ws-alpha.localhost:2/"))
    (should (eq (zettel-workspace-webhost-page-reason "alpha") 'slot))))

(ert-deftest zettel-workspace-test-wh-a-removed-page-holds-no-reason ()
  "A page dropped from the host takes its reason with it."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'allocated)
    ;; Act
    (zettel-workspace-webhost-remove "alpha" t)
    ;; Assert
    (should-not (zettel-workspace-webhost-page-reason "alpha"))))

;;;; ---- A stored reason the running build no longer names ----

(ert-deftest zettel-workspace-test-wh-a-stored-reason-the-build-names-is-kept ()
  "A held page's stored reason that the running build names is answered as stored."
  (zettel-workspace-test-wh--with-host
    (let ((logged nil))
      ;; Arrange
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'slot) zettel-workspace--webhost-pages)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (should (eq (zettel-workspace-webhost-page-reason "alpha") 'slot)))
      ;; Assert
      (should (eq (plist-get (gethash "id-alpha" zettel-workspace--webhost-pages) :why) 'slot))
      (should-not (seq-some (lambda (text) (string-search "page-reason-retired" text)) logged)))))

(ert-deftest zettel-workspace-test-wh-a-stored-reason-the-build-no-longer-names-is-retired ()
  "A held page whose stored reason the running build no longer names is
held-before-reasons.
2026-11-25 12:33: a page held as `awake' before the rename to `allocated'
was restated under `awake' and breached the page-state contract."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'retired-reason) zettel-workspace--webhost-pages)
    ;; Act
    (let ((why (zettel-workspace-webhost-page-reason "alpha")))
      ;; Assert
      (should (eq why 'held-before-reasons))
      (should (equal (gethash "id-alpha" zettel-workspace--webhost-pages)
                     '(:url "http://ws-alpha.localhost:1/" :why held-before-reasons))))))

(ert-deftest zettel-workspace-test-wh-retiring-a-stored-reason-records-it-at-info ()
  "Retiring a stored reason records one INFO naming the workspace and the retired
reason."
  (zettel-workspace-test-wh--with-host
    (let ((logged nil))
      ;; Arrange
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'retired-reason) zettel-workspace--webhost-pages)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-webhost-page-reason "alpha")
        (zettel-workspace-webhost-page-reason "alpha"))
      ;; Assert
      (should (equal (seq-count (lambda (text)
                                  (string-search "page-reason-retired ws=alpha id=id-alpha why=retired-reason" text))
                                logged)
                     1)))))

(ert-deftest zettel-workspace-test-wh-reloading-a-page-not-held-is-an-error ()
  "A reload of a page the host does not hold is a defect: ERROR, signalled, nothing
held."
  (zettel-workspace-test-wh--with-host
    (let (errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (should-error (zettel-workspace-webhost-reload-page "alpha")))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "reload-unheld ws=alpha" text)) errors))
      (should-not (gethash "id-alpha" zettel-workspace--webhost-pages))
      (should-not (zettel-workspace-test-wh--sent "ensure"))
      (should-not (zettel-workspace-test-wh--sent "reload")))))

;;;; ---- Page entries held before reasons were kept ----

(defmacro zettel-workspace-test-wh--with-old-entries (entries shown wanted &rest body)
  "Run BODY over a page table holding ENTRIES, (ID . URL) each, in the old shape.
SHOWN is the id the host shows; WANTED lists the workspaces whose page is
wanted.
Every ERROR record is collected into `errors'."
  (declare (indent 3))
  `(zettel-workspace-test--with-clean-state
     (let ((zettel-workspace--webhost-shown ,shown)
           (errors nil))
       (dolist (entry ,entries) (puthash (car entry) (cdr entry) zettel-workspace--webhost-pages))
       (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id)
                  (lambda (id) (and (string-prefix-p "id-" id) (substring id 3))))
                 ((symbol-function 'zettel-workspace-page-unload-wanted-p)
                  (lambda (ws) (and (member ws ,wanted) t)))
                 ((symbol-function 'zettel-workspace--emit-error)
                  (zettel-workspace-test--record-into errors)))
         ,@body))))

(defun zettel-workspace-test-wh--url-and-why (id)
  "The url and the reason of page ID's entry."
  (let ((entry (gethash id zettel-workspace--webhost-pages)))
    (list (plist-get entry :url) (plist-get entry :why))))

(ert-deftest zettel-workspace-test-wh-loading-the-code-converts-every-old-page-entry ()
  "Loading webhost.el over bare-URL entries leaves each in the new shape with a
reason.
A running Emacs hot-loads the code over its own pages; no ERROR is recorded."
  (zettel-workspace-test-wh--with-old-entries
      '(("id-alpha" . "http://ws-alpha.localhost:1/")
        ("id-beta" . "http://ws-beta.localhost:1/")
        ("id-gamma" . "http://ws-gamma.localhost:1/"))
      "id-alpha" '("beta")
    ;; Act
    (load (expand-file-name "webhost.el" zettel-workspace-test-wh--lisp-dir) nil t)
    ;; Assert
    ;; The load also defers each page that holds no view (these hold none), so
    ;; the entry gains `:deferred'; the conversion is its url and its reason.
    (should (equal (zettel-workspace-test-wh--url-and-why "id-alpha") '("http://ws-alpha.localhost:1/" shown)))
    (should (equal (zettel-workspace-test-wh--url-and-why "id-beta") '("http://ws-beta.localhost:1/" slot)))
    (should (equal (zettel-workspace-test-wh--url-and-why "id-gamma")
                   '("http://ws-gamma.localhost:1/" held-before-reasons)))
    (should-not errors)))

(ert-deftest zettel-workspace-test-wh-converting-names-the-reason-the-workspace-shows-now ()
  "Each old entry takes the reason its workspace's state shows: shown, wanted, or
neither."
  (dolist (case '(("the page the host shows" "id-alpha" ("alpha") shown)
                  ("a page off screen whose page is wanted" nil ("alpha") slot)
                  ("a page neither shown nor wanted" nil nil held-before-reasons)))
    (zettel-workspace-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) (nth 1 case) (nth 2 case)
      ;; Act
      (zettel-workspace--webhost-migrate-page-entries)
      ;; Assert
      (should (equal (list (car case) (plist-get (gethash "id-alpha" zettel-workspace--webhost-pages) :why))
                     (list (car case) (nth 3 case)))))))

(ert-deftest zettel-workspace-test-wh-converting-leaves-entries-in-the-new-shape-alone ()
  "An entry already holding its reason is not converted, nor recorded."
  (zettel-workspace-test-wh--with-old-entries nil nil nil
    (let ((logged nil))
      (puthash "id-alpha" (list :url "http://ws-alpha.localhost:1/" :why 'allocated) zettel-workspace--webhost-pages)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--webhost-migrate-page-entries))
      ;; Assert
      (should (equal (gethash "id-alpha" zettel-workspace--webhost-pages) '(:url "http://ws-alpha.localhost:1/" :why allocated)))
      (should-not (seq-some (lambda (text) (string-search "page-entry-converted" text)) logged)))))

(ert-deftest zettel-workspace-test-wh-converting-records-each-entry-at-info ()
  "Each converted entry is recorded at INFO with its reason."
  (zettel-workspace-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) nil nil
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--webhost-migrate-page-entries))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "page-entry-converted id=id-alpha why=held-before-reasons" text))
                        logged)))))

(ert-deftest zettel-workspace-test-wh-an-entry-converted-with-no-reason-reads-held-before-reasons ()
  "An old entry with no reason, converted on load, still reads
`held-before-reasons', not retired."
  (zettel-workspace-test-wh--with-old-entries '(("id-alpha" . "http://ws-alpha.localhost:1/")) nil nil
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (ws) (list :id (concat "id-" ws))))
                ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace--webhost-migrate-page-entries)
        ;; Assert
        (should (eq (zettel-workspace-webhost-page-reason "alpha") 'held-before-reasons)))
      (should-not (seq-some (lambda (text) (string-search "page-reason-retired" text)) logged)))))

(ert-deftest zettel-workspace-test-wh-ensuring-a-page-twice-records-it-once ()
  "A page already held at its URL is recorded at INFO only when it changes."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-webhost-ensure-page "alpha" 'shown)
        (zettel-workspace-webhost-ensure-page "alpha" 'shown))
      ;; Assert
      (should (= 1 (seq-count (lambda (text) (string-search "page-ensured" text)) logged))))))

(ert-deftest zettel-workspace-test-wh-showing-a-page-asks-the-host ()
  "The host is told which page to show."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-show "alpha")
    ;; Assert
    (should (equal zettel-workspace--webhost-shown "id-alpha"))
    (should (= 1 (length (zettel-workspace-test-wh--sent "show"))))))

(ert-deftest zettel-workspace-test-wh-showing-a-page-tells-page-unload ()
  "Every show is noted to page-unload.el, which judges looks by it."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((noted nil))
      (cl-letf (((symbol-function 'zettel-workspace-page-unload-note-shown)
                 (lambda (ws) (push ws noted))))
        ;; Act
        (zettel-workspace-webhost-show "alpha")
        ;; Assert
        (should (equal noted '("alpha")))))))

(ert-deftest zettel-workspace-test-wh-showing-the-shown-page-sends-nothing ()
  "Every window change asks; only a change of page reaches the host."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (zettel-workspace-webhost-show "alpha")
    ;; Assert
    (should (= 1 (length (zettel-workspace-test-wh--sent "show"))))))

;;;; ---- A switch's instant rides its show ----

(ert-deftest zettel-workspace-test-wh-noting-a-switch-answers-its-instant ()
  "The noted instant is answered, for the switch's select to carry."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1700000000.123)))
        ;; Act
        (let ((started (zettel-workspace-webhost-note-switch "alpha")))
          ;; Assert
          (should (equal started 1700000000123)))))))

(ert-deftest zettel-workspace-test-wh-a-switch-to-the-shown-page-is-forgotten ()
  "A switch to the page already shown sends nothing and leaves nothing noted."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (zettel-workspace-webhost-show "alpha")
      (zettel-workspace-webhost-note-switch "alpha")
      ;; Act
      (zettel-workspace-webhost-show "alpha")
      ;; Assert
      (should-not zettel-workspace--webhost-switch-started)
      (should (= 1 (length (zettel-workspace-test-wh--sent "show")))))))

(ert-deftest zettel-workspace-test-wh-removing-a-page-forgets-it ()
  "A removed page is no longer held, nor its state kept."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Act
    (zettel-workspace-webhost-remove "alpha")
    ;; Assert
    (should-not (gethash "id-alpha" zettel-workspace--webhost-pages))
    (should-not (gethash "id-alpha" zettel-workspace--webhost-gates-admitted))))

(ert-deftest zettel-workspace-test-wh-removing-a-held-page-runs-the-page-removed-hook ()
  "A removal that drops a held page tells every page-removed function which
workspace's."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let (heard
          (zettel-workspace-webhost-page-removed-functions nil))
      (add-hook 'zettel-workspace-webhost-page-removed-functions (lambda (ws) (push ws heard)))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      ;; Act
      (zettel-workspace-webhost-remove "alpha" 'unloading)
      ;; Assert
      (should (equal heard '("alpha"))))))

(ert-deftest zettel-workspace-test-wh-removing-no-held-page-runs-no-page-removed-hook ()
  "A removal that clears only a gate slot drops no page, so it tells nobody."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let (heard
          (zettel-workspace-webhost-page-removed-functions nil))
      (add-hook 'zettel-workspace-webhost-page-removed-functions (lambda (ws) (push ws heard)))
      (zettel-workspace-webhost-set-gate-admitted "alpha" t)
      ;; Act
      (zettel-workspace-webhost-remove "alpha")
      ;; Assert
      (should-not heard))))

(ert-deftest zettel-workspace-test-wh-removing-with-nothing-held-sends-nothing ()
  "A teardown of a workspace whose page is already gone calls nothing on the host."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (let ((dropped (zettel-workspace-webhost-remove "alpha")))
          ;; Assert
          (should-not dropped)
          (should-not (zettel-workspace-test-wh--sent "remove"))
          (should (seq-some (lambda (text) (string-search "page-remove-skipped ws=alpha id=id-alpha cause=nothing-held" text))
                            logged)))))))

(ert-deftest zettel-workspace-test-wh-unloading-a-page-keeps-its-gate-slot ()
  "An unloaded page's workspace keeps its gate slot: the host draws the gate."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Act
    (zettel-workspace-webhost-remove "alpha" 'unloading)
    ;; Assert
    (should-not (gethash "id-alpha" zettel-workspace--webhost-pages))
    (should (gethash "id-alpha" zettel-workspace--webhost-gates-admitted))))

(ert-deftest zettel-workspace-test-wh-removing-the-shown-page-shows-none ()
  "The host shows nothing it no longer holds."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (zettel-workspace-webhost-remove "alpha")
    ;; Assert
    (should (null zettel-workspace--webhost-shown))))

(ert-deftest zettel-workspace-test-wh-a-held-page-is-reported-held ()
  "The host is meant to hold a page that was ensured."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act / Assert
    (should (zettel-workspace-webhost-has-page-p "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-handover-moves-the-hosts-calls-to-the-successor ()
  "The link accepting a successor points the host's calls at it, without a reload."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let ((reloaded nil)
          (successor (zettel-workspace-test-wh--conn "127.0.0.1:2")))
      (setq zettel-workspace-test-wh--successor successor)
      (cl-letf (((symbol-function 'zettel-workspace-webhost-reload) (lambda () (push t reloaded))))
        ;; Act
        (zettel-workspace-webhost-on-link-handover zettel-workspace-test-wh--primary successor))
      ;; Assert
      (should (null reloaded))
      (should (equal (zettel-workspace-test-wh--sent "setDaemon")
                     (list (zettel-workspace--webhost-script "setDaemon" "http://host.localhost:2"))))
      (should (equal zettel-workspace--webhost-daemon-origin "http://host.localhost:2")))))

(ert-deftest zettel-workspace-test-wh-a-page-reloaded-on-the-daemon-being-left-keeps-the-host-on-the-successor ()
  "After the handover moved the host, a page still on the daemon being left moves
nothing back."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let ((successor (zettel-workspace-test-wh--conn "127.0.0.1:2")))
      (setq zettel-workspace-test-wh--successor successor)
      (zettel-workspace-webhost-on-link-handover zettel-workspace-test-wh--primary successor)
      (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url)
                 (lambda (_ws) "http://ws-alpha.localhost:1/?moved=1")))
        ;; Act
        (zettel-workspace-webhost-reload-page "alpha"))
      ;; Assert
      (should (= 1 (length (zettel-workspace-test-wh--sent "setDaemon"))))
      (should (equal zettel-workspace--webhost-daemon-origin "http://host.localhost:2")))))

(ert-deftest zettel-workspace-test-wh-the-hosts-calls-move-once-per-daemon ()
  "The handover's acceptance and its promotion name one successor; the host is told
it once."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let ((leaving zettel-workspace-test-wh--primary)
          (successor (zettel-workspace-test-wh--conn "127.0.0.1:2")))
      (setq zettel-workspace-test-wh--successor successor)
      ;; Act
      (zettel-workspace-webhost-on-link-handover leaving successor)
      (setq zettel-workspace-test-wh--primary successor
            zettel-workspace-test-wh--successor nil)
      (zettel-workspace-webhost-on-link-promote leaving successor)
      ;; Assert
      (should (= 1 (length (zettel-workspace-test-wh--sent "setDaemon")))))))

(ert-deftest zettel-workspace-test-wh-a-promotion-moves-a-host-loaded-on-the-daemon-being-left ()
  "A host still on the daemon being left when the successor is promoted is moved
then."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let ((leaving zettel-workspace-test-wh--primary)
          (successor (zettel-workspace-test-wh--conn "127.0.0.1:2")))
      (setq zettel-workspace-test-wh--primary successor)
      ;; Act
      (zettel-workspace-webhost-on-link-promote leaving successor)
      ;; Assert
      (should (equal (zettel-workspace-test-wh--sent "setDaemon")
                     (list (zettel-workspace--webhost-script "setDaemon" "http://host.localhost:2")))))))

(ert-deftest zettel-workspace-test-wh-the-hosts-own-daemon-moves-nothing ()
  "Following the daemon that served the host tells the host nothing."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1"
          zettel-workspace--webhost-daemon-origin nil)
    ;; Act
    (zettel-workspace-webhost-follow-daemon)
    ;; Assert
    (should-not (zettel-workspace-test-wh--sent "setDaemon"))))

(ert-deftest zettel-workspace-test-wh-a-link-up-moves-the-hosts-calls-to-the-restarted-daemon ()
  "A daemon relinked to after a restart, on a fresh port, takes the host's calls."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let ((restarted (zettel-workspace-test-wh--conn "127.0.0.1:5")))
      (setq zettel-workspace-test-wh--primary restarted)
      ;; Act
      (zettel-workspace-webhost-on-link-up restarted)
      ;; Assert
      (should (equal (zettel-workspace-test-wh--sent "setDaemon")
                     (list (zettel-workspace--webhost-script "setDaemon" "http://host.localhost:5")))))))

(ert-deftest zettel-workspace-test-wh-a-link-up-on-the-hosts-own-daemon-moves-nothing ()
  "A link-up on the daemon that served the host tells the host nothing."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    ;; Act
    (zettel-workspace-webhost-on-link-up zettel-workspace-test-wh--primary)
    ;; Assert
    (should-not (zettel-workspace-test-wh--sent "setDaemon"))))

(ert-deftest zettel-workspace-test-wh-the-host-follows-the-links-handover-and-promotion ()
  "The host's calls are moved by the link's own edges, as the roster's are
(roster.el)."
  (should (memq #'zettel-workspace-webhost-on-link-up zettel-workspace-link-up-functions))
  (should (memq #'zettel-workspace-webhost-on-link-handover zettel-workspace-link-handover-functions))
  (should (memq #'zettel-workspace-webhost-on-link-promote zettel-workspace-link-promote-functions)))

(ert-deftest zettel-workspace-test-wh-a-reload-navigates-onto-the-successor ()
  "A reload mid-handover navigates the host onto the successor, never the daemon
being left."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let (navigated)
      (setq zettel-workspace-test-wh--successor (zettel-workspace-test-wh--conn "127.0.0.1:2"))
      (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (setq navigated uri))))
        ;; Act
        (zettel-workspace--webhost-navigate))
      ;; Assert
      (should (equal navigated "http://host.localhost:2/?host=1&reload=1")))))

(ert-deftest zettel-workspace-test-wh-killing-the-host-forgets-its-daemon ()
  "A killed host talks to no daemon; the next one records its own."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((buf (generate-new-buffer " host")))
      (setq zettel-workspace--webhost-buffer buf
            zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
      (cl-letf (((symbol-function 'zettel-workspace--frontend-kill-webview) #'kill-buffer))
        ;; Act
        (zettel-workspace-webhost-kill))
      ;; Assert
      (should (null zettel-workspace--webhost-url)))))

(ert-deftest zettel-workspace-test-wh-an-admitted-gate-is-kept-for-reloads ()
  "The admission is recorded, so a reloaded host gets it again."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Assert
    (should (gethash "id-alpha" zettel-workspace--webhost-gates-admitted))))

(ert-deftest zettel-workspace-test-wh-admitting-a-gate-names-its-workspace-alone ()
  "The chrome view is told which workspace, never a height of its own."
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Assert
    (should (equal (zettel-workspace-test-wh--sent "setGateAdmitted")
                   (list (zettel-workspace--webhost-script "setGateAdmitted" "id-alpha" t))))))

(ert-deftest zettel-workspace-test-wh-a-gate-admission-reaches-its-page-alone ()
  "Only the workspace's own page is told its gate may be drawn."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    ;; Act
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Assert
    (should (member '(:channel "zettel-workspace-host" :kind "gateAdmitted" :admitted t)
                    (zettel-workspace-test-wh--posts "alpha")))
    (should-not (member "gateAdmitted" (zettel-workspace-test-wh--kinds "beta")))))

(ert-deftest zettel-workspace-test-wh-withdrawing-a-gate-tells-its-page-and-the-chrome-view ()
  "A withdrawal reaches both surfaces that draw a gate, and is forgotten for
reloads."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-webhost-set-gate-admitted "alpha" nil)
    ;; Assert
    (should (equal (zettel-workspace-test-wh--posts "alpha")
                   '((:channel "zettel-workspace-host" :kind "gateAdmitted" :admitted nil))))
    (should (equal (zettel-workspace-test-wh--sent "setGateAdmitted")
                   (list (zettel-workspace--webhost-script "setGateAdmitted" "id-alpha" :json-false))))
    (should-not (gethash "id-alpha" zettel-workspace--webhost-gates-admitted))))

(ert-deftest zettel-workspace-test-wh-an-admission-already-told-is-not-told-again ()
  "Every redisplay may ask; only a change is sent."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act / Assert
    (should-not (zettel-workspace-webhost-set-gate-admitted "alpha" t))
    (should-not zettel-workspace-test-wh--calls)))

(ert-deftest zettel-workspace-test-wh-a-hello-hands-a-page-its-standing-admission ()
  "A page that loads while its composer is off screen for the gate may draw it."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (should (member "gateAdmitted" (zettel-workspace-test-wh--kinds "alpha")))))

(ert-deftest zettel-workspace-test-wh-an-unchanged-gate-height-is-not-sent-again ()
  "The height already told sends nothing."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-set-gate-height 90)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-webhost-set-gate-height 90)
    ;; Assert
    (should-not (zettel-workspace-test-wh--sent "setGateHeight"))))

(ert-deftest zettel-workspace-test-wh-a-gate-height-is-recorded ()
  "The height told is on an INFO record."
  (zettel-workspace-test-wh--with-host
    (let ((said nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into said)))
        ;; Act
        (zettel-workspace-webhost-set-gate-height 90)
        ;; Assert
        (should (equal said '("elisp.webhost.gate-height pixels=90")))))))

(ert-deftest zettel-workspace-test-wh-removing-a-page-forgets-its-held-ingress ()
  "A page dropped from the host takes its ingress entries with it."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-set-held-ingress "alpha" [])
    ;; Act
    (zettel-workspace-webhost-remove "alpha")
    ;; Assert
    (should-not (gethash "id-alpha" zettel-workspace--webhost-held-ingress))))

(ert-deftest zettel-workspace-test-wh-emacs-moving-its-focus-tells-the-pages ()
  "The selected window changing is relayed to every page of the host as a window's."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-focus-moved (selected-frame))
    ;; Assert
    (let ((sent (zettel-workspace-test-wh--sent "focusMoved")))
      (should (= 1 (length sent)))
      (should (string-search "h.focusMoved(\"window\")" (car sent))))))

(ert-deftest zettel-workspace-test-wh-using-the-composer-tells-the-pages ()
  "A key or a click in the composer is relayed to every page as the composer's."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-composer-used)
    ;; Assert
    (let ((sent (zettel-workspace-test-wh--sent "focusMoved")))
      (should (= 1 (length sent)))
      (should (string-search "h.focusMoved(\"composer\")" (car sent))))))

(ert-deftest zettel-workspace-test-wh-using-the-composer-with-no-host-sends-nothing ()
  "With no host there are no pages to tell of the composer, and no call is
attempted."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace-test-wh--host nil)
          (attempted nil))
      (cl-letf (((symbol-function 'zettel-workspace--webhost-call)
                 (lambda (&rest args) (push args attempted))))
        ;; Act
        (zettel-workspace-webhost-composer-used)
        ;; Assert
        (should-not attempted)))))

(ert-deftest zettel-workspace-test-wh-emacs-moving-its-focus-with-no-host-sends-nothing ()
  "With no host there are no pages to tell, and no call is attempted."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace-test-wh--host nil)
          (attempted nil))
      (cl-letf (((symbol-function 'zettel-workspace--webhost-call)
                 (lambda (&rest args) (push args attempted))))
        ;; Act
        (zettel-workspace-webhost-focus-moved)
        ;; Assert
        (should-not attempted)))))

(ert-deftest zettel-workspace-test-wh-focus-moves-are-hooked ()
  "Both of Emacs's focus edges run the relay."
  ;; Assert
  (should (memq #'zettel-workspace-webhost-focus-moved
                (default-value 'window-selection-change-functions)))
  (should (advice-function-member-p #'zettel-workspace-webhost-focus-moved
                                    after-focus-change-function)))

;;;; ---- Replay ----

(defun zettel-workspace-test-wh--load (status)
  "Deliver the host's `load-changed' at STATUS, the stage riding the event."
  (let ((last-input-event (list 'xwidget-event 'host-xwidget 'load-changed status)))
    (zettel-workspace--webhost-on-load 'load-changed)))

(ert-deftest zettel-workspace-test-wh-the-quiet-state-reaches-the-host-and-the-sidebar ()
  "Entering and leaving the quiet state are each one setQuiet call."
  (zettel-workspace-test-wh--with-host
    (let ((sidebar nil))
      (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-set-quiet) (lambda (q) (push q sidebar))))
        ;; Act
        (zettel-workspace-webhost-set-quiet t)
        (zettel-workspace-webhost-set-quiet nil)
        ;; Assert
        (should (equal (mapcar (lambda (call) (and (string-search "h.setQuiet(true)" call) t))
                               (zettel-workspace-test-wh--sent "setQuiet"))
                       '(t nil)))
        (should (equal (reverse sidebar) '(t nil)))))))

(ert-deftest zettel-workspace-test-wh-the-quiet-state-with-no-host-tells-only-the-sidebar ()
  "With no host the quiet state reaches the sidebar alone."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace-test-wh--host nil) (attempted nil) (sidebar nil))
      (cl-letf (((symbol-function 'zettel-workspace--webhost-call) (lambda (&rest args) (push args attempted)))
                ((symbol-function 'zettel-workspace-sidebar-view-set-quiet) (lambda (q) (push q sidebar))))
        ;; Act
        (zettel-workspace-webhost-set-quiet t)
        ;; Assert
        (should-not attempted)
        (should (equal sidebar '(t)))))))

(ert-deftest zettel-workspace-test-wh-the-quiet-state-is-followed ()
  "The host follows the persistent-wifi quiet hook."
  (should (memq #'zettel-workspace-webhost-set-quiet (default-value 'zettel-workspace-persistent-wifi-quiet-functions))))

(defmacro zettel-workspace-test-wh--after-reload (held shown &rest body)
  "Hold pages for HELD, show SHOWN, reload the host, then run BODY.
The calls sent before BODY are forgotten, so BODY reads only its own."
  (declare (indent 2))
  `(zettel-workspace-test-wh--with-host
     (dolist (ws ,held) (zettel-workspace-webhost-ensure-page ws 'shown))
     (zettel-workspace-webhost-show ,shown)
     (setq zettel-workspace--webhost-reload-started-ms 1700000000500)
     (zettel-workspace-test-wh--load "load-committed")
     (setq zettel-workspace-test-wh--calls nil)
     ,@body))

(ert-deftest zettel-workspace-test-wh-a-handed-over-page-is-not-handed-over-again ()
  "A page shown once after the reload is the host's: showing it again ensures
nothing."
  (zettel-workspace-test-wh--after-reload '("alpha" "beta") "alpha"
    (zettel-workspace-webhost-show "beta")
    (zettel-workspace-webhost-show "alpha")
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-webhost-show "beta")
    ;; Assert
    (should-not (zettel-workspace-test-wh--sent "ensure"))))

(defun zettel-workspace-test-wh--page-states-of (ws)
  "Every page-state report sent for WS, oldest first."
  (mapcar #'cadr (seq-filter (lambda (sent) (equal (car sent) ws))
                             (reverse zettel-workspace-test-wh--page-states))))

(ert-deftest zettel-workspace-test-wh-a-reload-restates-nothing-of-the-shown-page ()
  "The shown page is handed to the reloaded host at once, so nothing restates it."
  (zettel-workspace-test-wh--after-reload '("alpha" "beta") "alpha"
    ;; Assert
    (should-not (zettel-workspace-test-wh--page-states-of "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-deferred-page-of-no-known-workspace-restates-nothing ()
  "A page whose workspace its id does not name has no ref, and restates nothing."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) #'ignore))
      ;; Act
      (zettel-workspace--webhost-defer-page "id-alpha"))
    ;; Assert
    (should (zettel-workspace--webhost-deferred-p "id-alpha"))
    (should-not zettel-workspace-test-wh--page-states)))

(ert-deftest zettel-workspace-test-wh-ws-of-names-the-workspace-of-a-known-id ()
  "A page id resolves to the workspace whose ref carries it."
  (zettel-workspace-test-wh--with-host
    ;; Act / Assert
    (should (equal (zettel-workspace--webhost-ws-of "id-alpha") "alpha"))))

(ert-deftest zettel-workspace-test-wh-ws-of-answers-nil-for-an-unknown-id ()
  "An id no workspace's ref carries resolves to nil."
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) #'ignore))
      ;; Act / Assert
      (should-not (zettel-workspace--webhost-ws-of "id-alpha")))))

(defun zettel-workspace-test-wh--ensured-lanes ()
  "Each ensure sent, as (WORKSPACE . LANE), LANE nil for a plain ensure."
  (mapcar (lambda (script)
            (string-match "\"id-\\([a-z0-9]+\\)\",\"[^\"]*\",\\(?:null\\|\"\\([a-z]+\\)\"\\),\\(?:null\\|[0-9]+\\))" script)
            (cons (match-string 1 script) (match-string 2 script)))
          (zettel-workspace-test-wh--sent "ensure")))

(ert-deftest zettel-workspace-test-wh-a-load-replays-the-shown-page ()
  "A loaded host shows the page Emacs stands on again."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--load "load-committed")
    ;; Assert
    (should (= 1 (length (zettel-workspace-test-wh--sent "show"))))))

;;;; ---- A held-back page ----

(ert-deftest zettel-workspace-test-wh-hold-back-tells-the-host-the-page-and-its-dir ()
  "Holding a page back hands the host its id and the dir its load button names."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-hold-back "alpha")
    ;; Assert
    (should (equal (zettel-workspace-test-wh--sent "holdBack")
                   (list (zettel-workspace--webhost-script "holdBack" "id-alpha" "/tmp/alpha"))))
    (should (zettel-workspace-webhost-held-back-p "alpha"))))

(ert-deftest zettel-workspace-test-wh-hold-back-is-recorded-once ()
  "Holding the same page back again records nothing new."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-webhost-hold-back "alpha")
        (zettel-workspace-webhost-hold-back "alpha"))
      ;; Assert
      (should (= 1 (seq-count (lambda (text) (string-search "elisp.webhost.page-held-back ws=alpha" text))
                              logged))))))

(ert-deftest zettel-workspace-test-wh-hold-back-of-an-unregistered-workspace-signals ()
  "A workspace with no ref has no page to hold back: an error, recorded at ERROR."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((logged nil))
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into logged)))
        ;; Act / Assert
        (should-error (zettel-workspace-webhost-hold-back "alpha"))
        (should (seq-some (lambda (text) (string-search "elisp.webhost.hold-back-unregistered ws=alpha" text))
                          logged))
        (should-not (zettel-workspace-test-wh--sent "holdBack"))))))

(ert-deftest zettel-workspace-test-wh-ensuring-a-held-back-page-ends-the-hold ()
  "A page the host is asked to hold is held back no longer."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-hold-back "alpha")
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should-not (zettel-workspace-webhost-held-back-p "alpha"))))

(ert-deftest zettel-workspace-test-wh-removing-a-held-back-page-ends-the-hold ()
  "A removed workspace's page is held back no longer."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-hold-back "alpha")
    ;; Act
    (zettel-workspace-webhost-remove "alpha")
    ;; Assert
    (should-not (zettel-workspace-webhost-held-back-p "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-load-replays-a-shown-held-back-page-before-its-show ()
  "A loaded host is told the shown page is held back, then shown it."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace-page-unload-note-shown) #'ignore))
      (zettel-workspace-webhost-hold-back "alpha")
      (zettel-workspace-webhost-show "alpha"))
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--load "load-committed")
    ;; Assert
    (let ((scripts (reverse (mapcar #'car zettel-workspace-test-wh--calls))))
      (should (equal (seq-filter (lambda (script) (or (string-search "h.holdBack(" script)
                                                      (string-search "h.show(" script)))
                                 scripts)
                     (list (zettel-workspace--webhost-script "holdBack" "id-alpha" "/tmp/alpha")
                           (zettel-workspace--webhost-script "show" "id-alpha")))))))

;;;; ---- The sidebar's web view follows the host (sidebar-view.el) ----

(defmacro zettel-workspace-test-wh--with-sidebar-told (&rest body)
  "Run BODY with every call the host makes on the sidebar recorded in `told'.
`told' holds (FUNCTION . ARGS), newest first."
  (declare (indent 0))
  `(let ((told nil))
     (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-mark-shown)
                (lambda (&rest args) (push (cons 'mark-shown args) told)))
               ((symbol-function 'zettel-workspace-sidebar-view-follow-daemon)
                (lambda (&rest args) (push (cons 'follow-daemon args) told)))
               ((symbol-function 'zettel-workspace-sidebar-view-set-log-level)
                (lambda (&rest args) (push (cons 'set-log-level args) told)))
               ((symbol-function 'zettel-workspace-sidebar-view-focus-moved)
                (lambda (&rest args) (push (cons 'focus-moved args) told)))
               ((symbol-function 'zettel-workspace-sidebar-view-navigate)
                (lambda (&rest args) (push (cons 'navigate args) told)))
               ((symbol-function 'zettel-workspace-sidebar-view-kill)
                (lambda (&rest args) (push (cons 'kill args) told))))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-showing-a-page-marks-its-row-in-the-sidebar ()
  "The sidebar's highlight moves with the page the host shows."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (zettel-workspace-webhost-show "alpha")
      (should (equal told '((mark-shown "id-alpha")))))))

(ert-deftest zettel-workspace-test-wh-showing-the-shown-page-marks-nothing-again ()
  "A show of the page already shown leaves the sidebar alone too."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (zettel-workspace-webhost-show "alpha")
      (zettel-workspace-webhost-show "alpha")
      (should (equal told '((mark-shown "id-alpha")))))))

(ert-deftest zettel-workspace-test-wh-following-a-daemon-points-the-sidebar-at-it ()
  "A handover points the sidebar at the daemon the host follows."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (setq zettel-workspace-test-wh--successor (zettel-workspace-test-wh--conn "127.0.0.1:2"))
      (zettel-workspace-webhost-follow-daemon)
      (should (equal told '((follow-daemon "http://host.localhost:2")))))))

(ert-deftest zettel-workspace-test-wh-a-log-level-reaches-the-sidebar ()
  "A log level window raises the sidebar with the host."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (let ((zettel-workspace--webhost-log-level nil))
        (zettel-workspace-webhost-set-log-level 'debug 1792000000000)
        (should (equal told '((set-log-level debug 1792000000000))))))))

(ert-deftest zettel-workspace-test-wh-a-focus-move-reaches-the-sidebar ()
  "Emacs moving its focus is told to the sidebar as to the pages."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (zettel-workspace-webhost-focus-moved)
      (should (equal told '((focus-moved "window")))))))

(ert-deftest zettel-workspace-test-wh-using-the-composer-reaches-the-sidebar ()
  "A key or a click in the composer is told to the sidebar as to the pages."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (zettel-workspace-webhost-composer-used)
      (should (equal told '((focus-moved "composer")))))))

(ert-deftest zettel-workspace-test-wh-a-host-reload-reloads-the-sidebar-on-the-same-daemon ()
  "The sidebar reloads with the host, onto the daemon the host reloads onto."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget) #'ignore))
        (let ((conn (zettel-workspace-test-wh--conn "127.0.0.1:3")))
          (setq zettel-workspace-test-wh--primary conn)
          (zettel-workspace--webhost-navigate)
          (should (equal told (list (list 'navigate conn)))))))))

(ert-deftest zettel-workspace-test-wh-killing-the-host-kills-the-sidebar ()
  "The sidebar goes with the host."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-sidebar-told
      (let ((zettel-workspace--webhost-buffer (generate-new-buffer " *wh-kill*")))
        (cl-letf (((symbol-function 'zettel-workspace--frontend-kill-webview) #'kill-buffer))
          (zettel-workspace-webhost-kill))
        (should (equal told '((kill))))))))

;;;; ---- The sidebar's offset ----

(ert-deftest zettel-workspace-test-wh-a-loading-host-is-handed-no-level-offset ()
  "Both windows level, the host's own zero stands and nothing is sent."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace--webhost-replay)
    (should-not (zettel-workspace-test-wh--sent "setSidebarOffset"))))

;;;; ---- The log level window ----

(ert-deftest zettel-workspace-test-wh-set-log-level-tells-the-host-the-window ()
  "A raised level is sent to the host with its window's end."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-log-level nil))
      (zettel-workspace-webhost-set-log-level 'debug 1792000000000)
      (should (equal (zettel-workspace-test-wh--sent "setLogLevel")
                     (list (zettel-workspace--webhost-script "setLogLevel" "debug" 1792000000000)))))))

(ert-deftest zettel-workspace-test-wh-set-log-level-info-closes-the-window ()
  "Info, with no end, is sent as the close and forgets the window."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-log-level '(debug . 1792000000000)))
      (zettel-workspace-webhost-set-log-level 'info nil)
      (should (null zettel-workspace--webhost-log-level))
      (should (string-search "h.setLogLevel(\"info\",null)" (car (zettel-workspace-test-wh--sent "setLogLevel")))))))

(ert-deftest zettel-workspace-test-wh-a-load-replays-a-standing-log-level-window ()
  "A host that loads while a window stands is raised again."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-log-level nil))
      (zettel-workspace-webhost-set-log-level 'debug (round (* 1000 (+ (float-time) 60))))
      (setq zettel-workspace-test-wh--calls nil)
      (zettel-workspace-test-wh--load "load-committed")
      (should (= 1 (length (zettel-workspace-test-wh--sent "setLogLevel")))))))

(ert-deftest zettel-workspace-test-wh-a-load-replays-no-ended-log-level-window ()
  "A window that has ended is not handed to a host that loads after it."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-log-level (cons 'debug (round (* 1000 (- (float-time) 1))))))
      (zettel-workspace-test-wh--load "load-committed")
      (should (null (zettel-workspace-test-wh--sent "setLogLevel"))))))

(ert-deftest zettel-workspace-test-wh-a-load-replays-the-gate-slot-of-a-workspace-with-no-page ()
  "A loaded host gets the gate slot of a workspace whose page is unloaded."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    (zettel-workspace-webhost-remove "alpha" 'unloading)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--load "load-committed")
    ;; Assert
    (should (= 1 (length (zettel-workspace-test-wh--sent "setGateAdmitted"))))))

(ert-deftest zettel-workspace-test-wh-another-event-replays-nothing ()
  "Only a load replays."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (let ((last-input-event '(xwidget-event host-xwidget decide-policy)))
      (zettel-workspace--webhost-on-load 'decide-policy))
    ;; Assert
    (should (null zettel-workspace-test-wh--calls))))

(ert-deftest zettel-workspace-test-wh-the-load-handler-takes-the-one-argument-live-hosts-pass ()
  "A host's installed callback outlives a hot reload and calls the handler with one
argument."
  ;; Act
  (let ((arity (func-arity #'zettel-workspace--webhost-on-load)))
    ;; Assert
    (should (equal arity '(1 . 1)))))

(ert-deftest zettel-workspace-test-wh-the-load-watch-keeps-the-prior-handler ()
  "The xwidget's own handler still gets every event."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((props nil) (seen nil))
      (cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (plist-get props prop)))
                ((symbol-function 'xwidget-put) (lambda (_xw prop value) (setq props (plist-put props prop value)))))
        (setq props (list 'callback (lambda (_xw event) (push event seen))))
        (zettel-workspace--webhost-watch-load 'host-xwidget)
        ;; Act
        (let ((last-input-event '(xwidget-event host-xwidget load-changed "load-finished")))
          (funcall (plist-get props 'callback) 'host-xwidget 'load-changed)))
      ;; Assert
      (should (equal seen '(load-changed))))))

;;;; ---- The boot, read at the load ----

(defun zettel-workspace-test-wh--boot-reads ()
  "The boot reads sent, each as (SCRIPT . CALLBACK), oldest first."
  (seq-filter (lambda (call) (equal (car call) (zettel-workspace--webview-boot-script "zettelHost")))
              (reverse zettel-workspace-test-wh--calls)))

(ert-deftest zettel-workspace-test-wh-a-committed-load-reads-no-boot ()
  "The commit replays; only the finish reads the boot."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    ;; Act
    (zettel-workspace-test-wh--load "load-committed")
    ;; Assert
    (should-not (zettel-workspace-test-wh--boot-reads))))

(ert-deftest zettel-workspace-test-wh-the-blank-documents-finish-reads-no-boot ()
  "WebKit's about:blank is not the host's page, so it has no boot to read."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "about:blank"
      ;; Act
      (zettel-workspace-test-wh--load "load-finished")
      ;; Assert
      (should-not (zettel-workspace-test-wh--boot-reads)))))

(ert-deftest zettel-workspace-test-wh-a-strayed-documents-finish-reads-no-boot ()
  "An outward site the host strayed to is not the host's page."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "https://example.com/"
      ;; Act
      (zettel-workspace-test-wh--load "load-finished")
      ;; Assert
      (should-not (zettel-workspace-test-wh--boot-reads)))))

(ert-deftest zettel-workspace-test-wh-the-boot-script-asks-for-the-pages-own-global ()
  "Each web view's page is asked whether the global it hands Emacs is defined."
  ;; Act
  (let ((script (zettel-workspace--webview-boot-script "zettelSidebar")))
    ;; Assert
    (should (string-prefix-p "JSON.stringify({started:!!window.zettelSidebar," script))))

(defun zettel-workspace-test-wh--boot-logged (raw)
  "Record the host's RAW boot answer and return (LEVEL . LINE) for every line
logged."
  (zettel-workspace-test-wh--leveled (lambda () (zettel-workspace--webhost-on-boot raw))))

(ert-deftest zettel-workspace-test-wh-a-boot-that-threw-is-recorded-at-error-naming-each-error ()
  "Every error the page kept is named, at ERROR."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--boot-logged
                   "{\"started\":false,\"hooked\":true,\"errors\":[\"error: ReferenceError: Cannot access uninitialized variable. at http://h/assets/app-1.js:1:15005\"]}")))
      ;; Assert
      (should (equal logged
                     '((error . "elisp.webview.boot-errors view=host started=nil errors=(\"error: ReferenceError: Cannot access uninitialized variable. at http://h/assets/app-1.js:1:15005\")")))))))

(ert-deftest zettel-workspace-test-wh-a-boot-without-errors-is-recorded-at-info ()
  "A host that threw nothing is recorded at INFO, started or not yet."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--boot-logged "{\"started\":true,\"hooked\":true,\"errors\":[]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webview.boot-state view=host started=t hooked=t")))))))

(ert-deftest zettel-workspace-test-wh-a-page-without-the-error-hook-says-so ()
  "A page from a build before the hook has kept no errors, and the record says so."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--boot-logged "{\"started\":false,\"hooked\":false,\"errors\":[]}")))
      ;; Assert
      (should (equal logged '((info . "elisp.webview.boot-state view=host started=nil hooked=nil")))))))

(ert-deftest zettel-workspace-test-wh-an-unreadable-boot-answer-is-recorded-at-error ()
  "An answer that is not JSON is an ERROR naming it, never dropped."
  (zettel-workspace-test--with-clean-state
    ;; Act
    (let ((logged (zettel-workspace-test-wh--boot-logged "not json")))
      ;; Assert
      (should (equal (mapcar #'car logged) '(error)))
      (should (string-prefix-p "elisp.webview.boot-unreadable view=host raw=\"not json\"" (cdar logged))))))

;;;; ---- The callback by name ----

(defmacro zettel-workspace-test-wh--with-props (props &rest body)
  "Run BODY with the xwidget's properties held in the plist variable PROPS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'xwidget-get) (lambda (_xw prop) (plist-get ,props prop)))
             ((symbol-function 'xwidget-put)
              (lambda (_xw prop value) (setq ,props (plist-put ,props prop value)))))
     ,@body))

(ert-deftest zettel-workspace-test-wh-the-load-watch-installs-the-callback-by-name ()
  "The host's callback is a symbol, so a hot reload reaches it."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((props (list 'callback 'xwidget-webkit-callback)))
      (zettel-workspace-test-wh--with-props props
        ;; Act
        (zettel-workspace--webhost-watch-load 'host-xwidget))
      ;; Assert
      (should (eq (plist-get props 'callback) 'zettel-workspace--webhost-callback)))))

(ert-deftest zettel-workspace-test-wh-the-installed-callback-reaches-a-redefined-handler ()
  "A handler redefined after the host was watched is the one a load runs."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((props nil) (seen nil))
      (zettel-workspace-test-wh--with-props props
        (zettel-workspace--webhost-watch-load 'host-xwidget)
        (cl-letf (((symbol-function 'zettel-workspace--webhost-on-load)
                   (lambda (event-type &optional _status) (push event-type seen))))
          ;; Act
          (funcall (plist-get props 'callback) 'host-xwidget 'load-changed)))
      ;; Assert
      (should (equal seen '(load-changed))))))

(ert-deftest zettel-workspace-test-wh-a-rewatch-replaces-an-earlier-builds-closure ()
  "A host an earlier build wrapped in a closure is put back on the callback by
name."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((props (list 'callback (lambda (_xw _event) 'earlier-build))))
      (zettel-workspace-test-wh--with-props props
        ;; Act
        (zettel-workspace--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'callback) 'zettel-workspace--webhost-callback)))))

(ert-deftest zettel-workspace-test-wh-a-rewatch-restores-the-creators-handler-as-prior ()
  "The closure held the creator's handler, so that handler runs first again."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((props (list 'callback (lambda (_xw _event) 'earlier-build))))
      (zettel-workspace-test-wh--with-props props
        ;; Act
        (zettel-workspace--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'zettel-workspace-prior-callback) 'xwidget-webkit-callback)))))

(ert-deftest zettel-workspace-test-wh-a-rewatch-keeps-a-host-already-called-by-name ()
  "A host already on the callback by name keeps the prior handler it was watched
with."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let* ((prior (lambda (_xw _event) 'prior))
           (props (list 'callback prior)))
      (zettel-workspace-test-wh--with-props props
        (zettel-workspace--webhost-watch-load 'host-xwidget)
        ;; Act
        (zettel-workspace--webhost-rewatch))
      ;; Assert
      (should (eq (plist-get props 'zettel-workspace-prior-callback) prior)))))

(ert-deftest zettel-workspace-test-wh-a-rewatch-without-a-host-touches-nothing ()
  "With no host there is no callback to put back."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace-test-wh--host nil) (props nil))
      (zettel-workspace-test-wh--with-props props
        ;; Act
        (zettel-workspace--webhost-rewatch))
      ;; Assert
      (should (null props)))))

(ert-deftest zettel-workspace-test-wh-a-rewatch-is-logged ()
  "Putting a host back on the callback by name is recorded with what it replaced."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let* ((closure (lambda (_xw _event) 'earlier-build))
           (props (list 'callback closure))
           (logged nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-test-wh--with-props props
          ;; Act
          (zettel-workspace--webhost-rewatch)))
      ;; Assert
      (should (member (format "elisp.webhost.rewatched replaced=%s" (type-of closure)) logged)))))

;;;; ---- Reload ----

(ert-deftest zettel-workspace-test-wh-a-reload-burst-reloads-the-host-once ()
  "A rollout's burst of pushes reloads the host once, on the next turn."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((armed 0))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (setq armed (1+ armed)) 'reload-timer)))
        ;; Act
        (zettel-workspace-webhost-reload)
        (zettel-workspace-webhost-reload))
      ;; Assert
      (should (= armed 1)))))

(ert-deftest zettel-workspace-test-wh-a-deploy-reloads-the-host-once-per-build ()
  "Pushes naming one build, over several turns, reload the host once; a new build
again."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let ((reloads nil))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (&rest _) (push zettel-workspace--webhost-build reloads) 'reload-timer)))
        ;; Act
        (dolist (build '("Web2" "Web2" "Web2" "Web3"))
          (setq zettel-workspace--webhost-reload-timer nil)
          (zettel-workspace-webhost-reload-onto build)))
      ;; Assert
      (should (equal (length reloads) 2))
      (should (equal zettel-workspace--webhost-build "Web3")))))

(ert-deftest zettel-workspace-test-wh-a-reload-of-unnamed-build-forgets-the-deploys ()
  "A reload nobody named a build for (a handover's) forgets the deploy's build."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) 'reload-timer)))
      (zettel-workspace-webhost-reload-onto "Web2")
      (setq zettel-workspace--webhost-reload-timer nil)
      ;; Act
      (zettel-workspace-webhost-reload))
    ;; Assert
    (should (null zettel-workspace--webhost-build))))

(ert-deftest zettel-workspace-test-wh-a-reload-clears-the-burst ()
  "Once the host reloaded, the next rollout reloads it again."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-reload-timer 'reload-timer)
    (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget) #'ignore))
      ;; Act
      (setq zettel-workspace-test-wh--primary (zettel-workspace-test-wh--conn "127.0.0.1:4242"))
      (zettel-workspace--webhost-reload-now))
    ;; Assert
    (should (null zettel-workspace--webhost-reload-timer))))

;;;; ---- The host's address ----

(ert-deftest zettel-workspace-test-wh-the-host-url-is-on-the-daemons-port ()
  "The host page is served by the daemon, at a host name of its own."
  ;; Arrange
  (let ((conn (zettel-workspace-test-wh--conn "127.0.0.1:5151")))
    ;; Act / Assert
    (should (equal (zettel-workspace-webhost-url conn) "http://host.localhost:5151/?host=1"))))

(ert-deftest zettel-workspace-test-wh-a-host-url-without-an-address-signals ()
  "A host addressed at nothing is refused loudly."
  ;; Arrange
  (let ((conn (zettel-workspace-test-wh--conn nil)))
    ;; Act / Assert
    (should-error (zettel-workspace-webhost-url conn))))

;;;; ---- The host's buffer ----

(ert-deftest zettel-workspace-test-wh-the-host-buffer-refuses-a-foreign-kill ()
  "A perspective killing its buffers must not take every page with it."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore))
      ;; Act / Assert
      (should-not (zettel-workspace--webhost-refuse-kill)))))

(ert-deftest zettel-workspace-test-wh-a-refused-kill-is-recorded-at-info ()
  "The refusal is recorded at info, never silent and never warn."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let (informed warned)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into informed))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into warned)))
        ;; Act
        (zettel-workspace--webhost-refuse-kill))
      ;; Assert
      (should (string-prefix-p "elisp.webhost.kill-refused" (car informed)))
      (should-not warned))))

(ert-deftest zettel-workspace-test-wh-the-host-buffer-allows-its-own-kill ()
  "This module's own kill goes through."
  ;; Arrange
  (let ((zettel-workspace--webhost-killing t))
    ;; Act / Assert
    (should (zettel-workspace--webhost-refuse-kill))))

;;;; ---- The host's reload generation ----

(ert-deftest zettel-workspace-test-wh-every-host-load-is-the-next-generation ()
  "Each load of the host states one generation more than the last."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (let (navigated)
      (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
      (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri navigated))))
        ;; Act
        (zettel-workspace--webhost-load 'host-xwidget)
        (zettel-workspace--webhost-load 'host-xwidget))
      ;; Assert
      (should (equal (reverse navigated) '("http://host.localhost:1/?host=1&reload=1"
                                           "http://host.localhost:1/?host=1&reload=2")))
      (should (= zettel-workspace--webhost-reload-generation 2)))))

(ert-deftest zettel-workspace-test-wh-a-document-url-states-the-current-generation ()
  "A host or sidebar URL is loaded at the host's current generation."
  ;; Arrange
  (let ((zettel-workspace--webhost-reload-generation 7))
    ;; Act / Assert
    (should (equal (zettel-workspace-webhost-document-url "http://host.localhost:1/?sidebar=1")
                   "http://host.localhost:1/?sidebar=1&reload=7"))))

(ert-deftest zettel-workspace-test-wh-a-new-host-starts-at-generation-zero ()
  "The host created after another is generation 0 again."
  ;; Arrange
  (zettel-workspace-test--with-clean-state
    (let ((zettel-workspace--webhost-reload-generation 5)
          (zettel-workspace--webhost-buffer nil)
          (zettel-workspace--webhost-url nil)
          made)
      (cl-letf (((symbol-function 'zettel-workspace-webhost-xwidget) (lambda () nil))
                ((symbol-function 'zettel-workspace-webhost-daemon-conn)
                 (lambda () (zettel-workspace-test-wh--conn "127.0.0.1:3")))
                ((symbol-function 'zettel-workspace--webview-make-hidden)
                 (lambda (url &rest _) (setq made url) (generate-new-buffer " host-test")))
                ((symbol-function 'zettel-workspace--frontend-owned-widget) (lambda (_buf) 'host-xwidget))
                ((symbol-function 'zettel-workspace--webhost-watch-load) #'ignore)
                ((symbol-function 'zettel-workspace--emit-info) #'ignore))
        ;; Act
        (zettel-workspace-webhost-ensure))
      ;; Assert
      (should (equal made "http://host.localhost:3/?host=1&reload=0"))
      (should (equal zettel-workspace--webhost-url "http://host.localhost:3/?host=1"))
      (kill-buffer zettel-workspace--webhost-buffer))))

;;;; ---- An outward link never opens in the host ----

(defmacro zettel-workspace-test-wh--with-committed-uri (uri &rest body)
  "Run BODY with the host showing URI and its navigations recorded in `navigated'."
  (declare (indent 1))
  `(let ((navigated nil))
     (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
     (cl-letf (((symbol-function 'xwidget-webkit-uri) (lambda (_xw) ,uri))
               ((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                (lambda (_xw url) (push url navigated))))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-a-host-that-strays-is-taken-back ()
  "A host committed outside its origin is navigated back to its own page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (equal navigated '("http://host.localhost:1/?host=1&reload=1"))))))

(ert-deftest zettel-workspace-test-wh-a-host-that-strays-is-recorded-at-error ()
  "The stray navigation is recorded at ERROR, naming the URI."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      (let (errors)
        (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
          ;; Act
          (zettel-workspace-test-wh--load "load-committed"))
        ;; Assert
        (should (seq-some (lambda (line) (string-prefix-p "elisp.webhost.navigated-away uri=https://github.com/x/y/pull/1" line))
                          errors))))))

(ert-deftest zettel-workspace-test-wh-a-host-that-strays-replays-no-page-into-the-site ()
  "Nothing is replayed into the site the host strayed to."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--calls nil)
    (zettel-workspace-test-wh--with-committed-uri "https://github.com/x/y/pull/1"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (null (zettel-workspace-test-wh--sent "ensure"))))))

(ert-deftest zettel-workspace-test-wh-the-hosts-own-page-is-not-taken-back ()
  "The host's own page commits as before: nothing is navigated."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "http://host.localhost:1/?host=1"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (null navigated)))))

(ert-deftest zettel-workspace-test-wh-the-blank-document-is-not-taken-back ()
  "WebKit's about:blank commit ahead of the first load navigates nothing."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "about:blank"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (null navigated)))))

(ert-deftest zettel-workspace-test-wh-the-blank-document-is-not-recorded-at-error ()
  "The about:blank commit is no outward link, so nothing is recorded at ERROR."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "about:blank"
      (let (errors)
        (cl-letf (((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors)))
          ;; Act
          (zettel-workspace-test-wh--load "load-committed"))
        ;; Assert
        (should (null errors))))))

(ert-deftest zettel-workspace-test-wh-the-blank-document-replays-no-page ()
  "The blank document is not the host's page: nothing is replayed into it."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--calls nil)
    (zettel-workspace-test-wh--with-committed-uri "about:blank"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (null (zettel-workspace-test-wh--sent "ensure"))))))

(ert-deftest zettel-workspace-test-wh-another-port-on-the-host-name-is-taken-back ()
  "Only the host's exact origin is its own: another port strayed."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-committed-uri "http://host.localhost:9/?host=1"
      ;; Act
      (zettel-workspace-test-wh--load "load-committed")
      ;; Assert
      (should (equal navigated '("http://host.localhost:1/?host=1&reload=1"))))))

;;;; ---- Downtime of the viewed workspace across a daemon change ----

(defvar zettel-workspace-test-wh--walk-start nil
  "The downtime start the stubbed walk of every workspace carries, or nil.")

(defmacro zettel-workspace-test-wh--with-walk-start (ms &rest body)
  "Run BODY with every walk carrying downtime start MS, given up once."
  (declare (indent 1))
  `(let ((zettel-workspace-test-wh--walk-start ,ms))
     (cl-letf (((symbol-function 'zettel-workspace-host-take-downtime)
                (lambda (_ws) (prog1 zettel-workspace-test-wh--walk-start
                                (setq zettel-workspace-test-wh--walk-start nil)))))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-the-downtime-start-of-the-shown-workspace-is-now ()
  "The start answered for the workspace the user is viewing is the instant of the
call."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (let ((started (cl-letf (((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1700000000400)))
                     (zettel-workspace-webhost-downtime-start "alpha"))))
      ;; Assert
      (should (= started 1700000000400)))))

(ert-deftest zettel-workspace-test-wh-a-workspace-the-user-is-not-viewing-has-no-downtime-start ()
  "Only the shown page's workspace is the one whose downtime the user feels."
  ;; Arrange
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'shown)
    (zettel-workspace-webhost-show "beta")
    ;; Act / Assert
    (should (null (zettel-workspace-webhost-downtime-start "alpha")))))

;;;; ---- Page views: one web view per loaded page ----

(defvar zettel-workspace-test-wh--logged nil
  "The INFO, WARN and ERROR records a capturing case logged, newest first.")

(defmacro zettel-workspace-test-wh--capturing (&rest body)
  "Run BODY recording every INFO, WARN and ERROR record as (LEVEL . TEXT)."
  (declare (indent 0))
  `(let ((zettel-workspace-test-wh--logged nil))
     (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-wh--logged 'info))
               ((symbol-function 'zettel-workspace--emit-warn)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-wh--logged 'warn))
               ((symbol-function 'zettel-workspace--emit-error)
                (zettel-workspace-test--record-leveled-into zettel-workspace-test-wh--logged 'error)))
       ,@body)))

(defun zettel-workspace-test-wh--logged-p (level text)
  "Non-nil when a record at LEVEL containing TEXT was captured."
  (seq-find (lambda (record) (and (eq (car record) level) (string-search text (cdr record))))
            zettel-workspace-test-wh--logged))

(defun zettel-workspace-test-wh--view (ws)
  "WS's page view."
  (gethash (concat "id-" ws) zettel-workspace--webhost-views))

(defun zettel-workspace-test-wh--hello (ws)
  "WS's page says hello, as it does when it boots."
  (zettel-workspace-test-wh--message ws "hello"))

(ert-deftest zettel-workspace-test-wh-ensuring-a-page-makes-a-view-at-its-url ()
  "An ensured page is a web view of its own, at the workspace's URL."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (equal (mapcar #'car zettel-workspace-test-wh--views) '("http://ws-alpha.localhost:1/")))
    (should (equal (zettel-workspace-webhost-view-url (zettel-workspace-test-wh--view "alpha"))
                   "http://ws-alpha.localhost:1/"))))

(ert-deftest zettel-workspace-test-wh-a-new-view-is-attached-hidden-at-once ()
  "A view is attached to the frame's window the moment it is made, so WebKit runs
it."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (equal (mapcar #'car zettel-workspace-test-wh--attached) (list (zettel-workspace-test-wh--view-xw "alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-view-is-named-hidden-after-its-workspace-id ()
  "A page view's buffer is hidden, named for its workspace id."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (equal (buffer-name (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha")))
                   " *agent-page-id-alpha*"))))

(ert-deftest zettel-workspace-test-wh-a-view-s-buffer-refuses-a-foreign-kill ()
  "Only this module may kill a page view's buffer."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act / Assert
    (with-current-buffer (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))
      (should-not (zettel-workspace--webhost-refuse-page-kill))
      (let ((zettel-workspace--webhost-killing t))
        (should (zettel-workspace--webhost-refuse-page-kill))))))

(ert-deftest zettel-workspace-test-wh-ensuring-a-page-twice-makes-one-view ()
  "A page already standing at its URL is left alone."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (= 1 (length zettel-workspace-test-wh--views)))))

(ert-deftest zettel-workspace-test-wh-a-view-watches-its-events-by-name ()
  "A page view's callback is installed by name, keeping its prior handler."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (eq (xwidget-get (zettel-workspace-test-wh--view-xw "alpha") 'callback)
                'zettel-workspace--webhost-page-callback))))

(ert-deftest zettel-workspace-test-wh-a-page-not-shown-re-pointed-is-a-new-view ()
  "A page re-pointed while not shown ends its view and loads a new one at once."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (let ((old (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))))
      (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
        ;; Act
        (zettel-workspace-webhost-reload-page "alpha"))
      ;; Assert
      (should-not (buffer-live-p old))
      (should (equal (zettel-workspace-webhost-view-url (zettel-workspace-test-wh--view "alpha"))
                     "http://ws-alpha.localhost:2/")))))

(ert-deftest zettel-workspace-test-wh-a-shown-page-re-pointed-stays-until-its-replacement-draws ()
  "A shown, drawn page re-pointed keeps its view on screen while its replacement
loads."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
    (let ((old (zettel-workspace-test-wh--view "alpha")))
      (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
        ;; Act
        (zettel-workspace-webhost-reload-page "alpha"))
      ;; Assert
      (should (eq (zettel-workspace-test-wh--view "alpha") old))
      (should (gethash "id-alpha" zettel-workspace--webhost-incoming)))))

(ert-deftest zettel-workspace-test-wh-a-replacement-that-draws-takes-the-page-s-place ()
  "The replacement's drawn swaps it in and ends the view it replaced."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
    (let ((old (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))))
      (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
        (zettel-workspace-webhost-reload-page "alpha"))
      (let ((fresh (gethash "id-alpha" zettel-workspace--webhost-incoming)))
        ;; Act
        (zettel-workspace-test-wh--message-from (zettel-workspace-test-wh--xw (zettel-workspace-webhost-view-buffer fresh))
                                          "drawn" '(:what "page"))
        ;; Assert
        (should (eq (zettel-workspace-test-wh--view "alpha") fresh))
        (should-not (gethash "id-alpha" zettel-workspace--webhost-incoming))
        (should-not (buffer-live-p old))))))

(ert-deftest zettel-workspace-test-wh-a-replacement-past-its-bound-is-shown-as-it-is-at-warn ()
  "A replacement that never says it drew is swapped in at its bound, recorded at
WARN."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
    (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
      (zettel-workspace-webhost-reload-page "alpha"))
    (let ((fresh (gethash "id-alpha" zettel-workspace--webhost-incoming)))
      ;; Act
      (zettel-workspace-test-wh--capturing
        (zettel-workspace-test-wh--fire #'zettel-workspace--webhost-replacement-overdue)
        ;; Assert
        (should (eq (zettel-workspace-test-wh--view "alpha") fresh))
        (should (zettel-workspace-test-wh--logged-p 'warn "replacement-overdue"))))))

(ert-deftest zettel-workspace-test-wh-a-reload-in-place-of-a-page-being-replaced-reloads-the-replacement ()
  "A page being replaced reloads its replacement, never the view it replaces."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
    (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
      (zettel-workspace-webhost-reload-page "alpha")
      (let ((fresh-xw (zettel-workspace-test-wh--xw (zettel-workspace-webhost-view-buffer (gethash "id-alpha" zettel-workspace--webhost-incoming)))))
        ;; Act
        (zettel-workspace-webhost-reload-page "alpha")
        ;; Assert
        (should (equal (mapcar #'car zettel-workspace-test-wh--navigated) (list fresh-xw)))))))

(ert-deftest zettel-workspace-test-wh-reloading-a-page-at-its-url-navigates-its-view ()
  "A page reloaded at the URL it stands at loads again in its own view."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--hello "alpha")
    ;; Act
    (zettel-workspace-webhost-reload-page "alpha")
    ;; Assert
    (let ((view (zettel-workspace-test-wh--view "alpha")))
      (should (equal zettel-workspace-test-wh--navigated
                     (list (cons (zettel-workspace-test-wh--view-xw "alpha") "http://ws-alpha.localhost:1/"))))
      (should-not (zettel-workspace-webhost-view-hello view))
      (should (zettel-workspace-webhost-view-pending-reload view)))))

(ert-deftest zettel-workspace-test-wh-a-deferred-page-reloaded-is-re-pointed-with-no-view ()
  "A deferred page reloaded at a new URL records the URL and loads nothing."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (zettel-workspace--webhost-defer-page "id-alpha")
    (cl-letf (((symbol-function 'zettel-workspace-frontend-webview-url) (lambda (_ws) "http://ws-alpha.localhost:2/")))
      ;; Act
      (zettel-workspace-webhost-reload-page "alpha"))
    ;; Assert
    (should-not (zettel-workspace-test-wh--view "alpha"))
    (should (equal (zettel-workspace--webhost-page-url "id-alpha") "http://ws-alpha.localhost:2/"))))

(ert-deftest zettel-workspace-test-wh-removing-a-page-ends-its-view ()
  "A removed page's view ends with it, and its buffer with it."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((buf (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))))
      ;; Act
      (should (zettel-workspace-webhost-remove "alpha"))
      ;; Assert
      (should-not (zettel-workspace-test-wh--view "alpha"))
      (should-not (buffer-live-p buf)))))

(ert-deftest zettel-workspace-test-wh-removing-a-gate-slot-alone-answers-no-page ()
  "A removal that drops only a gate slot answers that no page was held."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-set-gate-admitted "alpha" t)
    ;; Act / Assert
    (should-not (zettel-workspace-webhost-remove "alpha"))))

(ert-deftest zettel-workspace-test-wh-killing-ends-every-view ()
  "Killing the webhost ends every page view."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-kill) #'ignore))
      ;; Act
      (zettel-workspace-webhost-kill))
    ;; Assert
    (should (zerop (hash-table-count zettel-workspace--webhost-views)))))

;;;; ---- Page views: staying live ----

(ert-deftest zettel-workspace-test-wh-a-view-left-in-no-window-is-attached-again ()
  "A window change that left a view in no window attaches it again."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--attached nil)
    ;; Act
    (zettel-workspace--webhost-reattach-pages)
    ;; Assert
    (should (equal (mapcar #'car zettel-workspace-test-wh--attached) (list (zettel-workspace-test-wh--view-xw "alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-view-in-a-window-is-left-where-it-is ()
  "A view that already has a window is not attached again."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--attached nil
          zettel-workspace-test-wh--in-window (list (zettel-workspace-test-wh--view-xw "alpha")))
    ;; Act
    (zettel-workspace--webhost-reattach-pages)
    ;; Assert
    (should-not zettel-workspace-test-wh--attached)))

(ert-deftest zettel-workspace-test-wh-a-view-in-a-deleted-window-is-deleted-before-the-attach ()
  "A view left in a deleted window is deleted, then its page is attached."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((xw (zettel-workspace-test-wh--view-xw "alpha")))
      (setq zettel-workspace-test-wh--attached nil
            zettel-workspace-test-wh--dead-deleted nil
            zettel-workspace-test-wh--in-dead-window (list xw))
      ;; Act
      (zettel-workspace--webhost-reattach-pages)
      ;; Assert
      (should (equal (list zettel-workspace-test-wh--dead-deleted zettel-workspace-test-wh--attached)
                     (list (list (cons xw 0)) (list (cons xw (selected-window)))))))))

(ert-deftest zettel-workspace-test-wh-a-deleted-dead-view-is-logged ()
  "Deleting a dead window's view writes the canonical record naming the page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--in-dead-window (list (zettel-workspace-test-wh--view-xw "alpha")))
    (zettel-workspace-test-wh--with-answer-records
      ;; Act
      (zettel-workspace--webhost-reattach-pages)
      ;; Assert
      (should (cl-find-if (lambda (r) (and (eq (car r) 'log)
                                           (string-match-p "\\`elisp\\.webhost\\.dead-views-deleted id=.* deleted=1\\'" (nth 2 r))))
                          records)))))

(ert-deftest zettel-workspace-test-wh-emacs-stock-webkit-resizer-is-off-the-size-hook ()
  "Emacs's stock auto-adjust never resizes Zettel's pages."
  (require 'xwidget nil t)
  (should-not (memq 'xwidget-webkit-adjust-size-in-frame window-size-change-functions)))

(ert-deftest zettel-workspace-test-wh-a-failed-reattach-is-logged-and-does-not-escape-the-hook ()
  "An attach that signals is recorded at ERROR with its context and never escapes."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--capturing
      (cl-letf (((symbol-function 'zettel-workspace--frontend-attach-hidden)
                 (lambda (_xw _window) (error "xwidget-webkit-attach-hidden: XWIDGET is shown in another window"))))
        ;; Act
        (zettel-workspace--webhost-reattach-pages)
        ;; Assert
        (should (zettel-workspace-test-wh--logged-p 'error "reattach-failed id=id-alpha"))
        (should (zettel-workspace-test-wh--logged-p 'error "shown in another window"))))))

(ert-deftest zettel-workspace-test-wh-one-failed-reattach-leaves-the-other-views-attached ()
  "A view whose attach signals does not stop the next view's attach."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (setq zettel-workspace-test-wh--attached nil)
    (let ((failing (zettel-workspace-test-wh--view-xw "alpha")))
      (zettel-workspace-test-wh--capturing
        (cl-letf (((symbol-function 'zettel-workspace--frontend-attach-hidden)
                   (lambda (xw window)
                     (if (eq xw failing)
                         (error "XWIDGET is shown in another window")
                       (push (cons xw window) zettel-workspace-test-wh--attached)))))
          ;; Act
          (zettel-workspace--webhost-reattach-pages)
          ;; Assert
          (should (equal (mapcar #'car zettel-workspace-test-wh--attached)
                         (list (zettel-workspace-test-wh--view-xw "beta")))))))))

(ert-deftest zettel-workspace-test-wh-window-changes-reattach-the-pages ()
  "Every window change runs the reattach."
  (should (memq #'zettel-workspace--webhost-reattach-pages window-configuration-change-hook)))

;;;; ---- Page views: the slot ----

(defmacro zettel-workspace-test-wh--with-slots (&rest body)
  "Run BODY with a live slot buffer per workspace, recording what each displays.
Each slot carries its workspace and displays through its display spec, as
a real one does, so a web view's kill releases the slots displaying it."
  (declare (indent 0))
  `(let ((slots (make-hash-table :test 'equal))
         (displayed nil))
     (cl-letf (((symbol-function 'zettel-workspace--ws-get)
                (lambda (ws key)
                  (when (eq key :frontend-buffer)
                    (or (gethash ws slots)
                        (puthash ws (with-current-buffer (generate-new-buffer "slot")
                                      (insert "*")
                                      (setq-local zettel-workspace--owning-workspace ws)
                                      (current-buffer))
                                 slots)))))
               ((symbol-function 'zettel-workspace--frontend-slot-display)
                (lambda (buf xw)
                  (with-current-buffer buf
                    (put-text-property (point-min) (1+ (point-min)) 'display (list 'xwidget :xwidget xw)))
                  (push (cons buf xw) displayed)
                  t)))
       (unwind-protect (progn ,@body)
         (maphash (lambda (_ws buf) (kill-buffer buf)) slots)))))

(ert-deftest zettel-workspace-test-wh-a-slot-shows-the-chrome-view-until-its-page-draws ()
  "A page not yet drawn leaves its slot on the chrome view, which paints the shared
background."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Assert
    (should (eq (zettel-workspace-webhost-slot-xwidget "alpha") 'host-xwidget))))

(ert-deftest zettel-workspace-test-wh-a-slot-shows-its-page-once-it-draws ()
  "The page's drawn puts it in its slot."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      ;; Act
      (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
      ;; Assert
      (should (eq (zettel-workspace-webhost-slot-xwidget "alpha") (zettel-workspace-test-wh--view-xw "alpha")))
      (should (eq (cdar displayed) (zettel-workspace-test-wh--view-xw "alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-page-that-never-draws-is-shown-at-its-bound-at-warn ()
  "A page that does not say it drew within its bound takes its slot as it is, at
WARN."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-test-wh--capturing
      (zettel-workspace-test-wh--fire #'zettel-workspace--webhost-first-draw-overdue)
      ;; Assert
      (should (zettel-workspace-webhost-page-ready-p "alpha"))
      (should (zettel-workspace-test-wh--logged-p 'warn "page-draw-overdue")))))

(ert-deftest zettel-workspace-test-wh-a-page-s-draw-cancels-its-bound ()
  "A page that draws in time cancels its first-draw bound."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((timer (car zettel-workspace-test-wh--timers)))
      ;; Act
      (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
      ;; Assert
      (should (memq timer zettel-workspace-test-wh--cancelled)))))

(ert-deftest zettel-workspace-test-wh-a-removed-page-s-slot-goes-back-to-the-chrome-view ()
  "Removing a drawn page puts its slot back on the chrome view."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
      ;; Act
      (zettel-workspace-webhost-remove "alpha")
      ;; Assert
      (should (eq (cdar displayed) 'host-xwidget)))))

;;;; ---- Page views: what a page is told ----

(ert-deftest zettel-workspace-test-wh-a-hello-is-told-its-presence ()
  "A page's hello is answered with whether it is shown."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (should (equal (plist-get (car (zettel-workspace-test-wh--posts "alpha")) :shown) t))))

(ert-deftest zettel-workspace-test-wh-a-hello-hands-the-switch-the-page-missed ()
  "A page shown before it said hello is handed the switch's instant with its
presence."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (cl-letf (((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1700000000123)))
        (zettel-workspace-webhost-note-switch "alpha"))
      (zettel-workspace-webhost-show "alpha")
      ;; Act
      (zettel-workspace-test-wh--hello "alpha")
      ;; Assert
      (should (equal (plist-get (car (zettel-workspace-test-wh--posts "alpha")) :switchStartedAtMs) 1700000000123)))))

(ert-deftest zettel-workspace-test-wh-a-hello-hands-its-instants-once ()
  "The instants a page's first hello carries are forgotten once handed."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--hello "alpha")
    (zettel-workspace-webhost-reload-page "alpha")
    (zettel-workspace-test-wh--hello "alpha")
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (let ((presences (seq-filter (lambda (m) (equal (plist-get m :kind) "presence"))
                                 (zettel-workspace-test-wh--posts "alpha"))))
      (should (plist-get (nth 1 presences) :reloadStartedAtMs))
      (should-not (plist-get (nth 2 presences) :reloadStartedAtMs)))))

(ert-deftest zettel-workspace-test-wh-a-hello-hands-the-page-its-standing-state ()
  "A hello replays the log window, held ingress, quiet state, gate height and
sidebar offset."
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace-persistent-wifi-quiet-p) (lambda () t))
              ((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1000)))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-webhost-set-gate-height 90)
      (zettel-workspace-webhost-set-held-ingress "alpha" [])
      (let ((zettel-workspace--webhost-sidebar-offset 12)
            (zettel-workspace--webhost-log-level '(debug . 2000)))
        (setq zettel-workspace-test-wh--calls nil)
        ;; Act
        (zettel-workspace-test-wh--hello "alpha")
        ;; Assert
        (should (equal (zettel-workspace-test-wh--kinds "alpha")
                       '("presence" "logLevel" "heldIngress" "quiet" "gateDock" "sidebarOffset")))))))

(ert-deftest zettel-workspace-test-wh-a-held-ingress-is-handed-on-hello ()
  "A page's held ingress entries are handed on its hello."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-held-ingress "alpha" (vector (list :key "k")))
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (should (member "heldIngress" (zettel-workspace-test-wh--kinds "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-show-tells-the-page-it-leaves ()
  "A switch tells the page it leaves that it is no longer shown."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-webhost-show "alpha")
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-webhost-show "beta")
    ;; Assert
    (should (equal (zettel-workspace-test-wh--posts "alpha")
                   '((:channel "zettel-workspace-host" :kind "presence" :shown nil))))))

(ert-deftest zettel-workspace-test-wh-a-show-tells-a-listening-page-its-switch ()
  "A page that said hello is told at once that it is shown, with the switch's
instant."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-test-wh--hello "alpha")
      (setq zettel-workspace-test-wh--calls nil)
      (cl-letf (((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1700000000123)))
        (zettel-workspace-webhost-note-switch "alpha"))
      ;; Act
      (zettel-workspace-webhost-show "alpha")
      ;; Assert
      (should (equal (zettel-workspace-test-wh--posts "alpha")
                     '((:channel "zettel-workspace-host" :kind "presence" :shown t :switchStartedAtMs 1700000000123)))))))

(ert-deftest zettel-workspace-test-wh-a-show-no-switch-made-carries-no-instant ()
  "A show the user did not switch to carries no switch instant."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-test-wh--hello "alpha")
      (setq zettel-workspace-test-wh--calls nil)
      ;; Act
      (zettel-workspace-webhost-show "alpha")
      ;; Assert
      (should-not (plist-member (car (zettel-workspace-test-wh--posts "alpha")) :switchStartedAtMs)))))

(ert-deftest zettel-workspace-test-wh-a-switch-is-never-charged-to-another-workspace-s-show ()
  "A switch noted for one workspace rides no other workspace's show."
  (zettel-workspace-test-wh--with-host
    (let ((zettel-workspace--webhost-switch-started nil))
      (zettel-workspace-webhost-ensure-page "beta" 'shown)
      (zettel-workspace-test-wh--hello "beta")
      (setq zettel-workspace-test-wh--calls nil)
      (zettel-workspace-webhost-note-switch "alpha")
      ;; Act
      (zettel-workspace-webhost-show "beta")
      ;; Assert
      (should-not (plist-member (car (zettel-workspace-test-wh--posts "beta")) :switchStartedAtMs)))))

(ert-deftest zettel-workspace-test-wh-a-show-tells-the-chrome-view ()
  "A switch tells the chrome view which workspace is shown."
  (zettel-workspace-test-wh--with-host
    ;; Act
    (zettel-workspace-webhost-show "alpha")
    ;; Assert
    (should (equal (zettel-workspace-test-wh--sent "show")
                   (list (zettel-workspace--webhost-script "show" "id-alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-gate-height-reaches-every-page-and-the-chrome-view ()
  "One height, told to every workspace's page and to the chrome view."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    ;; Act
    (zettel-workspace-webhost-set-gate-height 90)
    ;; Assert
    (dolist (ws '("alpha" "beta"))
      (should (member '(:channel "zettel-workspace-host" :kind "gateDock" :pixels 90)
                      (zettel-workspace-test-wh--posts ws))))
    (should (equal (zettel-workspace-test-wh--sent "setGateHeight")
                   (list (zettel-workspace--webhost-script "setGateHeight" 90))))))

(ert-deftest zettel-workspace-test-wh-a-sidebar-offset-reaches-every-page ()
  "The sidebar's offset is told to every page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    ;; Act
    (zettel-workspace-webhost-set-sidebar-offset 12)
    ;; Assert
    (should (equal (zettel-workspace-test-wh--kinds "alpha") '("sidebarOffset")))
    (should (equal (zettel-workspace-test-wh--kinds "beta") '("sidebarOffset")))))

(ert-deftest zettel-workspace-test-wh-the-same-sidebar-offset-is-told-once ()
  "An offset already told is not told again."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-set-sidebar-offset 12)
    ;; Act
    (zettel-workspace-webhost-set-sidebar-offset 12)
    ;; Assert
    (should (= 1 (length (zettel-workspace-test-wh--posts "alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-held-ingress-reaches-its-page ()
  "Held ingress entries are told to their workspace's page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-webhost-set-held-ingress "alpha" [])
    ;; Assert
    (should (equal (zettel-workspace-test-wh--kinds "alpha") '("heldIngress")))))

(ert-deftest zettel-workspace-test-wh-dismissing-overlays-asks-the-page ()
  "Dismissing a workspace's overlays asks its page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-webhost-dismiss-overlays "alpha")
    ;; Assert
    (should (equal (zettel-workspace-test-wh--kinds "alpha") '("dismissOverlays")))))

(ert-deftest zettel-workspace-test-wh-an-editor-notice-reaches-its-page ()
  "A composer notice is handed to its workspace's page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-webhost-show-editor-notice "alpha" "send: no daemon")
    ;; Assert
    (should (equal (zettel-workspace-test-wh--posts "alpha")
                   '((:channel "zettel-workspace-host" :kind "editorNotice" :text "send: no daemon"))))))

(ert-deftest zettel-workspace-test-wh-focus-moves-and-the-quiet-state-reach-every-page ()
  "A focus move, a composer use and the quiet state are told to every page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-focus-moved) #'ignore)
              ((symbol-function 'zettel-workspace-sidebar-view-set-quiet) #'ignore))
      ;; Act
      (zettel-workspace-webhost-focus-moved)
      (zettel-workspace-webhost-composer-used)
      (zettel-workspace-webhost-set-quiet t))
    ;; Assert
    (should (equal (mapcar (lambda (m) (or (plist-get m :cause) (plist-get m :quiet)))
                           (zettel-workspace-test-wh--posts "alpha"))
                   '("window" "composer" t)))))

(ert-deftest zettel-workspace-test-wh-a-log-window-reaches-every-page ()
  "A log level window is told to every page."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-set-log-level) #'ignore))
      ;; Act
      (zettel-workspace-webhost-set-log-level 'debug 2000))
    ;; Assert
    (should (equal (zettel-workspace-test-wh--posts "alpha")
                   '((:channel "zettel-workspace-host" :kind "logLevel" :level "debug" :untilMs 2000))))))

(ert-deftest zettel-workspace-test-wh-a-post-to-a-dead-view-is-skipped ()
  "A message for a view whose buffer died is not sent."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((zettel-workspace--webhost-killing t))
      (kill-buffer (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))))
    ;; Act / Assert
    (should-not (zettel-workspace-webhost-dismiss-overlays "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-post-queues-until-the-page-connects ()
  "A message is posted through a script that queues it on the page until it
connects."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act
    (zettel-workspace-webhost-dismiss-overlays "alpha")
    ;; Assert
    (let ((script (caar zettel-workspace-test-wh--calls)))
      (should (string-search "var h=window.zettelPage;" script))
      (should (string-search "window.__zettelPagePending" script)))))

;;;; ---- Page views: what a page says ----

(ert-deftest zettel-workspace-test-wh-a-page-s-selection-and-highlight-are-mirrored ()
  "The selection and held highlight a page pushes are what Emacs answers for its
slot."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
      ;; Act
      (zettel-workspace-test-wh--message "alpha" "selection" :text "abc" :focused t)
      (zettel-workspace-test-wh--message "alpha" "responseHighlight" :words "entropy")
      ;; Assert
      (should (equal (zettel-workspace-webhost-selection "alpha") '(:text "abc" :focused t :held "entropy"))))))

(ert-deftest zettel-workspace-test-wh-a-slot-on-the-chrome-view-answers-its-selection ()
  "A slot still on the chrome view answers what the chrome view holds selected."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (let ((last-input-event (list 'xwidget-event 'script-message 'host-xwidget
                                    "{\"channel\":\"zettel-workspace-host\",\"kind\":\"selection\",\"text\":\"gate\",\"focused\":true}")))
        ;; Act
        (zettel-workspace--webhost-callback 'host-xwidget 'script-message))
      ;; Assert
      (should (equal (zettel-workspace-webhost-selection "alpha") '(:text "gate" :focused t :held nil))))))

(ert-deftest zettel-workspace-test-wh-no-slot-answers-no-selection ()
  "A workspace with no slot standing has no selection to answer."
  (zettel-workspace-test-wh--with-host
    ;; Act / Assert
    (should-not (zettel-workspace-webhost-selection "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-hello-forgets-the-facts-of-the-last-document ()
  "A page that loads again says hello, and the facts of its last document are
forgotten."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--message "alpha" "selection" :text "abc" :focused t)
    (zettel-workspace-test-wh--message "alpha" "editing" :editing t)
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (let ((view (zettel-workspace-test-wh--view "alpha")))
      (should (equal (zettel-workspace-webhost-view-selection-text view) ""))
      (should-not (zettel-workspace-webhost-view-editing view)))))

(ert-deftest zettel-workspace-test-wh-a-message-of-an-unknown-kind-is-recorded-at-info ()
  "A page from another build may say what this one cannot read: recorded at INFO."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--capturing
      ;; Act
      (zettel-workspace-test-wh--message "alpha" "teleport")
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'info "page-message-unknown")))))

(ert-deftest zettel-workspace-test-wh-an-unreadable-message-is-an-error ()
  "A message that is not JSON is recorded at ERROR."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((xw (zettel-workspace-test-wh--view-xw "alpha")))
      (zettel-workspace-test-wh--capturing
        (let ((last-input-event (list 'xwidget-event 'script-message xw "{nope")))
          ;; Act
          (zettel-workspace--webhost-page-callback xw 'script-message))
        ;; Assert
        (should (zettel-workspace-test-wh--logged-p 'error "script-message-unreadable view=id-alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-message-off-the-channel-is-a-warning ()
  "A message on no channel of ours is recorded at WARN."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((xw (zettel-workspace-test-wh--view-xw "alpha")))
      (zettel-workspace-test-wh--capturing
        (let ((last-input-event (list 'xwidget-event 'script-message xw "{\"channel\":\"vite\",\"kind\":\"hello\"}")))
          ;; Act
          (zettel-workspace--webhost-page-callback xw 'script-message))
        ;; Assert
        (should (zettel-workspace-test-wh--logged-p 'warn "script-message-off-channel view=id-alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-message-from-an-ended-view-is-its-last-word-at-info ()
  "A view this module ended may still deliver a message: recorded at INFO, nothing
applied."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--capturing
      (let ((last-input-event (list 'xwidget-event 'script-message 'xw-gone "{}")))
        ;; Act
        (zettel-workspace--webhost-page-callback 'xw-gone 'script-message))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'info "page-message-from-ended-view")))))

(ert-deftest zettel-workspace-test-wh-the-chrome-view-s-press-reaches-every-page ()
  "A press on the chrome view is told to every page as the webhost's."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (let ((last-input-event (list 'xwidget-event 'script-message 'host-xwidget
                                  "{\"channel\":\"zettel-workspace-host\",\"kind\":\"pressed\"}")))
      ;; Act
      (zettel-workspace--webhost-callback 'host-xwidget 'script-message))
    ;; Assert
    (should (equal (zettel-workspace-test-wh--kinds "alpha") '("webhostPressed")))))

(ert-deftest zettel-workspace-test-wh-a-chrome-message-off-the-channel-is-a-warning ()
  "A chrome view message on no channel of ours is recorded at WARN, and applied
nowhere."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--capturing
      (let ((last-input-event (list 'xwidget-event 'script-message 'host-xwidget "{\"kind\":\"pressed\"}")))
        ;; Act
        (zettel-workspace--webhost-callback 'host-xwidget 'script-message))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'warn "script-message-off-channel view=chrome"))
      (should-not (zettel-workspace-test-wh--posts "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-script-message-that-is-no-string-is-an-error ()
  "A script message whose body is no string is recorded at ERROR."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--capturing
      ;; Act
      (should-not (zettel-workspace--webhost-script-message 42 "chrome"))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'error "script-message-unreadable view=chrome")))))

(ert-deftest zettel-workspace-test-wh-an-unreadable-chrome-message-is-an-error ()
  "A chrome view message that is not JSON is recorded at ERROR."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--capturing
      (let ((last-input-event (list 'xwidget-event 'script-message 'host-xwidget "{nope")))
        ;; Act
        (zettel-workspace--webhost-callback 'host-xwidget 'script-message))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'error "script-message-unreadable view=chrome")))))

;;;; ---- Page views: their loads and processes ----

(defun zettel-workspace-test-wh--page-load (ws status &optional uri)
  "Deliver WS's page view's `load-changed' at STATUS, its view showing URI."
  (let* ((xw (zettel-workspace-test-wh--view-xw ws))
         (last-input-event (list 'xwidget-event 'load-changed xw status)))
    (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-uri)
               (lambda (_xw) (or uri (concat "http://ws-" ws ".localhost:1/")))))
      (zettel-workspace--webhost-page-callback xw 'load-changed))))

(ert-deftest zettel-workspace-test-wh-a-committed-load-reports-the-view-s-process ()
  "A page view's first process is restated held, naming its pid."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setf (alist-get (zettel-workspace-test-wh--view-xw "alpha") zettel-workspace-test-wh--pids) 4242)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace-test-wh--page-load "alpha" "load-committed")
    ;; Assert
    (should (equal zettel-workspace-test-wh--page-states
                   '(("alpha" (:arm :held :value :shown :pid 4242)))))))

(ert-deftest zettel-workspace-test-wh-the-same-process-is-reported-once ()
  "A load on the process already reported restates nothing."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setf (alist-get (zettel-workspace-test-wh--view-xw "alpha") zettel-workspace-test-wh--pids) 4242)
    (zettel-workspace-test-wh--page-load "alpha" "load-committed")
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace-test-wh--page-load "alpha" "load-committed")
    ;; Assert
    (should-not zettel-workspace-test-wh--page-states)))

(ert-deftest zettel-workspace-test-wh-a-view-with-no-process-yet-reports-nothing ()
  "A view whose process is not yet known restates nothing."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace-test-wh--page-load "alpha" "load-committed")
    ;; Assert
    (should-not zettel-workspace-test-wh--page-states)))

(ert-deftest zettel-workspace-test-wh-the-pid-is-answered-for-the-page-s-workspace ()
  "The page's pid is what the page report reads."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setf (alist-get (zettel-workspace-test-wh--view-xw "alpha") zettel-workspace-test-wh--pids) 4242)
    ;; Act
    (zettel-workspace-test-wh--page-load "alpha" "load-committed")
    ;; Assert
    (should (eql (zettel-workspace-webhost-page-pid "alpha") 4242))))

(ert-deftest zettel-workspace-test-wh-a-page-view-that-strays-is-taken-back-at-error ()
  "A page view that commits another origin is navigated back to its page, at ERROR."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--capturing
      ;; Act
      (zettel-workspace-test-wh--page-load "alpha" "load-committed" "https://example.com/")
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'error "page-navigated-away"))
      (should (equal zettel-workspace-test-wh--navigated
                     (list (cons (zettel-workspace-test-wh--view-xw "alpha") "http://ws-alpha.localhost:1/")))))))

(ert-deftest zettel-workspace-test-wh-a-finished-page-load-reads-its-boot ()
  "A page view's finished load asks the page whether it started."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--calls nil)
    ;; Act
    (zettel-workspace-test-wh--page-load "alpha" "load-finished")
    ;; Assert
    (should (equal (cadr (car zettel-workspace-test-wh--calls)) 'zettel-workspace--webhost-on-page-boot))
    (should (string-search "window.zettelPage" (caar zettel-workspace-test-wh--calls)))))

(ert-deftest zettel-workspace-test-wh-page-buffers-name-each-view-by-workspace ()
  "Every page view standing is listed under its workspace's name."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act / Assert
    (should (equal (mapcar #'car (zettel-workspace-webhost-page-buffers)) '("alpha")))))

;;;; ---- Page views: a webapp reload ----

(defun zettel-workspace-test-wh--reload ()
  "Run a webapp reload as its turn of the command loop would."
  (cl-letf (((symbol-function 'zettel-workspace-sidebar-view-navigate) #'ignore))
    (zettel-workspace--webhost-reload-now)))

(ert-deftest zettel-workspace-test-wh-a-reload-loads-the-shown-page-again-in-its-view ()
  "A webapp reload navigates the shown page's own view, handing it the reload's
start."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (zettel-workspace-test-wh--reload)
    ;; Assert
    (should (memq (zettel-workspace-test-wh--view-xw "alpha") (mapcar #'car zettel-workspace-test-wh--navigated)))
    (should (zettel-workspace-webhost-view-pending-reload (zettel-workspace-test-wh--view "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-reload-defers-every-page-not-shown ()
  "A webapp reload ends every page view not shown, keeping the page held and
deferred."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-webhost-show "alpha")
    ;; Act
    (zettel-workspace-test-wh--reload)
    ;; Assert
    (should-not (zettel-workspace-test-wh--view "beta"))
    (should (zettel-workspace-webhost-has-page-p "beta"))
    (should (zettel-workspace-webhost-page-deferred-p "beta"))))

(ert-deftest zettel-workspace-test-wh-a-reload-restates-each-deferred-page-not-held ()
  "A page a reload deferred is restated not held."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace-test-wh--reload)
    ;; Assert
    (should (equal zettel-workspace-test-wh--page-states '(("beta" (:arm :not-held :value nil)))))))

(ert-deftest zettel-workspace-test-wh-a-reload-loads-a-mid-adopt-page-at-once ()
  "A page whose workspace waits on an adopt is reloaded in its view, never
deferred."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (cl-letf (((symbol-function 'zettel-workspace-host-adopting-p) (lambda (ws) (equal ws "beta"))))
      ;; Act
      (zettel-workspace-test-wh--reload))
    ;; Assert
    (should (zettel-workspace-test-wh--view "beta"))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))))

;;;; ---- Page views: a page something waits on is never deferred ----

(defmacro zettel-workspace-test-wh--with-open-waits (waiting &rest body)
  "Run BODY with the host, and an open waiting on each page of WAITING."
  (declare (indent 1))
  `(zettel-workspace-test-wh--with-host
     (let ((zettel-workspace-open-tabs--page-waits (make-hash-table :test 'equal)))
       (dolist (ws ,waiting)
         (puthash (concat "id-" ws) 'request zettel-workspace-open-tabs--page-waits))
       ,@body)))

(ert-deftest zettel-workspace-test-wh-a-reload-loads-a-page-an-open-waits-on ()
  "A page whose open waits on it is reloaded in its view, never deferred."
  (zettel-workspace-test-wh--with-open-waits '("beta")
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    ;; Act
    (zettel-workspace-test-wh--reload)
    ;; Assert
    (should (memq (zettel-workspace-test-wh--view-xw "beta") (mapcar #'car zettel-workspace-test-wh--navigated)))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))))

(ert-deftest zettel-workspace-test-wh-a-reload-hands-over-a-deferred-page-an-open-waits-on ()
  "A deferred page whose open waits on it is loaded by the next reload."
  (zettel-workspace-test-wh--with-open-waits '("beta")
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace--webhost-defer-page "id-beta")
    ;; Act
    (zettel-workspace-test-wh--reload)
    ;; Assert
    (should (zettel-workspace-test-wh--view "beta"))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))))

(ert-deftest zettel-workspace-test-wh-a-reload-hands-over-a-deferred-page-an-adopt-waits-on ()
  "A deferred page whose workspace waits on an adopt is loaded by the next reload."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace--webhost-defer-page "id-beta")
    (cl-letf (((symbol-function 'zettel-workspace-host-adopting-p) (lambda (ws) (equal ws "beta"))))
      ;; Act
      (zettel-workspace-test-wh--reload))
    ;; Assert
    (should (zettel-workspace-test-wh--view "beta"))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))))

(ert-deftest zettel-workspace-test-wh-a-reload-defers-an-open-page-not-shown ()
  "A page whose open was answered, and which is not shown, is deferred."
  (zettel-workspace-test-wh--with-open-waits nil
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (let ((zettel-workspace-open-tabs--state (make-hash-table :test 'equal)))
      (puthash "id-beta" 'open zettel-workspace-open-tabs--state)
      ;; Act
      (zettel-workspace-test-wh--reload))
    ;; Assert
    (should-not (zettel-workspace-test-wh--view "beta"))
    (should (zettel-workspace-webhost-page-deferred-p "beta"))))

(defun zettel-workspace-test-wh--ask-page (ws hidden)
  "Run the open's page step for WS, HIDDEN or not, over its standing slot."
  (cl-letf (((symbol-function 'zettel-workspace--ensure-input-buffer) #'ignore)
            ((symbol-function 'zettel-workspace--frontend-precreate-webview) #'ignore))
    (zettel-workspace-open-tabs--page ws hidden)))

(ert-deftest zettel-workspace-test-wh-an-open-of-a-deferred-page-loads-it ()
  "An open asked for a page a reload deferred loads it, and waits on it."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-test-wh--reload)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (let ((page (zettel-workspace-test-wh--ask-page "beta" nil)))
      ;; Assert
      (should (equal page '(:arm :loading)))
      (should (zettel-workspace-test-wh--view "beta"))
      (should-not (zettel-workspace-webhost-page-deferred-p "beta"))
      (should (equal zettel-workspace-test-wh--page-states '(("beta" (:arm :held :value :slot))))))))

(ert-deftest zettel-workspace-test-wh-a-hidden-open-leaves-a-deferred-page-deferred ()
  "A hidden workspace's open waits on no page, so its deferred page stays."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-test-wh--reload)
    ;; Act
    (zettel-workspace-test-wh--ask-page "beta" t)
    ;; Assert
    (should (zettel-workspace-webhost-page-deferred-p "beta"))))

;;;; ---- Page views: pages the build before per-page views held ----

(defun zettel-workspace-test-wh--hold-viewless (ws why)
  "Hold WS's page for WHY with no view, as the build before per-page views held it."
  (puthash (concat "id-" ws) (list :url (format "http://ws-%s.localhost:1/" ws) :why why)
           zettel-workspace--webhost-pages))

(ert-deftest zettel-workspace-test-wh-migrating-defers-a-page-held-with-no-view ()
  "A page held with no view is deferred, still held, and restated not held.
2026-12-15 11:00: a page the build before per-page views held was restated
held with no page view standing (daemon.pageheld.views cause=emacs_only)."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-test-wh--hold-viewless "alpha" 'shown)
    ;; Act
    (zettel-workspace--webhost-migrate-viewless-pages)
    ;; Assert
    (should (zettel-workspace-webhost-has-page-p "alpha"))
    (should (zettel-workspace-webhost-page-deferred-p "alpha"))
    (should (equal zettel-workspace-test-wh--page-states '(("alpha" (:arm :not-held :value nil)))))))

(ert-deftest zettel-workspace-test-wh-migrating-leaves-a-page-with-a-view-alone ()
  "A page whose view stands is neither deferred nor restated."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace--webhost-migrate-viewless-pages)
    ;; Assert
    (should (zettel-workspace-test-wh--view "alpha"))
    (should-not (zettel-workspace-webhost-page-deferred-p "alpha"))
    (should-not zettel-workspace-test-wh--page-states)))

(ert-deftest zettel-workspace-test-wh-migrating-leaves-a-deferred-page-alone ()
  "A page already deferred is not deferred again, nor restated."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (zettel-workspace--webhost-defer-page "id-alpha")
    (setq zettel-workspace-test-wh--page-states nil)
    (zettel-workspace-test-wh--capturing
      ;; Act
      (zettel-workspace--webhost-migrate-viewless-pages)
      ;; Assert
      (should-not (zettel-workspace-test-wh--logged-p 'info "page-deferred")))
    (should (zettel-workspace-webhost-page-deferred-p "alpha"))
    (should-not zettel-workspace-test-wh--page-states)))

(ert-deftest zettel-workspace-test-wh-a-reload-loads-the-shown-page-it-finds-deferred ()
  "A shown page a reload finds deferred boots in a view of its own, no longer
deferred."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-test-wh--hold-viewless "alpha" 'shown)
    (setq zettel-workspace--webhost-shown "id-alpha")
    (zettel-workspace--webhost-migrate-viewless-pages)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace--webhost-reload-pages 1700000000500)
    ;; Assert
    (should (zettel-workspace-test-wh--view "alpha"))
    (should-not (zettel-workspace-webhost-page-deferred-p "alpha"))
    (should (equal zettel-workspace-test-wh--page-states '(("alpha" (:arm :held :value :shown)))))))

(ert-deftest zettel-workspace-test-wh-a-reload-of-a-shown-page-held-with-no-view-is-an-error ()
  "A shown page held, not deferred, with no view breaks the invariant: ERROR,
signalled."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-test-wh--hold-viewless "alpha" 'shown)
    (setq zettel-workspace--webhost-shown "id-alpha")
    (zettel-workspace-test-wh--capturing
      ;; Act
      (should-error (zettel-workspace--webhost-reload-pages 1700000000500))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'error "held-without-view id=id-alpha")))
    (should-not (zettel-workspace-test-wh--view "alpha"))))

(ert-deftest zettel-workspace-test-wh-a-page-s-current-view-is-its-replacement-while-one-loads ()
  "A page being replaced answers its replacement, not the view it replaces."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (puthash "id-alpha" 'the-replacement zettel-workspace--webhost-incoming)
    ;; Act / Assert
    (should (eq (zettel-workspace--webhost-current-view "id-alpha") 'the-replacement))))

(ert-deftest zettel-workspace-test-wh-a-page-s-current-view-is-its-view-with-no-replacement ()
  "A page with no replacement answers its own view."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    ;; Act / Assert
    (should (eq (zettel-workspace--webhost-current-view "id-alpha") (zettel-workspace-test-wh--view "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-deferred-page-has-no-current-view ()
  "A deferred page answers no view."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (zettel-workspace--webhost-defer-page "id-alpha")
    ;; Act / Assert
    (should-not (zettel-workspace--webhost-current-view "id-alpha"))))

(ert-deftest zettel-workspace-test-wh-a-held-page-s-view-is-its-replacement-while-one-loads ()
  "A page being replaced answers its replacement, not the view it replaces."
  (zettel-workspace-test-wh--with-host
    ;; Arrange
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (puthash "id-alpha" 'the-replacement zettel-workspace--webhost-incoming)
    ;; Act / Assert
    (should (eq (zettel-workspace--webhost-held-view "id-alpha") 'the-replacement))))

(ert-deftest zettel-workspace-test-wh-a-reload-reports-every-page-unloading-before-it-navigates ()
  "The daemon is told each page is unloading before any view navigates."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (let (order)
      (cl-letf (((symbol-function 'zettel-workspace-host-report-page-unloading)
                 (lambda (ws on-reported _not) (push (list 'reported ws) order) (funcall on-reported)))
                ((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                 (lambda (xw _uri) (push (list 'navigated xw) order))))
        ;; Act
        (zettel-workspace-test-wh--reload))
      ;; Assert
      (should (equal (car (last order)) '(reported "alpha"))))))

(ert-deftest zettel-workspace-test-wh-a-reload-navigates-only-once-every-report-answered ()
  "No view navigates while a page's unloading report is unanswered."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (cl-letf (((symbol-function 'zettel-workspace-host-report-page-unloading) #'ignore))
      ;; Act
      (zettel-workspace-test-wh--reload))
    ;; Assert
    (should-not zettel-workspace-test-wh--navigated)))

(ert-deftest zettel-workspace-test-wh-a-page-whose-report-did-not-land-is-recorded-and-the-reload-goes-on ()
  "A report that did not land is recorded, and the reload navigates anyway."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-webhost-show "alpha")
    (cl-letf (((symbol-function 'zettel-workspace-host-report-page-unloading)
               (lambda (_ws _on-reported on-not-reported) (funcall on-not-reported))))
      ;; Act
      (zettel-workspace-test-wh--reload))
    ;; Assert
    (should zettel-workspace-test-wh--navigated)))

(ert-deftest zettel-workspace-test-wh-a-reload-navigates-the-chrome-view-onto-the-link-s-daemon ()
  "A reload loads the chrome view on the daemon the link names now."
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
    (let (loaded)
      (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                 (lambda (_xw uri) (push uri loaded))))
        (setq zettel-workspace-test-wh--successor (zettel-workspace-test-wh--conn "127.0.0.1:2"))
        ;; Act
        (zettel-workspace-test-wh--reload))
      ;; Assert
      (should (string-prefix-p "http://host.localhost:2/?host=1&reload=" (car loaded))))))

(ert-deftest zettel-workspace-test-wh-a-reload-with-no-link-leaves-the-chrome-view-at-warn ()
  "With no link standing the chrome view is not navigated, at WARN."
  (zettel-workspace-test-wh--with-host
    (setq zettel-workspace-test-wh--primary nil)
    (zettel-workspace-test-wh--capturing
      ;; Act
      (zettel-workspace-test-wh--reload)
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'warn "reload-skipped reason=no-link")))))

(ert-deftest zettel-workspace-test-wh-a-deferred-page-loads-when-it-is-shown ()
  "A page a reload deferred gets a view again when it is shown, and is restated
held."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-test-wh--reload)
    (setq zettel-workspace-test-wh--page-states nil)
    ;; Act
    (zettel-workspace-webhost-show "beta")
    ;; Assert
    (should (zettel-workspace-test-wh--view "beta"))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))
    (should (equal zettel-workspace-test-wh--page-states '(("beta" (:arm :held :value :slot)))))))

(ert-deftest zettel-workspace-test-wh-an-ensure-of-a-deferred-page-loads-it ()
  "Ensuring a deferred page makes its view again."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    (zettel-workspace-test-wh--reload)
    ;; Act
    (zettel-workspace-webhost-ensure-page "beta" 'slot)
    ;; Assert
    (should (zettel-workspace-test-wh--view "beta"))
    (should-not (zettel-workspace-webhost-page-deferred-p "beta"))))

;;;; ---- A view is forgotten only once its buffer is dead ----

(ert-deftest zettel-workspace-test-wh-a-dropped-view-is-forgotten-once-its-buffer-is-dead ()
  "Dropping a page's view kills its buffer and then forgets it."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (let ((buf (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha"))))
      ;; Act
      (zettel-workspace--webhost-drop-views "id-alpha" "removed")
      ;; Assert
      (should-not (buffer-live-p buf))
      (should-not (zettel-workspace-test-wh--view "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-view-whose-kill-fails-is-kept-and-recorded ()
  "A view whose buffer outlives its kill is recorded at ERROR, signalled, and still
held."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (zettel-workspace-test-wh--capturing
      (cl-letf (((symbol-function 'zettel-workspace--frontend-kill-webview) (lambda (_buf) nil)))
        ;; Act
        (should-error (zettel-workspace--webhost-drop-views "id-alpha" "removed")))
      ;; Assert
      (should (zettel-workspace-test-wh--logged-p 'error "page-view-kill-failed id=id-alpha why=removed"))
      (should (zettel-workspace-test-wh--view "alpha")))))

(ert-deftest zettel-workspace-test-wh-a-load-kills-every-page-buffer-no-view-holds ()
  "Loading kills a page buffer no view table holds, recorded, and leaves held ones
and other buffers alone."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'slot)
    (let ((held (zettel-workspace-webhost-view-buffer (zettel-workspace-test-wh--view "alpha")))
          (stray (get-buffer-create (zettel-workspace--webhost-page-buffer-name "stray")))
          (other (get-buffer-create " *not-a-page*")))
      (unwind-protect
          (zettel-workspace-test-wh--capturing
            ;; Act
            (should (= (zettel-workspace--webhost-kill-untracked-buffers) 1))
            ;; Assert
            (should-not (buffer-live-p stray))
            (should (buffer-live-p held))
            (should (buffer-live-p other))
            (should (zettel-workspace-test-wh--logged-p 'info "untracked-view-buffer-killed buffer= *agent-page-stray* kind=page")))
        (kill-buffer other)))))

;;;; ---- A killed page view's slot is pointed again at once ----

(ert-deftest zettel-workspace-test-wh-a-killed-page-views-slot-takes-the-chrome-view ()
  "Dropping a drawn page's view points its slot at the chrome view in the same
command."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (zettel-workspace-webhost-ensure-page "alpha" 'shown)
      (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
      ;; Act
      (zettel-workspace--webhost-drop-views "id-alpha" "removed")
      ;; Assert
      (should (eq (cdar displayed) 'host-xwidget)))))

(ert-deftest zettel-workspace-test-wh-a-swept-page-buffers-slot-is-pointed-again ()
  "The load's sweep points the slot displaying a killed page buffer at the chrome
view."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (zettel-workspace-webhost-ensure-page "alpha" 'slot)
      (zettel-workspace--webhost-drop-views "id-alpha" "removed")
      (let ((stray (get-buffer-create (zettel-workspace--webhost-page-buffer-name "id-alpha"))))
        (zettel-workspace--frontend-slot-display (zettel-workspace--ws-get "alpha" :frontend-buffer)
                                           (zettel-workspace-test-wh--xw stray)))
      ;; Act
      (zettel-workspace--webhost-kill-untracked-buffers)
      ;; Assert
      (should (eq (cdar displayed) 'host-xwidget)))))

(ert-deftest zettel-workspace-test-wh-a-load-kills-every-chrome-view-the-host-does-not-hold ()
  "Loading kills a chrome view buffer other than the held host, recorded, and
leaves the held one alone."
  (zettel-workspace-test-wh--with-host
    (let* ((held (get-buffer-create zettel-workspace-webhost-buffer-name))
           (stray (get-buffer-create (concat zettel-workspace-webhost-buffer-name "-123")))
           (zettel-workspace--webhost-buffer held))
      (unwind-protect
          (zettel-workspace-test-wh--capturing
            ;; Act
            (should (= (zettel-workspace--webhost-kill-untracked-buffers) 1))
            ;; Assert
            (should-not (buffer-live-p stray))
            (should (buffer-live-p held))
            (should (zettel-workspace-test-wh--logged-p 'info (format "untracked-view-buffer-killed buffer=%s-123 kind=chrome"
                                                                  zettel-workspace-webhost-buffer-name))))
        (let ((zettel-workspace--webhost-killing t))
          (mapc #'kill-buffer (seq-filter #'buffer-live-p (list held stray))))))))

;;;; ---- A slot is never left displaying nothing ----

(ert-deftest zettel-workspace-test-wh-showing-a-pageless-workspace-points-its-blank-slot-at-the-chrome-view ()
  "A show points a slot displaying nothing at the chrome view, even for the page
already shown."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (let ((slot (zettel-workspace--ws-get "alpha" :frontend-buffer)))
        (setq zettel-workspace--webhost-shown "id-alpha")
        (with-current-buffer slot (put-text-property 1 2 'display ""))
        ;; Act
        (zettel-workspace-webhost-show "alpha")
        ;; Assert
        (should (equal (get-text-property 1 'display slot) '(xwidget :xwidget host-xwidget)))))))

(ert-deftest zettel-workspace-test-wh-a-slots-successor-is-never-the-dying-xwidget ()
  "A drawn page's slot falls to the chrome view once the page's xwidget dies."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (zettel-workspace-test-wh--message "alpha" "drawn" :what "page")
    ;; Act
    (let ((dying (zettel-workspace-test-wh--view-xw "alpha")))
      ;; Assert
      (should (eq (zettel-workspace-webhost-slot-successor "alpha" dying) 'host-xwidget))
      (should (eq (zettel-workspace-webhost-slot-successor "alpha" 'host-xwidget) dying)))))

(ert-deftest zettel-workspace-test-wh-a-dying-chrome-view-leaves-a-pageless-slot-nothing-and-creates-nothing ()
  "The chrome view dying under a pageless workspace answers nothing, and raises no
new host."
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace-webhost-ensure) (lambda () (error "No host is created"))))
      ;; Act and Assert
      (should-not (zettel-workspace-webhost-slot-successor "alpha" 'host-xwidget)))))

(ert-deftest zettel-workspace-test-wh-a-load-points-every-blank-slot-again ()
  "Loading points a standing slot that displays nothing at the chrome view,
recorded."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-test-wh--with-slots
      (let ((slot (zettel-workspace--ws-get "alpha" :frontend-buffer)))
        (with-current-buffer slot (put-text-property 1 2 'display ""))
        (zettel-workspace-test-wh--capturing
          ;; Act
          (should (= (zettel-workspace--webhost-point-every-slot) 1))
          ;; Assert
          (should (equal (get-text-property 1 'display slot) '(xwidget :xwidget host-xwidget)))
          (should (zettel-workspace-test-wh--logged-p 'info "slot-repointed ws=alpha")))))))

(ert-deftest zettel-workspace-test-wh-a-page-buffer-names-its-id-past-a-unique-suffix ()
  "A page buffer's id is read from its name, a uniquifying suffix included."
  (let ((plain (get-buffer-create (zettel-workspace--webhost-page-buffer-name "abc")))
        (suffixed (get-buffer-create (concat (zettel-workspace--webhost-page-buffer-name "def") "-123"))))
    (unwind-protect
        (progn
          ;; Act / Assert
          (should (equal (zettel-workspace--webhost-page-buffer-id plain) "abc"))
          (should (equal (zettel-workspace--webhost-page-buffer-id suffixed) "def")))
      (mapc #'kill-buffer (list plain suffixed)))))

(ert-deftest zettel-workspace-test-wh-a-buffer-that-is-no-page-has-no-page-id ()
  "Asking a buffer that is not a page view for its id signals."
  (let ((buf (get-buffer-create " *not-a-page*")))
    (unwind-protect
        ;; Act / Assert
        (should-error (zettel-workspace--webhost-page-buffer-id buf))
      (kill-buffer buf))))

;;;; ---- The chrome view's replay ----

(ert-deftest zettel-workspace-test-wh-a-chrome-load-replays-its-state ()
  "The chrome view's commit replays the gates' height, the admitted gates, holds,
shown workspace, log window and quiet."
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace-persistent-wifi-quiet-p) (lambda () t))
              ((symbol-function 'zettel-workspace--now-unix-ms) (lambda () 1000)))
      (setq zettel-workspace--webhost-url "http://host.localhost:1/?host=1")
      (setq zettel-workspace--webhost-gate-height 90)
      (puthash "id-alpha" t zettel-workspace--webhost-gates-admitted)
      (puthash "id-beta" "/tmp/beta" zettel-workspace--webhost-held-back)
      (let ((zettel-workspace--webhost-shown "id-beta")
            (zettel-workspace--webhost-log-level '(debug . 2000)))
        ;; Act
        (zettel-workspace-test-wh--load "load-committed")
        ;; Assert
        (should (equal (mapcar (lambda (call) (car (split-string (cadr (split-string (car call) "h\\.")) "(")))
                               (reverse zettel-workspace-test-wh--calls))
                       '("setGateHeight" "setGateAdmitted" "holdBack" "show" "setLogLevel" "setQuiet")))))))

(ert-deftest zettel-workspace-test-wh-ensuring-a-held-back-page-releases-its-hold ()
  "A held-back page that is loaded tells the chrome view to drop its load button."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-hold-back "alpha")
    ;; Act
    (zettel-workspace-webhost-ensure-page "alpha" 'load-requested)
    ;; Assert
    (should (equal (zettel-workspace-test-wh--sent "endHoldBack")
                   (list (zettel-workspace--webhost-script "endHoldBack" "id-alpha"))))))

;;;; ---- Downtime across a daemon change ----

(ert-deftest zettel-workspace-test-wh-an-ensure-hands-the-walk-s-downtime-to-the-new-page ()
  "A page loaded by a walk carrying a downtime start hands it on the page's hello."
  (zettel-workspace-test-wh--with-host
    (cl-letf (((symbol-function 'zettel-workspace-host-take-downtime) (lambda (_ws) 1700000000400)))
      (zettel-workspace-webhost-ensure-page "alpha" 'shown))
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (should (equal (plist-get (car (zettel-workspace-test-wh--posts "alpha")) :downtimeStartedAtMs) 1700000000400))))

(ert-deftest zettel-workspace-test-wh-a-reload-hands-the-walk-s-downtime-to-the-reloaded-page ()
  "A page reloaded in place by a walk carrying a downtime start hands it on the
page's hello."
  (zettel-workspace-test-wh--with-host
    (zettel-workspace-webhost-ensure-page "alpha" 'shown)
    (cl-letf (((symbol-function 'zettel-workspace-host-take-downtime) (lambda (_ws) 1700000000400)))
      (zettel-workspace-webhost-reload-page "alpha"))
    ;; Act
    (zettel-workspace-test-wh--hello "alpha")
    ;; Assert
    (should (equal (plist-get (car (zettel-workspace-test-wh--posts "alpha")) :downtimeStartedAtMs) 1700000000400))))


;;; test-webhost.el ends here
