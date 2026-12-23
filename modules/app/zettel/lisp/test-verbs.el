;;; test-verbs.el --- ERT tests for Zettel verbs.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   ZETTEL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-verbs.el -f ert-run-tests-batch-and-exit
;;
;; Every rpc is stubbed with a function that RECORDS its request and invokes
;; the caller's callback SYNCHRONOUSLY, so each of the three answer shapes --
;; a success arm, a daemon-authored error arm, and a transport failure -- is
;; exercised deterministically with no process and no daemon anywhere.
;;
;; The tab teardown (`zettel-workspace--kill-one-workspace') is recorded rather
;; than run: it is workspace.el's persp-mode boundary, and what these tests
;; assert is WHETHER a verb tore the tab down, not what teardown does.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                           (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixtures ----

(defvar zettel-workspace-test-verbs--sent nil
  "Requests the stubbed rpcs received, oldest first, as (OP . REQUEST).")

(defvar zettel-workspace-test-verbs--torn-down nil
  "Workspaces whose tab teardown was invoked.")

(defvar zettel-workspace-test-verbs--messages nil
  "Strings passed to `message' during a test.")

(defvar zettel-workspace-test-verbs--handover nil
  "Refusal arms handed to host.el's handover path, as (WS ARM).")

(defvar zettel-workspace-test-verbs--selected nil
  "Project roots handed to `zettel-workspace-switch-to-project', oldest first.
The selection is commands.el's persp/projectile boundary, so it is
RECORDED here rather than run -- exactly as the tab teardown is.")

(defvar zettel-workspace-test-verbs--tab-switched nil
  "Workspace names handed to `zettel-workspace--ws-switch', oldest first.
Switching to a workspace's OWN TAB is a different landing from switching
to its project directory, so it is recorded separately from
`zettel-workspace-test-verbs--selected' -- a test that says the origin was left
alone has to be able to tell the two apart.")

(defvar zettel-workspace-test-verbs--switch-requests nil
  "Workspaces handed to `zettel-workspace-host-request-switch', oldest first.
The request is host.el's daemon boundary, so it is RECORDED here.")

(defun zettel-workspace-test-verbs--ref (&optional id dir)
  "Return a decoded `WorkspaceRef' plist, echoed verbatim by production."
  (list :id (or id "ws-id-1") :dir (or dir "/tmp/zettel-workspace-test/ws-1")))

(defun zettel-workspace-test-verbs--created (&optional ref)
  "Return the answers alist for a create that SUCCEEDED, minting REF.
`CreateWorkspaceSuccess' is one of the few answers that is not empty --
\"Callers learn the identity from the response\" -- so a create test that
cares what the verb does with the minted identity has to script it."
  (list (cons :create
              (list :response
                    (list :arm :success
                          :value (list :workspace (or ref (zettel-workspace-test-verbs--ref))))))))

(defun zettel-workspace-test-verbs--tab-arrives (id name)
  "Deliver the roster arrival that gives the minted ID a tab called NAME.
A minted ref is the daemon's ANSWER and the workspace itself reaches
Emacs on the roster stream, so the landing waits for the tab
\(`zettel-workspace-verbs--pending-landing-fire').  A create test that expects
to STAND on what it made therefore has to let that tab arrive."
  (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id)
             (lambda (want) (and (equal want id) name))))
    (zettel-workspace-verbs--pending-landing-fire)))

(defun zettel-workspace-test-verbs--repo-ref (&optional id dir)
  "Return a decoded `RepositoryRef' plist."
  (list :id (or id "repo-id-1") :dir (or dir "/tmp/zettel-workspace-test/repo")))

(defun zettel-workspace-test-verbs--repo-space ()
  "Return the fixture roster's single repository space, its lead's open row.
The DYNAMIC creation modes derive their repository from the space the
current workspace's row sits in, so a create test hands them this."
  (car (zettel-workspace-verbs--repo-spaces (zettel-workspace-test-verbs--roster nil))))

(defun zettel-workspace-test-verbs--row (&rest overrides)
  "Return a decoded `RosterRow' with OVERRIDES applied at the top level.
A `:children' override is the row's family, recorded through
`zettel-workspace-test--with-family': the shared row carries none."
  (let ((row (list :workspace (list :workspace (zettel-workspace-test-verbs--ref))
                   :attention nil
                   :name (list :text "row-one")
                   :status (list :arm :ready :value nil)
                   :current (list :current nil)
                   :when '(:arm :no-turn-running :value nil)
                   :detail (list :branch nil :parent-branch nil :summary nil)
                   :finished (list :finished nil)))
        (children nil))
    (while overrides
      (let ((key (pop overrides)) (value (pop overrides)))
        (if (eq key :children)
            (setq children value)
          (setq row (plist-put row key value)))))
    (zettel-workspace-test--with-family row children)))

(defun zettel-workspace-test-verbs--space (ref label rows)
  "Return repository REF's decoded space named LABEL, its open ROWS its members.
The lead is the repository's main workspace, `lead-LABEL', at a directory
of its own so no lookup by directory ever finds it by accident."
  (zettel-workspace-test--repository-space
   (zettel-workspace-test-verbs--row
    :workspace (list :workspace (zettel-workspace-test-verbs--ref
                                 (concat "lead-" label)
                                 (concat "/tmp/zettel-workspace-test/lead-" label)))
    :name (list :text (concat "lead-" label)))
   label ref (zettel-workspace-test--open-rows rows)))

(defun zettel-workspace-test-verbs--roster (rows &optional merged-rows spaces hidden-rows)
  "Return an assembled roster view carrying ROWS: the open ones in one repo space.
A finished one of ROWS is listed in the finished stream, as the daemon lists it.
MERGED-ROWS are only counted by the Recently Merged summary: a merged
workspace is in no stream, and its row is paged
\(`zettel-workspace-test-verbs--merged').  SPACES, when given, replace the one
space.  BACKLOG-ROWS, when given, are the backlog's rows."
  (list :repository
        (list :spaces
              (zettel-workspace-test--number-tabs
               (or spaces
                   (list (zettel-workspace-test-verbs--space
                          (zettel-workspace-test-verbs--repo-ref) "repo-one"
                          (seq-remove #'zettel-workspace-roster-row-finished-p rows))))))
        :backlog (list :header (list :label (list :text "Backlog"))
                      :backlog-rows (zettel-workspace-test--backlog-rows hidden-rows))
        :recently-merged (list :header (list :label (list :text "Recently Merged")
                                             :count (list :workspaces (length merged-rows)))
                               :groups (and merged-rows
                                            (list (list :key (list :repository (zettel-workspace-test-verbs--repo-ref))
                                                        :header (list :label (list :text "repo-one"))
                                                        :summary (list :count (list :merges (length merged-rows))))))
                               :merged-revision (list :revision 1))
        :finished (zettel-workspace-test--finished-rows (seq-filter #'zettel-workspace-roster-row-finished-p rows))
        :current nil))

(defvar zettel-workspace-test-verbs--merged nil
  "The merged rows the stubbed daemon pages, in one last page.
A merged workspace is in no roster stream, so a lookup reaches it only
through `ListMergedWorkspaces'.")

(defconst zettel-workspace-test-verbs--finished
  '((:finish . (:response (:arm :success :value (:outcome (:arm :finished :value nil))))))
  "The answers alist for a delivered or abandoned finish carried out now.
A finish\='s success names its outcome, so the bare success other verbs
answer would be a landing\='s breach here.")

(defvar zettel-workspace-test-verbs--merged-pages-read nil
  "How many merged pages were asked for under `zettel-workspace-test-verbs--with'.")

(defmacro zettel-workspace-test-verbs--with (answers &rest body)
  "Run BODY with every verb rpc stubbed to answer from ANSWERS.
ANSWERS is an alist of (OP . ANSWER) where OP is the rpc's method keyword
and ANSWER is either `(:response PLIST)' -- delivered to `:on-response' --
or `(:failure PLIST)', delivered to `:on-failure'.  An op with no entry
answers a bare success, which is what almost every verb's success is."
  (declare (indent 1))
  `(let ((zettel-workspace-test-verbs--sent nil)
         ;; A finish orders its workspace's departure; each test's orders
         ;; are its own.
         (zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal))
         (zettel-workspace-verbs--pending-landing nil)
         (zettel-workspace-verbs--pending-landing-dispatched-at nil)
         (zettel-workspace-verbs--pending-landing-lander nil)
         (zettel-workspace--minibuffer-held nil)
         (zettel-workspace--minibuffer-release-armed nil)
         (zettel-workspace-host--editor-switches 0)
         (zettel-workspace-test-verbs--tab-switched nil)
         (zettel-workspace-test-verbs--torn-down nil)
         (zettel-workspace-test-verbs--messages nil)
         (zettel-workspace-test-verbs--handover nil)
         (zettel-workspace-test-verbs--selected nil)
         (zettel-workspace-test-verbs--restart-holds nil)
         (zettel-workspace-test-verbs--switch-requests nil)
         (zettel-workspace-test-verbs--merged-pages-read 0)
         (zettel-workspace-test-verbs--answers ,answers))
     (cl-letf* (((symbol-function 'zettel-workspace-rpc-list-merged-workspaces-sync)
                 (lambda (_conn _request &optional _timeout)
                   (cl-incf zettel-workspace-test-verbs--merged-pages-read)
                   (zettel-workspace-test--merged-answer 1 zettel-workspace-test-verbs--merged)))
                ((symbol-function 'zettel-workspace-host-request-switch)
                 (lambda (target _trigger &rest _)
                   (setq zettel-workspace-test-verbs--switch-requests
                         (append zettel-workspace-test-verbs--switch-requests (list target)))
                   t))
                ((symbol-function 'zettel-workspace-host-ref)
                 (lambda (_ws) (zettel-workspace-test-verbs--ref)))
                ((symbol-function 'zettel-workspace--ws-require-known)
                 (lambda (_ws _context) nil))
                ((symbol-function 'zettel-workspace-host-conn) (lambda (_ws) 'test-conn))
                ((symbol-function 'zettel-workspace-host-faults) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace-host-handle-refusal)
                 (lambda (ws arm) (push (list ws arm) zettel-workspace-test-verbs--handover)))
                ((symbol-function 'zettel-workspace-host-take-restart-hold)
                 (lambda (ws) (push ws zettel-workspace-test-verbs--restart-holds)))
                ((symbol-function 'zettel-workspace-host-release-restart-hold)
                 (lambda (ws _reason)
                   (setq zettel-workspace-test-verbs--restart-holds
                         (delete ws zettel-workspace-test-verbs--restart-holds))))
                ((symbol-function 'zettel-workspace-link-primary) (lambda () 'test-conn))
                ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "ws-one")))
                ;; The default registry is one real workspace, "ws-one", which
                ;; is also the current perspective: that is what makes the
                ;; command wrappers act on it without a picker.
                ((symbol-function 'zettel-workspace--live-ws-names) (lambda () '("ws-one")))
                ((symbol-function 'zettel-workspace--ws-get)
                 (lambda (ws key)
                   (and (eq key :project-dir) (equal ws "ws-one") "/tmp/zettel-workspace-test/ws-1")))
                ((symbol-function 'zettel-workspace--ws-log-routable-p)
                 (lambda (ws)
                   (and (stringp ws) (not (member ws '("main" "none"))))))
                ((symbol-function 'zettel-workspace--workspace-log-identity)
                 (lambda (ws)
                   (list :project-dir (format "/tmp/zettel-workspace-test/%s" ws)
                         :workspace-id (format "id-%s" ws))))
                ((symbol-function 'zettel-workspace--pseudo-workspace-name-p)
                 (lambda (ws) (member ws '("main" "none"))))
                ((symbol-function 'zettel-workspace--kill-one-workspace)
                 (lambda (ws &optional _p) (push ws zettel-workspace-test-verbs--torn-down)))
                ((symbol-function 'zettel-workspace-switch-to-project)
                 (lambda (&optional project)
                   (push project zettel-workspace-test-verbs--selected)))
                ((symbol-function 'zettel-workspace--ws-switch)
                 (lambda (ws &rest _)
                   (push ws zettel-workspace-test-verbs--tab-switched)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (if args (apply #'format fmt args) fmt)
                         zettel-workspace-test-verbs--messages)
                   nil))
                ((symbol-function 'display-buffer) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace-rpc-kill-workspace)
                 (zettel-workspace-test-verbs--stub :kill))
                ((symbol-function 'zettel-workspace-rpc-open-workspace)
                 (zettel-workspace-test-verbs--stub :open))
                ((symbol-function 'zettel-workspace-rpc-finish-workspace)
                 (zettel-workspace-test-verbs--stub :finish))
                ((symbol-function 'zettel-workspace-rpc-restart-workspace)
                 (zettel-workspace-test-verbs--stub :restart))
                ((symbol-function 'zettel-workspace-rpc-interrupt)
                 (zettel-workspace-test-verbs--stub :interrupt))
                ((symbol-function 'zettel-workspace-rpc-create-workspace)
                 (zettel-workspace-test-verbs--stub :create))
                ((symbol-function 'zettel-workspace-rpc-register-repository)
                 (zettel-workspace-test-verbs--stub :register-repository))
                ((symbol-function 'zettel-workspace-rpc-forget-repository)
                 (zettel-workspace-test-verbs--stub :forget-repository))
                ((symbol-function 'zettel-workspace-rpc-set-workspace-priority)
                 (zettel-workspace-test-verbs--stub :set-priority))
                ((symbol-function 'zettel-workspace-rpc-set-workspace-backlogged)
                 (zettel-workspace-test-verbs--stub :set-backlogged))
                ((symbol-function 'zettel-workspace-rpc-swap-workspaces)
                 (zettel-workspace-test-verbs--stub :swap))
                ((symbol-function 'zettel-workspace-rpc-move-workspace)
                 (zettel-workspace-test-verbs--stub :move))
                ((symbol-function 'zettel-workspace-rpc-update-shutdown-schedule)
                 (zettel-workspace-test-verbs--stub :shutdown-schedule))
                ((symbol-function 'zettel-workspace-rpc-update-merge-queue)
                 (zettel-workspace-test-verbs--stub :merge-queue))
                ((symbol-function 'zettel-workspace-rpc-report-unconfigured-feature)
                 (zettel-workspace-test-verbs--stub :report-unconfigured-feature))
                ((symbol-function 'zettel-workspace-rpc-deploy)
                 (zettel-workspace-test-verbs--stub :deploy))
                ((symbol-function 'zettel-workspace-rpc-daemon-health)
                 (zettel-workspace-test-verbs--stub :daemon-health))
                ((symbol-function 'zettel-workspace-rpc-send-backlogged-keepalives)
                 (zettel-workspace-test-verbs--stub :backlogged-keepalives))
                ((symbol-function 'zettel-workspace-rpc-update-sidebar-view)
                 (zettel-workspace-test-verbs--stub :update-sidebar-view))
                ((symbol-function 'zettel-workspace-rpc-retry-vendor-error)
                 (zettel-workspace-test-verbs--stub :retry-vendor-error))
                ((symbol-function 'zettel-workspace-rpc-update-remote-control-mode)
                 (zettel-workspace-test-verbs--stub :remote-control))
                ((symbol-function 'zettel-workspace-rpc-session-health)
                 (zettel-workspace-test-verbs--stub :session-health)))
       (zettel-workspace-test--recording-popups ,@body))))

(defvar zettel-workspace-test-verbs--restart-holds nil
  "Workspaces whose composer a forced restart closed, bound by `--with'.")

(defvar zettel-workspace-test-verbs--answers nil
  "The scripted answers for the rpc stubs, bound by the `--with' macro.")

(defun zettel-workspace-test-verbs--stub (op)
  "Return an rpc stub for OP that records its request and answers it."
  (lambda (_conn request &rest keys)
    (push (cons op request) zettel-workspace-test-verbs--sent)
    (let* ((scripted (cdr (assq op zettel-workspace-test-verbs--answers)))
           (failure (plist-get scripted :failure))
           (response (or (plist-get scripted :response)
                         (list :arm :success :value nil))))
      (if failure
          (funcall (plist-get keys :on-failure) failure)
        (funcall (plist-get keys :on-response) response)))))

(defun zettel-workspace-test-verbs--request (op)
  "Return the request recorded for OP, or nil."
  (cdr (assq op (reverse zettel-workspace-test-verbs--sent))))

(defun zettel-workspace-test-verbs--messaged-p (needle)
  "Return non-nil when any recorded `message' contained NEEDLE."
  (cl-find-if (lambda (m) (string-match-p (regexp-quote needle) m))
              zettel-workspace-test-verbs--messages))

(ert-deftest zettel-workspace-test-verbs-send-correlates-the-request-and-response ()
  "A verb's outbound boundary and synchronous answer share one request id."
  ;; Arrange
  (let (seen)
    (cl-letf (((symbol-function 'zettel-workspace--next-log-request-id)
               (lambda () "request-1"))
              ((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws _level _verbosity fmt _args &rest _)
                 (push (list (zettel-workspace-log-site-template fmt)
                             zettel-workspace--log-context-workspace
                             zettel-workspace--log-context-request-id)
                       seen))))
      ;; Act
      (zettel-workspace-verbs--send
       (lambda (_conn _request &rest keys)
         (funcall (plist-get keys :on-response)
                  (list :arm :success :value nil)))
       'test-conn nil :ws "ws-one" :op "close")
      ;; Assert
      (should (equal (nreverse seen)
                     '(("elisp.verbs.send op={op} ws={ws}" "ws-one" "request-1")
                       ("elisp.verbs.ack op={op} ws={ws} outcome=success"
                        "ws-one" "request-1")))))))

;;;; ---- Request shapes: one test per verb ----

(defun zettel-workspace-test-verbs--relationship (request)
  "The relationship REQUEST's creation form carries."
  (plist-get (plist-get (plist-get request :form) :value) :relationship))

(ert-deftest zettel-workspace-verbs-finish-delivered-echoes-the-ref-and-the-outcome ()
  "A delivered FinishWorkspace carries the ref verbatim, the user, and an
outcome that does not stand."
  ;; Arrange / Act
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (zettel-workspace-verb-finish "ws-one" :delivered)
    ;; Assert
    (should (equal (zettel-workspace-test-verbs--request :finish)
                   (list :workspace (zettel-workspace-test-verbs--ref)
                         :requester '(:arm :user)
                         :outcome '(:arm :delivered :value (:stand nil)))))))

(ert-deftest zettel-workspace-verbs-finish-abandoned-sends-the-abandoned-outcome ()
  "An abandoned FinishWorkspace names the `abandoned' arm, which does not stand."
  ;; Arrange / Act
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (zettel-workspace-verb-finish "ws-one" :abandoned)
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                   '(:arm :abandoned :value (:stand nil))))))

(ert-deftest zettel-workspace-verbs-kill-echoes-the-ref ()
  "KillWorkspace carries the ref, and a minted op id opting into the ack."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-kill "ws-one")
    (let ((request (zettel-workspace-test-verbs--request :kill)))
      (should (equal (plist-get request :workspace) (zettel-workspace-test-verbs--ref)))
      (should (stringp (plist-get request :op-id))))))

(ert-deftest zettel-workspace-verbs-finish-declares-the-departure-it-orders ()
  "The worktree goes before the answer lands, so the ORDER is what is recorded."
  (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
    (zettel-workspace-test-verbs--with
        '((:finish . (:failure (:detail "the daemon never answered"))))
      ;; Act
      (zettel-workspace-verb-finish "ws-one" :abandoned)
      ;; Assert
      (should (zettel-workspace--log-workspace-departing-p "ws-one")))))

(ert-deftest zettel-workspace-verbs-a-refused-finish-withdraws-the-departure ()
  "A finish the daemon refused removed nothing, so nothing is excused."
  (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
    (zettel-workspace-test-verbs--with
        '((:finish . (:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))))
      ;; Act
      (zettel-workspace-verb-finish "ws-one" :delivered)
      ;; Assert
      (should-not (zettel-workspace--log-workspace-departing-p "ws-one")))))

(ert-deftest zettel-workspace-verbs-a-refused-finish-still-reaches-the-generic-handling ()
  "Withdrawing the order claims no arm: the refusal is reported as ever."
  (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)))
    (zettel-workspace-test-verbs--with
        '((:finish . (:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))))
      ;; Act
      (zettel-workspace-verb-finish "ws-one" :delivered)
      ;; Assert
      (should (zettel-workspace-test-verbs--messaged-p "finish refused: unknown-workspace")))))

(ert-deftest zettel-workspace-verbs-land-sends-the-users-ask-at-the-back ()
  "A landing from Emacs is the user\='s ask at the back of the queue,
naming the workspace and nothing its repository\='s deploy config decides."
  ;; Arrange
  (zettel-workspace-test-verbs--with nil
    ;; Act
    (zettel-workspace-verb-land "ws-one")
    ;; Assert
    (should (equal (zettel-workspace-test-verbs--request :finish)
                   (list :workspace (zettel-workspace-test-verbs--ref)
                         :requester '(:arm :user)
                         :outcome '(:arm :land :value (:placement (:arm :back))))))))

(ert-deftest zettel-workspace-verbs-open-echoes-the-given-ref ()
  "OpenWorkspace carries the closed row's own ref, not the current one's."
  (let ((closed-ref (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed")))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-verb-open closed-ref)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :open) :workspace)
                     closed-ref)))))

(ert-deftest zettel-workspace-verbs-open-sends-an-op-id ()
  "Every open carries a client-minted op_id -- the token that correlates it
to the stages the daemon pushes on the WatchDaemon channel while the rpc
is still in flight."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (plist-get (zettel-workspace-test-verbs--request :open) :op-id))))

(ert-deftest zettel-workspace-verbs-open-reports-the-request-leaving ()
  "The open says so the instant it is sent, naming the workspace."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: opening workspace /tmp/closed…"))))

(ert-deftest zettel-workspace-verbs-open-reports-its-completion ()
  "A successful open says the workspace is open, not merely that it asked."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace opened: /tmp/closed"))))

(ert-deftest zettel-workspace-verbs-open-reports-each-daemon-stage ()
  "A stage the daemon pushes for THIS open reaches the minibuffer."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (let ((op-id (plist-get (zettel-workspace-test-verbs--request :open) :op-id)))
      ;; The op is retired by the success above, so the stage is replayed
      ;; against a freshly registered one -- the correlation, not the verb,
      ;; is what this pins.
      (zettel-workspace-mutation-progress-register
       op-id :on-stage (lambda (stage)
                         (zettel-workspace-workspace-progress-report :open stage)))
      (zettel-workspace-mutation-progress-handle
       (list :op-id op-id
             :event (list :arm :open :value (list :stage :starting-session)))))
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: starting the workspace's session…"))))

(ert-deftest zettel-workspace-verbs-open-retires-its-op-on-success ()
  "The open's outcome rides its rpc, so nothing on the stream would ever
retire the registration: the success does."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (let ((op-id (plist-get (zettel-workspace-test-verbs--request :open) :op-id))
          (stages nil))
      (cl-letf (((symbol-function 'zettel-workspace-workspace-progress-report)
                 (lambda (_kind phase &rest _) (push phase stages))))
        (zettel-workspace-mutation-progress-handle
         (list :op-id op-id
               :event (list :arm :open :value (list :stage :starting-session)))))
      (should-not stages))))

(ert-deftest zettel-workspace-verbs-open-retires-its-op-when-nobody-answers ()
  "A daemon that never answered will never push a stage either."
  (zettel-workspace-test-verbs--with
      (list (cons :open (list :failure "connection refused")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (let ((op-id (plist-get (zettel-workspace-test-verbs--request :open) :op-id))
          (stages nil))
      (cl-letf (((symbol-function 'zettel-workspace-workspace-progress-report)
                 (lambda (_kind phase &rest _) (push phase stages))))
        (zettel-workspace-mutation-progress-handle
         (list :op-id op-id
               :event (list :arm :open :value (list :stage :starting-session)))))
      (should-not stages))))

(ert-deftest zettel-workspace-verbs-restart-request-carries-no-force ()
  "A restart request is the workspace alone: no `force' key."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-restart "ws-one")
    (should-not (plist-member (zettel-workspace-test-verbs--request :restart) :force))))

(ert-deftest zettel-workspace-verbs-restart-closes-the-composer-on-the-send ()
  "A restart's SEND is what closes the composer, not the later push."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert
    (should (equal zettel-workspace-test-verbs--restart-holds '("ws-one")))))

(ert-deftest zettel-workspace-verbs-restart-refused-gives-the-composer-back ()
  "A refused restart bounces nothing, so it holds nothing shut."
  (zettel-workspace-test-verbs--with
      '((:restart . (:response (:arm :error
                                :value (:cause (:arm :not-yet-adopted :value nil))))))
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert
    (should (null zettel-workspace-test-verbs--restart-holds))))

(ert-deftest zettel-workspace-verbs-restart-success-says-nothing ()
  "A restart answers once it HAPPENED, so its success shows no notice.
Owner ruling 2026-10-08: \"i really expect no notification, i expect it to
just restart instantly\" -- this replaces the earlier \"under way\" notice."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert: the log's own records echo in batch; nothing else is said.
    (should-not (zettel-workspace-test--said zettel-workspace-test-verbs--messages))))

(ert-deftest zettel-workspace-verbs-restart-relaunch-failed-is-said-as-a-failure ()
  "A relaunch that failed is said in the echo area as the restart failing."
  (zettel-workspace-test-verbs--with
      '((:restart . (:response (:arm :error
                                :value (:cause (:arm :relaunch-failed
                                                :value (:detail "the prelaunched shim died")))))))
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert
    (should (zettel-workspace-test-verbs--messaged-p "zettel: the restart failed: the prelaunched shim died"))))

(ert-deftest zettel-workspace-verbs-restart-relaunch-failed-gives-the-composer-back ()
  "A failed relaunch bounced nothing to completion, so it holds nothing shut."
  (zettel-workspace-test-verbs--with
      '((:restart . (:response (:arm :error
                                :value (:cause (:arm :relaunch-failed
                                                :value (:detail "the prelaunched shim died")))))))
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert
    (should (null zettel-workspace-test-verbs--restart-holds))))

(ert-deftest zettel-workspace-verbs-restart-relaunch-failed-is-not-reported-as-a-refusal ()
  "The failure is claimed: no generic \"restart refused\" line beside it."
  (zettel-workspace-test-verbs--with
      '((:restart . (:response (:arm :error
                                :value (:cause (:arm :relaunch-failed
                                                :value (:detail "x")))))))
    ;; Arrange / Act
    (zettel-workspace-verb-restart "ws-one")
    ;; Assert
    (should-not (zettel-workspace-test-verbs--messaged-p "restart refused"))))

(ert-deftest zettel-workspace-verbs-restart-waits-with-no-timeout ()
  "A restart's answer waits as long as the daemon's restart does.
Owner ruling 2026-10-10: a restart over a merge mid-step happens at the
step's end, however long that takes, and the call waits for it."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (let ((timeout 'unset))
      (cl-letf (((symbol-function 'zettel-workspace-rpc-restart-workspace)
                 (lambda (_conn _request &rest keys)
                   (setq timeout (plist-get keys :timeout)))))
        ;; Act
        (zettel-workspace-verb-restart "ws-one"))
      ;; Assert
      (should (eq timeout :none)))))

;;;; ---- Interrupt -------------------------------------------------------

(ert-deftest zettel-workspace-verbs-interrupt-targets-the-turn ()
  "`zettel-workspace-verb-interrupt' aims the Interrupt at the running turn, always
asking it to roll an unanswered prompt back into the composer."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-turn :value nil)))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (equal (plist-get (zettel-workspace-test-verbs--request :interrupt) :target)
                   '(:arm :turn :value (:roll-back-unanswered t))))))

(ert-deftest zettel-workspace-verbs-interrupt-rolled-back-unanswered-refills-the-composer ()
  "A stop that rolled its unanswered prompt back hands the answer to the
composer's rollback refill, and claims no plain stop."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value
                                  (:arm :rolled-back-unanswered :value (:prompt (:content nil)))))))
    (let ((refilled nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-done)
                 (lambda (ws success) (push (list ws success) refilled))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should (equal refilled '(("ws-one" (:prompt (:content nil))))))
      (should-not (zettel-workspace-test-verbs--messaged-p "turn stopped")))))

(ert-deftest zettel-workspace-verbs-interrupt-rolled-back-unanswered-first-prompt-refills-the-composer ()
  "The stop key on a workspace's running, unanswered first prompt (its
creation prompt) rolls it back to an empty conversation: the composer gets
the prompt back, and no refusal is said."
  (let ((said '(:content (:blocks ((:arm :text :value (:text "the task")))))))
    (zettel-workspace-test-verbs--with
        `((:interrupt . (:response (:arm :success :value
                                    (:arm :rolled-back-unanswered :value (:prompt ,said))))))
      (let ((refilled nil))
        (cl-letf (((symbol-function 'zettel-workspace--input-rollback-done)
                   (lambda (ws success) (push (list ws success) refilled))))
          ;; Act
          (zettel-workspace-verb-interrupt "ws-one"))
        ;; Assert
        (should (equal refilled `(("ws-one" (:prompt ,said)))))
        (should-not (zettel-workspace-test-verbs--messaged-p "prompt kept"))))))

(ert-deftest zettel-workspace-verbs-interrupt-not-rolled-back-says-the-prompt-was-kept ()
  "A stop whose rollback was refused says the turn stopped, the prompt was
kept, and why."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value
                                  (:arm :interrupted-turn
                                   :value (:not-rolled-back (:cause (:arm :unseen-prompt :value nil))))))))
    (let ((refilled nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-done)
                 (lambda (&rest args) (push args refilled))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should-not refilled)
      (should (zettel-workspace-test-verbs--messaged-p "turn stopped, prompt kept"))
      (should (zettel-workspace-test-verbs--messaged-p
               (zettel-workspace--input-rollback-refusal-text '(:arm :unseen-prompt :value nil)))))))

(ert-deftest zettel-workspace-verbs-interrupt-first-ask-does-not-confirm-agents ()
  "The first ask never speculatively sets `confirm_agents'."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-turn :value nil)))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (eq (plist-get (zettel-workspace-test-verbs--request :interrupt) :confirm-agents) nil))))

(ert-deftest zettel-workspace-verbs-interrupt-turn-stopped-is-a-message ()
  "An interrupted turn draws a calm message."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-turn :value nil)))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "turn stopped"))))

(ert-deftest zettel-workspace-verbs-interrupt-nothing-running-is-a-message-not-an-error ()
  "No turn in flight is answered by `nothing_running' and drawn as a message,
never signalled as an error."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :nothing-running :value nil)))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "nothing to interrupt"))))

(ert-deftest zettel-workspace-verbs-interrupt-nothing-running-hands-the-offer-to-the-composer ()
  "A rollback offer on `nothing_running' is the stop key's second press:
the offer goes to input.el, and nothing claims there was nothing to do."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value
                                  (:arm :nothing-running
                                   :value (:rollback (:arm :choose :value nil)))))))
    (let ((offered nil)
          (deferred nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-offer)
                 (lambda (ws offer) (push (list ws offer) offered)))
                ((symbol-function 'zettel-workspace--defer-to-main-thread)
                 (lambda (thunk) (push thunk deferred))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one")
        ;; Assert: nothing is read inside the response callback; the offer
        ;; runs once the command loop takes the deferred call.
        (should-not offered)
        (should (= (length deferred) 1))
        (funcall (car deferred)))
      (should (equal offered '(("ws-one" (:arm :choose :value nil)))))
      (should-not (zettel-workspace-test-verbs--messaged-p "nothing to interrupt")))))

(ert-deftest zettel-workspace-verbs-interrupt-nothing-running-without-an-offer-rolls-nothing-back ()
  "With no prompt to roll back, nothing is offered to the composer."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value
                                  (:arm :nothing-running :value (:rollback nil))))))
    (let ((offered nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-offer)
                 (lambda (&rest args) (push args offered))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should-not offered)
      (should (zettel-workspace-test-verbs--messaged-p "nothing to interrupt")))))

(ert-deftest zettel-workspace-verbs-interrupt-merge-queue-offered-offers-no-rollback ()
  "A stop that raised the merge-queue question hands nothing to the composer's
rollback, and never says there was nothing to interrupt."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :merge-queue-offered :value nil)))))
    (let ((offered nil))
      (cl-letf (((symbol-function 'zettel-workspace--input-rollback-offer)
                 (lambda (&rest args) (push args offered)))
                ((symbol-function 'zettel-workspace--webview-window) (lambda (_ws) nil)))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should-not offered)
      (should-not (zettel-workspace-test-verbs--messaged-p "nothing to interrupt"))
      (should (zettel-workspace-test-verbs--messaged-p "Evict, Prioritize or Cancel")))))

(ert-deftest zettel-workspace-verbs-interrupt-merge-queue-offered-selects-the-webview ()
  "A stop that raised the merge-queue question selects the workspace's webview
window, so the next key reaches the focused question."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :merge-queue-offered :value nil)))))
    (let ((selected nil))
      (cl-letf (((symbol-function 'zettel-workspace--webview-window) (lambda (ws) (list :win ws)))
                ((symbol-function 'select-window) (lambda (win &rest _) (push win selected))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should (equal selected '((:win "ws-one")))))))

(ert-deftest zettel-workspace-verbs-interrupt-merge-queue-offered-without-a-webview-selects-nothing ()
  "With no window showing the webview, nothing is selected and the message
still says where the question stands."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :merge-queue-offered :value nil)))))
    (let ((selected nil))
      (cl-letf (((symbol-function 'zettel-workspace--webview-window) (lambda (_ws) nil))
                ((symbol-function 'select-window) (lambda (win &rest _) (push win selected))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should-not selected)
      (should (zettel-workspace-test-verbs--messaged-p "in its bubble")))))

(ert-deftest zettel-workspace-verbs-interrupt-merge-queue-offered-is-logged ()
  "Raising the merge-queue question is recorded through the canonical log."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :merge-queue-offered :value nil)))))
    (let ((records nil))
      (cl-letf (((symbol-function 'zettel-workspace--webview-window) (lambda (_ws) nil))
                ((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws fmt &rest args) (push (list ws (zettel-workspace-log-site-render fmt args)) records))))
        ;; Act
        (zettel-workspace-verb-interrupt "ws-one"))
      ;; Assert
      (should (cl-find-if (lambda (r) (string-match-p "elisp.verbs.interrupt-merge-queue-offered ws=ws-one" (cadr r)))
                          records)))))

(ert-deftest zettel-workspace-verbs-interrupt-detached-count-is-stated ()
  "A confirmed stop that also ended agents states the count."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-detached :value (:count 3))))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "3 agents also ended"))))

(ert-deftest zettel-workspace-verbs-interrupt-revisions-stopped-is-stated ()
  "A stop that ended response rewrites says so, never that a turn stopped."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-revisions :value (:count 2))))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "response updates stopped"))))

(ert-deftest zettel-workspace-verbs-interrupt-one-revision-stopped-is-singular ()
  "A stop that ended one response rewrite names it in the singular."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-revisions :value (:count 1))))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "response update stopped"))))

(ert-deftest zettel-workspace-verbs-interrupt-confirm-yes-resends-with-confirm-agents ()
  "Confirming the challenge re-sends the identical stop with `confirm_agents'."
  (zettel-workspace-test-verbs--with nil
    (let ((calls 0)
          (requests nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) t))
                ((symbol-function 'zettel-workspace-rpc-interrupt)
                 (lambda (_conn request &rest keys)
                   (push request requests)
                   (setq calls (1+ calls))
                   (funcall (plist-get keys :on-response)
                            (if (= calls 1)
                                '(:arm :error :value
                                  (:cause (:arm :confirm-required :value (:live-agent-count 2))))
                              '(:arm :success :value (:arm :interrupted-turn :value nil)))))))
        (zettel-workspace-verb-interrupt "ws-one")
        ;; Two calls: the challenged first ask, then the confirmed re-send.
        (should (= calls 2))
        ;; `requests' is newest-first: the re-send carries confirm, the first not.
        (should (eq (plist-get (car requests) :confirm-agents) t))
        (should (eq (plist-get (cadr requests) :confirm-agents) nil))))))

(ert-deftest zettel-workspace-verbs-interrupt-confirm-no-leaves-the-turn-running ()
  "Declining the challenge sends nothing further and says the turn stands."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :error :value
                                  (:cause (:arm :confirm-required :value (:live-agent-count 2)))))))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_prompt) nil)))
      (zettel-workspace-verb-interrupt "ws-one")
      (should (zettel-workspace-test-verbs--messaged-p "turn left running"))
      ;; Only the first ask went out; declining resends nothing.
      (should (= 1 (length zettel-workspace-test-verbs--sent))))))

(ert-deftest zettel-workspace-verbs-interrupt-no-session-is-reported ()
  "A `no_session' refusal is surfaced through the generic refusal path."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :error :value (:cause (:arm :no-session :value nil))))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "interrupt refused: no-session"))))

(ert-deftest zettel-workspace-verbs-interrupt-transport-failure-is-loud ()
  "A transport failure of the interrupt is reported, never swallowed."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:failure (:kind :unreachable :message "boom"))))
    (zettel-workspace-verb-interrupt "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "interrupt failed"))))

(ert-deftest zettel-workspace-verbs-interrupt-command-targets-current-workspace ()
  "`zettel-workspace-interrupt-turn' acts on the current workspace's ref."
  (zettel-workspace-test-verbs--with
      '((:interrupt . (:response (:arm :success :value (:arm :interrupted-turn :value nil)))))
    (zettel-workspace-interrupt-turn)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :interrupt) :workspace)
                   (zettel-workspace-test-verbs--ref)))))

(ert-deftest zettel-workspace-verbs-set-priority-carries-the-level ()
  "SetWorkspacePriority carries the level arm when one is given."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-set-priority "ws-one" :p1)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :set-priority) :priority)
                   (list :arm :p1 :value nil)))))

(ert-deftest zettel-workspace-verbs-set-priority-clear-omits-the-field ()
  "CLEARING a priority is the ABSENCE of the field, never a sentinel level."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-set-priority "ws-one" nil)
    (should-not (plist-get (zettel-workspace-test-verbs--request :set-priority) :priority))))

(ert-deftest zettel-workspace-verbs-set-backlogged-carries-the-hide-arm ()
  "Hiding a workspace names it and sets the `hide' visibility arm."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-set-backlogged "ws-one" t)
    (let ((request (zettel-workspace-test-verbs--request :set-backlogged)))
      (should (equal (plist-get request :workspace) (zettel-workspace-test-verbs--ref)))
      (should (equal (plist-get request :visibility) (list :arm :hide :value nil))))))

(ert-deftest zettel-workspace-verbs-set-backlogged-carries-the-show-arm ()
  "Showing a workspace again sets the `show' visibility arm."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-set-backlogged "ws-one" nil)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :set-backlogged) :visibility)
                   (list :arm :show :value nil)))))

(ert-deftest zettel-workspace-verbs-show-ref-shows-the-workspace-by-its-ref ()
  "Showing a backlogged workspace this editor does not hold addresses it by its
ref."
  (zettel-workspace-test-verbs--with nil
    (let ((ref (zettel-workspace-test-verbs--ref "hid" "/tmp/h")))
      (zettel-workspace-verb-show-ref ref)
      (let ((request (zettel-workspace-test-verbs--request :set-backlogged)))
        (should (equal (plist-get request :workspace) ref))
        (should (equal (plist-get request :visibility) (list :arm :show :value nil)))))))

(ert-deftest zettel-workspace-verbs-show-ref-lands-on-the-workspace-once-shown ()
  "An accepted show requests the switch to the workspace, by its ref."
  (zettel-workspace-test-verbs--with nil
    (let ((ref (zettel-workspace-test-verbs--ref "hid" "/tmp/h")))
      (zettel-workspace-verb-show-ref ref)
      (should (equal zettel-workspace-test-verbs--switch-requests (list ref))))))

(ert-deftest zettel-workspace-verbs-show-ref-refused-lands-nowhere ()
  "A refused show switches to nothing."
  (zettel-workspace-test-verbs--with
      (list (cons :set-backlogged (list :response (list :arm :error
                                                    :value (list :cause (list :arm :unknown-workspace :value nil))))))
    (zettel-workspace-verb-show-ref (zettel-workspace-test-verbs--ref "hid" "/tmp/h"))
    (should-not zettel-workspace-test-verbs--switch-requests)))

(ert-deftest zettel-workspace-verbs-set-backlogged-success-echoes-the-change ()
  "An accepted hide says so in the echo area; the push is the new state."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-set-backlogged "ws-one" t)
    (should (zettel-workspace-test-verbs--messaged-p "ws-one backlogged"))))

(ert-deftest zettel-workspace-verbs-hide-command-targets-the-current-workspace ()
  "`zettel-workspace-hide-workspace' (`SPC TAB h') hides the current workspace."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-hide-workspace)
    (let ((request (zettel-workspace-test-verbs--request :set-backlogged)))
      (should (equal (plist-get request :workspace) (zettel-workspace-test-verbs--ref)))
      (should (eq (plist-get (plist-get request :visibility) :arm) :hide)))))

;;;; ---- RetryVendorError (RET in an empty composer) ----------------------

(defun zettel-workspace-test-verbs--retry-answer (arm &optional value)
  "Return the answers alist for a RetryVendorError success with outcome ARM."
  (list (cons :retry-vendor-error
              (list :response (list :arm :success
                                    :value (list :outcome (list :arm arm :value value)))))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-names-the-workspace ()
  "The retry asked for now names the workspace and nothing else."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--retry-answer :retried)
    (zettel-workspace-verb-retry-vendor-error "ws-one")
    (should (equal (zettel-workspace-test-verbs--request :retry-vendor-error)
                   (list :workspace (zettel-workspace-test-verbs--ref))))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-says-a-made-retry ()
  "A retry the shim made says so in the echo area."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--retry-answer :retried)
    (zettel-workspace-verb-retry-vendor-error "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "zettel: retrying now"))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-says-nothing-when-none-was-scheduled ()
  "RET in an empty composer with no retry scheduled stays the quiet no-op."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--retry-answer :nothing-scheduled)
    (zettel-workspace-verb-retry-vendor-error "ws-one")
    (should-not (zettel-workspace-test-verbs--messaged-p "zettel: "))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-words-each-outcome ()
  "Each outcome the shim names has its own words, or none."
  (dolist (case '((:retried nil "zettel: retrying now")
                  (:nothing-scheduled nil nil)
                  (:busy (:detail "a turn is in flight")
                         "zettel: the session is busy (a turn is in flight); the retry follows shortly")
                  (:ended (:detail "the session is standing down")
                          "zettel: the retry could not be made (the session is standing down)")))
    (should (equal (zettel-workspace-verbs--retry-outcome-text
                    (list :arm (nth 0 case) :value (nth 1 case)))
                   (nth 2 case)))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-unknown-outcome-fails-loudly ()
  "An outcome arm with no wording is a contract breach, never silence."
  (should-error (zettel-workspace-verbs--retry-outcome-text (list :arm :mystery :value nil))))

(ert-deftest zettel-workspace-verbs-retry-vendor-error-refusal-is-reported ()
  "A workspace with no session reaches the generic refusal report."
  (zettel-workspace-test-verbs--with
      '((:retry-vendor-error
         . (:response (:arm :error :value (:cause (:arm :no-session :value nil))))))
    (zettel-workspace-verb-retry-vendor-error "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "retry-vendor-error refused"))))

;;;; ---- UpdateRemoteControlMode (`SPC j C') ------------------------------

(defun zettel-workspace-test-verbs--remote-control-answer (arm value)
  "Return the answers alist for an UpdateRemoteControlMode ARM carrying VALUE."
  (list (cons :remote-control (list :response (list :arm arm :value value)))))

(defun zettel-workspace-test-verbs--remote-control-refused (cause value)
  "Return the answers alist for an UpdateRemoteControlMode refused with CAUSE."
  (zettel-workspace-test-verbs--remote-control-answer
   :error (list :cause (list :arm cause :value value))))

(ert-deftest zettel-workspace-verbs-remote-control-sends-the-toggle-arm ()
  "The command sends the `toggle' action: the daemon resolves the mode."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-remote-control-toggle)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :remote-control) :action)
                   '(:arm :toggle :value nil)))))

(ert-deftest zettel-workspace-verbs-remote-control-names-the-current-workspace ()
  "The command addresses the current workspace by its daemon ref."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-remote-control-toggle)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :remote-control) :workspace)
                   (zettel-workspace-test-verbs--ref)))))

(ert-deftest zettel-workspace-verbs-remote-control-waits-for-a-bring-up ()
  "The command waits its own deadline: turning it on may start a shim."
  (let (keys)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--send)
               (lambda (_rpc _conn _request &rest rest) (setq keys rest)))
              ((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _) 'conn))
              ((symbol-function 'zettel-workspace-verbs--ref) (lambda (_ws) '(:id "i" :dir "/d")))
              ((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "ws-one")))
              ((symbol-function 'zettel-workspace--pseudo-workspace-name-p) #'ignore))
      (zettel-workspace-remote-control-toggle))
    (should (equal (plist-get keys :timeout) zettel-workspace-remote-control-timeout-seconds))))

(ert-deftest zettel-workspace-verbs-remote-control-says-on ()
  "A success that left the mode on says so, naming the workspace."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-answer :success '(:on t))
    (zettel-workspace-remote-control-toggle)
    (should (equal (zettel-workspace-test--said zettel-workspace-test-verbs--messages)
                   '("zettel: remote control on for ws-one")))))

(ert-deftest zettel-workspace-verbs-remote-control-says-off ()
  "A success that left the mode off says so, naming the workspace."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-answer :success '(:on nil))
    (zettel-workspace-remote-control-toggle)
    (should (equal (zettel-workspace-test--said zettel-workspace-test-verbs--messages)
                   '("zettel: remote control off for ws-one")))))

(ert-deftest zettel-workspace-verbs-remote-control-words-unknown-workspace ()
  "A workspace the daemon does not know is refused in words."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused :unknown-workspace nil)
    (zettel-workspace-remote-control-toggle)
    (should (equal (zettel-workspace-test--said zettel-workspace-test-verbs--messages)
                   '("zettel: remote control refused: the daemon does not know ws-one")))))

(ert-deftest zettel-workspace-verbs-remote-control-words-workspace-ref-mismatch ()
  "A stale ref is refused naming where the daemon holds the workspace."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused
       :workspace-ref-mismatch '(:registry-dir "/w/registry"))
    (zettel-workspace-remote-control-toggle)
    (should (equal (zettel-workspace-test--said zettel-workspace-test-verbs--messages)
                   '("zettel: remote control refused: ws-one's identity is stale; the daemon registers it at /w/registry")))))

(ert-deftest zettel-workspace-verbs-remote-control-words-vendor-refused ()
  "A bridge the vendor refused says the mode is recorded and why it is down."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused
       :vendor-refused '(:detail "remote control is disabled for this account"))
    (zettel-workspace-remote-control-toggle)
    (should (equal (zettel-workspace-test--said zettel-workspace-test-verbs--messages)
                   '("zettel: remote control for ws-one is recorded, but claude.ai refused the bridge: remote control is disabled for this account")))))

(ert-deftest zettel-workspace-verbs-remote-control-transferring-away-goes-to-the-handover ()
  "`transferring_away' is a handover signal, handed to host.el's handover."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused
       :transferring-away '(:address "127.0.0.1:9999"))
    (zettel-workspace-remote-control-toggle)
    (should (equal zettel-workspace-test-verbs--handover
                   '(("ws-one" (:arm :transferring-away :value (:address "127.0.0.1:9999"))))))))

(ert-deftest zettel-workspace-verbs-remote-control-transferring-away-draws-nothing ()
  "A handover signal is not a failure to show the user."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused
       :transferring-away '(:address "127.0.0.1:9999"))
    (zettel-workspace-remote-control-toggle)
    (should-not (zettel-workspace-test--said zettel-workspace-test-verbs--messages))))

(ert-deftest zettel-workspace-verbs-remote-control-not-yet-adopted-goes-to-the-handover ()
  "`not_yet_adopted' is a handover signal, handed to host.el's handover."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--remote-control-refused :not-yet-adopted nil)
    (zettel-workspace-remote-control-toggle)
    (should (equal zettel-workspace-test-verbs--handover
                   '(("ws-one" (:arm :not-yet-adopted :value nil)))))))

(ert-deftest zettel-workspace-verbs-remote-control-unworded-arm-fails-loudly ()
  "A refusal arm with no wording is a contract breach, never silence."
  (should-error (zettel-workspace-verbs--remote-control-refusal-text
                 "ws-one" '(:arm :mystery :value nil))))

(ert-deftest zettel-workspace-verbs-remote-control-without-a-workspace-is-a-user-error ()
  "With no current workspace the command refuses before any wire call."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :none :shown nil))))
      (should-error (zettel-workspace-remote-control-toggle) :type 'user-error))
    (should-not (zettel-workspace-test-verbs--request :remote-control))))

(ert-deftest zettel-workspace-verbs-remote-control-in-a-pseudo-perspective-is-a-user-error ()
  "persp-mode's own perspective is not a workspace, so nothing is sent."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "main"))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :none :shown "main"))))
      (should-error (zettel-workspace-remote-control-toggle) :type 'user-error))
    (should-not (zettel-workspace-test-verbs--request :remote-control))))

(ert-deftest zettel-workspace-verbs-remote-control-toggle-is-interactive ()
  "The toggle is a command, so `SPC j C' can run it."
  (should (commandp #'zettel-workspace-remote-control-toggle)))

;;;; ---- SendBackloggedKeepalives (`SPC j R') ---------------------------------

(defun zettel-workspace-test-verbs--keepalive (name arm &optional value)
  "Return a decoded SendBackloggedKeepalivesWorkspace for NAME with outcome ARM."
  (list :workspace (list :id (concat "id-" name) :dir (concat "/work/" name))
        :outcome (list :arm arm :value value)))

(defun zettel-workspace-test-verbs--keepalives-answer (workspaces)
  "Return the answers alist for a SendBackloggedKeepalives success over WORKSPACES."
  (list (cons :backlogged-keepalives
              (list :response (list :arm :success :value (list :workspaces workspaces))))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-sends-the-empty-request ()
  "The command asks the daemon once, naming no workspace."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--keepalives-answer nil)
    (zettel-workspace-send-backlogged-keepalives)
    (should (assq :backlogged-keepalives zettel-workspace-test-verbs--sent))
    (should-not (zettel-workspace-test-verbs--request :backlogged-keepalives))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-counts-the-sent ()
  "Every workspace whose keep-alive went out is counted, not named."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--keepalives-answer
       (list (zettel-workspace-test-verbs--keepalive "alpha" :sent)
             (zettel-workspace-test-verbs--keepalive "beta" :sent)))
    (zettel-workspace-send-backlogged-keepalives)
    (should (zettel-workspace-test-verbs--messaged-p "keep-alive sent to 2 of 2 backlogged workspace(s)"))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-names-each-one-not-sent ()
  "A workspace whose keep-alive did not go out is named beside why."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--keepalives-answer
       (list (zettel-workspace-test-verbs--keepalive "alpha" :sent)
             (zettel-workspace-test-verbs--keepalive "beta" :not-running)))
    (zettel-workspace-send-backlogged-keepalives)
    (should (zettel-workspace-test-verbs--messaged-p
             "keep-alive sent to 1 of 2 backlogged workspace(s) · beta not running"))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-says-so-when-none-are-backlogged ()
  "An empty backlog is an answer, said in words."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--keepalives-answer nil)
    (zettel-workspace-send-backlogged-keepalives)
    (should (zettel-workspace-test-verbs--messaged-p "no backlogged workspaces to keep warm"))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-words-each-outcome ()
  "Each outcome the daemon names has its own words."
  (dolist (case `((:failed (:detail "stream closed") "failed (stream closed)")
                  (:skipped (:reason (:arm :busy :value (:detail "a turn is in flight")))
                            "skipped: a turn is in flight")
                  (:skipped (:reason (:arm :detached-work-live :value (:live-items 2)))
                            "skipped: 2 background item(s) running")
                  (:skipped (:reason (:arm :cache-lapsed :value (:lapsed-at-ms 1)))
                            "skipped: its cache already lapsed")))
    (should (equal (zettel-workspace-verbs--keepalive-outcome-text
                    (list :arm (nth 0 case) :value (nth 1 case)))
                   (nth 2 case)))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-unknown-outcome-fails-loudly ()
  "An outcome arm with no wording is a contract breach, never silence."
  (should-error (zettel-workspace-verbs--keepalive-outcome-text (list :arm :mystery :value nil))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-refusal-is-reported ()
  "An unreadable registry reaches the generic refusal report."
  (zettel-workspace-test-verbs--with
      '((:backlogged-keepalives
         . (:response (:arm :error
                       :value (:cause (:arm :registry-unreadable
                                       :value (:detail "database is locked")))))))
    (zettel-workspace-send-backlogged-keepalives)
    (should (zettel-workspace-test-verbs--messaged-p "send-backlogged-keepalives refused"))))

(ert-deftest zettel-workspace-verbs-backlogged-keepalives-transport-failure-is-loud ()
  "A daemon that does not answer is reported, never swallowed."
  (zettel-workspace-test-verbs--with
      '((:backlogged-keepalives . (:failure (:kind :unreachable :message "boom"))))
    (zettel-workspace-send-backlogged-keepalives)
    (should (zettel-workspace-test-verbs--messaged-p "send-backlogged-keepalives failed"))))

(ert-deftest zettel-workspace-verbs-roster-or-view-prefers-the-given-roster ()
  "A given roster is answered verbatim, whatever the view holds."
  (let ((zettel-workspace-roster-view '(:view t)))
    (should (equal (zettel-workspace-verbs--roster-or-view '(:given t)) '(:given t)))))

(ert-deftest zettel-workspace-verbs-roster-or-view-defaults-to-the-view ()
  "A nil roster answers `zettel-workspace-roster-view'."
  (let ((zettel-workspace-roster-view '(:view t)))
    (should (equal (zettel-workspace-verbs--roster-or-view nil) '(:view t)))))

(ert-deftest zettel-workspace-verbs-roster-or-view-is-nil-before-any-push ()
  "A nil roster before any push answers nil."
  (let ((zettel-workspace-roster-view nil))
    (should-not (zettel-workspace-verbs--roster-or-view nil))))

(ert-deftest zettel-workspace-verbs-hide-requests-no-switch-of-its-own ()
  "An accepted hide requests no switch: the daemon's landing is the only one."
  (zettel-workspace-test-verbs--with nil
    ;; Act.
    (zettel-workspace-verb-set-backlogged "ws-one" t)
    ;; Assert.
    (should-not zettel-workspace-test-verbs--switch-requests)))

(ert-deftest zettel-workspace-verbs-hide-records-that-the-daemon-owns-the-landing ()
  "An accepted hide records at INFO that the daemon lands the user."
  (zettel-workspace-test-verbs--with nil
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (ws fmt &rest args) (push (cons ws (zettel-workspace-log-site-render fmt args)) logged))))
        ;; Act.
        (zettel-workspace-verb-set-backlogged "ws-one" t))
      ;; Assert.
      (should (member '("ws-one" . "elisp.verbs.hide-landing ws=ws-one owner=daemon") logged)))))

(ert-deftest zettel-workspace-verbs-hide-refused-requests-no-switch ()
  "A refused hide leaves the frame where it is."
  (zettel-workspace-test-verbs--with
      '((:set-backlogged . (:response (:arm :error
                                   :value (:cause (:arm :unknown-workspace :value nil))))))
    ;; Act.
    (zettel-workspace-verb-set-backlogged "ws-one" t)
    ;; Assert.
    (should-not zettel-workspace-test-verbs--switch-requests)))

(ert-deftest zettel-workspace-verbs-show-lands-on-the-shown-workspace ()
  "An accepted show switches to the workspace brought back."
  (zettel-workspace-test-verbs--with nil
    ;; Act.
    (zettel-workspace-verb-set-backlogged "ws-one" nil)
    ;; Assert.
    (should (equal zettel-workspace-test-verbs--switch-requests '("ws-one")))))

(ert-deftest zettel-workspace-verbs-backlog-rows-lists-the-backlog-in-order ()
  "The backlog's rows, in the backlog's own order.
The backlogged list holds open workspaces only: a closed one is in the closed
list, so there is nothing to drop."
  ;; Arrange.
  (let* ((later (zettel-workspace-test-verbs--row
                 :workspace (list :workspace (zettel-workspace-test-verbs--ref "kid" "/tmp/k"))
                 :name (list :text "second")))
         (earlier (zettel-workspace-test-verbs--row :name (list :text "first")))
         (roster (zettel-workspace-test-verbs--roster nil nil nil (list earlier later))))
    ;; Act.
    (let ((rows (zettel-workspace-verbs--backlog-rows roster)))
      ;; Assert.
      (should (equal (mapcar #'zettel-workspace-roster-row-name rows) '("first" "second"))))))

(ert-deftest zettel-workspace-verbs-backlog-rows-reads-the-roster-view ()
  "With no ROSTER the backlogged rows come from `zettel-workspace-roster-view'."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil nil
                                        (list (zettel-workspace-test-verbs--row
                                               :name (list :text "hid"))))))
    ;; Act / Assert.
    (should (equal (mapcar #'zettel-workspace-roster-row-name (zettel-workspace-verbs--backlog-rows))
                   '("hid")))))

(ert-deftest zettel-workspace-verbs-show-backlogged-offers-row-names-shows-and-switches ()
  "`SPC TAB H' offers the backlogged workspaces by name, shows the pick by its ref
and switches to it.
A backlogged workspace the user is not on has no tab here, so nothing is
addressed by a tab name."
  ;; Arrange.
  (let* ((ref (zettel-workspace-test-verbs--ref "hid" "/tmp/h"))
         (backlogged (zettel-workspace-test-verbs--row
                  :workspace (list :workspace ref)
                  :name (list :text "hidden-one")))
         (zettel-workspace-roster-view (zettel-workspace-test-verbs--roster nil nil nil (list backlogged)))
         (offered nil))
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p candidates &rest _) (setq offered candidates) "hidden-one")))
        ;; Act.
        (zettel-workspace-show-backlogged-workspace)
        ;; Assert.
        (should (equal offered '("hidden-one")))
        (let ((request (zettel-workspace-test-verbs--request :set-backlogged)))
          (should (equal (plist-get request :workspace) ref))
          (should (eq (plist-get (plist-get request :visibility) :arm) :show)))
        (should (equal zettel-workspace-test-verbs--switch-requests (list ref)))))))

(ert-deftest zettel-workspace-verbs-show-backlogged-with-none-refuses-and-logs ()
  "`SPC TAB H' with nothing backlogged is a user error, recorded, and sends
nothing."
  ;; Arrange.
  (let ((zettel-workspace-roster-view (zettel-workspace-test-verbs--roster nil))
        (logged nil))
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logged)))
        ;; Act / Assert.
        (should-error (zettel-workspace-show-backlogged-workspace) :type 'user-error)
        (should (member "elisp.verbs.show-backlogged-none" logged))
        (should-not zettel-workspace-test-verbs--sent)
        (should-not zettel-workspace-test-verbs--switch-requests)))))

;;;; ---- SwapWorkspaces ----

(defmacro zettel-workspace-test-verbs--with-two-refs (&rest body)
  "Run BODY with `ws-one' and `ws-two' resolving to two distinct refs."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'zettel-workspace-host-ref)
              (lambda (ws) (zettel-workspace-test-verbs--ref (concat "id-" ws) (concat "/w/" ws)))))
     ,@body))

(ert-deftest zettel-workspace-verbs-swap-carries-both-refs ()
  "SwapWorkspaces names the two workspaces to swap by ref."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-swap "ws-one" "ws-two")
      ;; Assert.
      (let ((request (zettel-workspace-test-verbs--request :swap)))
        (should (equal (plist-get request :workspace) (zettel-workspace-test-verbs--ref "id-ws-one" "/w/ws-one")))
        (should (equal (plist-get request :target) (zettel-workspace-test-verbs--ref "id-ws-two" "/w/ws-two")))))))

(ert-deftest zettel-workspace-verbs-swap-success-says-so ()
  "A swap the daemon made is reported to the user."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-swap "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "swapped ws-one with ws-two")))))

(ert-deftest zettel-workspace-verbs-swap-refusals-take-the-generic-path ()
  "A refused swap is reported by the generic refusal path."
  (zettel-workspace-test-verbs--with
      '((:swap . (:response (:arm :error :value (:cause (:arm :unknown-workspace
                                                              :value (:workspace (:id "id-ws-two" :dir "/w/ws-two"))))))))
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-swap "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "swap refused: unknown-workspace")))))

;;;; ---- No tab to take: the answer a swap or a move may get ----

(ert-deftest zettel-workspace-verbs-no-tab-to-take-claims-the-two-arms ()
  "`other_repository' and `not_siblings' are claimed; any other arm is not."
  (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore)
            ((symbol-function 'message) #'ignore))
    (should (zettel-workspace-verbs--no-tab-to-take "move" "a" "b" '(:cause (:arm :other-repository :value nil))))
    (should (zettel-workspace-verbs--no-tab-to-take "move" "a" "b" '(:cause (:arm :not-siblings :value nil))))
    (should-not (zettel-workspace-verbs--no-tab-to-take "move" "a" "b" '(:cause (:arm :unknown-workspace :value nil))))))

(ert-deftest zettel-workspace-verbs-no-tab-to-take-records-under-its-gestures-word ()
  "The record names the gesture, so a swap's and a move's are told apart."
  (let (infos)
    (cl-letf (((symbol-function 'zettel-workspace--emit-info)
               (zettel-workspace-test--record-into infos))
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-verbs--no-tab-to-take "swap" "a" "b" '(:cause (:arm :other-repository :value nil))))
    (should (equal infos '("elisp.verbs.swap-no-tab ws=a target=b arm=:other-repository")))))

(ert-deftest zettel-workspace-verbs-swap-to-another-repository-is-said-in-words ()
  "An `other_repository' answer to a swap names why the tab cannot be taken."
  (zettel-workspace-test-verbs--with
      '((:swap . (:response (:arm :error :value (:cause (:arm :other-repository :value nil))))))
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-swap "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "ws-one and ws-two are in different repositories")))))

(ert-deftest zettel-workspace-verbs-tab-slot-verbs-share-the-no-tab-answer ()
  "The swap and the move both answer no tab to take through one helper."
  (dolist (verb '(zettel-workspace-verb-swap zettel-workspace-verb-move))
    (should (string-match-p "zettel-workspace-verbs--no-tab-to-take" (format "%S" (symbol-function verb))))))

;;;; ---- MoveWorkspace ----

(ert-deftest zettel-workspace-verbs-move-carries-both-refs ()
  "MoveWorkspace names the moved workspace and the target by ref."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-move "ws-one" "ws-two")
      ;; Assert.
      (let ((request (zettel-workspace-test-verbs--request :move)))
        (should (equal (plist-get request :workspace) (zettel-workspace-test-verbs--ref "id-ws-one" "/w/ws-one")))
        (should (equal (plist-get request :target) (zettel-workspace-test-verbs--ref "id-ws-two" "/w/ws-two")))))))

(ert-deftest zettel-workspace-verbs-move-success-says-so ()
  "A move the daemon made is reported to the user."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-move "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "moved ws-one onto ws-two's tab")))))

(ert-deftest zettel-workspace-verbs-move-to-another-repository-is-said-in-words-at-info ()
  "An `other_repository' answer is an answer: said in words and recorded at INFO."
  (let (infos warns)
    (zettel-workspace-test-verbs--with
        '((:move . (:response (:arm :error :value (:cause (:arm :other-repository :value nil))))))
      (zettel-workspace-test-verbs--with-two-refs
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into infos))
                  ((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into warns)))
          ;; Act.
          (zettel-workspace-verb-move "ws-one" "ws-two")
          ;; Assert.
          (should (zettel-workspace-test-verbs--messaged-p "ws-one and ws-two are in different repositories")))))
    (should (member "elisp.verbs.move-no-tab ws=ws-one target=ws-two arm=:other-repository" infos))
    (should-not warns)))

(ert-deftest zettel-workspace-verbs-move-to-a-non-sibling-is-said-in-words ()
  "A `not_siblings' answer names why the tab cannot be taken."
  (zettel-workspace-test-verbs--with
      '((:move . (:response (:arm :error :value (:cause (:arm :not-siblings :value nil))))))
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-move "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "ws-one and ws-two are not siblings")))))

(ert-deftest zettel-workspace-verbs-move-other-refusals-take-the-generic-path ()
  "Any other refused move is reported by the generic refusal path."
  (zettel-workspace-test-verbs--with
      '((:move . (:response (:arm :error :value (:cause (:arm :unknown-workspace
                                                              :value (:workspace (:id "id-ws-two" :dir "/w/ws-two"))))))))
    (zettel-workspace-test-verbs--with-two-refs
      ;; Act.
      (zettel-workspace-verb-move "ws-one" "ws-two")
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "move refused: unknown-workspace")))))

;;;; ---- Ack handling: one test per outcome ----

(ert-deftest zettel-workspace-verbs-finish-success-tears-the-tab-down ()
  "A finish answered `finished' proceeds with the view teardown."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (zettel-workspace-verb-finish "ws-one" :delivered)
    (should (equal zettel-workspace-test-verbs--torn-down '("ws-one")))))

(ert-deftest zettel-workspace-verbs-finish-answered-a-landings-outcome-keeps-the-tab ()
  "A delivered finish answered `queued' is a breach: recorded at ERROR and
said, the tab left in place."
  (let ((zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal))
        errors)
    (zettel-workspace-test-verbs--with
        '((:finish . (:response (:arm :success :value (:outcome (:arm :queued :value nil))))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-verb-finish "ws-one" :delivered))
      ;; Assert
      (should-not zettel-workspace-test-verbs--torn-down)
      (should (cl-some (lambda (e) (string-match-p "elisp.verbs.finish-unexpected-outcome ws=ws-one" e)) errors))
      (should (zettel-workspace-test-verbs--messaged-p "finish of ws-one answered :queued, not finished"))
      (should-not (zettel-workspace--log-workspace-departing-p "ws-one")))))

;;;; ---- A finish over unfinished work ------------------------------------

(defconst zettel-workspace-test-verbs--blocked
  '(:arm :blocked :value (:turn-in-flight nil :live-work 2 :merge-queued nil
                          :summary "2 agents are live"))
  "A `blocked' cause carrying the daemon\='s sentence.")

(defconst zettel-workspace-test-verbs--uncommitted
  '(:arm :uncommitted-changes :value (:dir "/w/one" :detail "M a.el"))
  "An `uncommitted_changes' cause.")

(defconst zettel-workspace-test-verbs--landing
  '(:arm :has-open-children :value (:parent (:id "p" :dir "/w/parent")
                                    :children nil
                                    :landing-into ((:id "l" :dir "/w/l"))))
  "The refusal of a de-parenting finish for a merge landing into it.")

(defun zettel-workspace-test-verbs--finish-over (cause answer &optional children forced-cause)
  "Finish \"ws-one\" refused for CAUSE, answering the y/n question with ANSWER.
CHILDREN is the finish\='s.  A forced finish is answered FORCED-CAUSE, and
succeeds when that is nil.  Return (VALUES PROMPTS): each sent finish\='s
outcome value, and each question asked."
  (let (sent prompts)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt prompts) answer))
              ((symbol-function 'zettel-workspace-rpc-finish-workspace)
               (lambda (_conn request &rest keys)
                 (let* ((value (plist-get (plist-get request :outcome) :value))
                        (refusal (if (plist-get value :force) forced-cause cause)))
                   (push value sent)
                   (funcall (plist-get keys :on-response)
                            (if refusal
                                (list :arm :error :value (list :cause refusal))
                              '(:arm :success :value (:outcome (:arm :finished :value nil)))))))))
      (zettel-workspace-verb-finish "ws-one" :delivered children))
    (list (nreverse sent) (nreverse prompts))))

(ert-deftest zettel-workspace-verbs-finish-blocked-asks-to-close-anyway ()
  "A blocked finish asks y/n, saying what is unfinished."
  (zettel-workspace-test-verbs--with nil
    (should (equal (cadr (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--blocked nil))
                   '("Workspace ws-one has unfinished work (2 agents are live). Close anyway? ")))))

(ert-deftest zettel-workspace-verbs-finish-blocked-empty-summary-names-the-footer ()
  "With no composed sentence the question sends the user to the footer."
  (zettel-workspace-test-verbs--with nil
    (should (equal (cadr (zettel-workspace-test-verbs--finish-over '(:arm :blocked :value nil) nil))
                   '("Workspace ws-one has unfinished work (see the workspace footer). Close anyway? ")))))

(ert-deftest zettel-workspace-verbs-finish-blocked-declined-leaves-the-tab ()
  "Answering no sends nothing more, keeps the tab and says so."
  (zettel-workspace-test-verbs--with nil
    (should (equal (car (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--blocked nil))
                   '((:stand nil))))
    (should-not zettel-workspace-test-verbs--torn-down)
    (should (zettel-workspace-test-verbs--messaged-p "zettel: ws-one stays open"))))

(ert-deftest zettel-workspace-verbs-finish-blocked-accepted-forces-and-closes ()
  "Answering yes asks again with force, and the tab goes."
  (zettel-workspace-test-verbs--with nil
    (should (equal (car (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--blocked t))
                   '((:stand nil) (:stand nil :force t))))
    (should (equal zettel-workspace-test-verbs--torn-down '("ws-one")))))

(ert-deftest zettel-workspace-verbs-finish-forced-and-still-blocked-asks-no-more ()
  "A forced finish still refused echoes why, asks nothing again and keeps the tab."
  (zettel-workspace-test-verbs--with nil
    (let ((result (zettel-workspace-test-verbs--finish-over
                   zettel-workspace-test-verbs--blocked t nil zettel-workspace-test-verbs--blocked)))
      (should (= (length (cadr result)) 1))
      (should (= (length (car result)) 2)))
    (should (zettel-workspace-test-verbs--messaged-p "finish blocked -- 2 agents are live"))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-finish-uncommitted-changes-asks-and-forces ()
  "Uncommitted changes ask y/n, naming that they are deleted, and yes forces."
  (zettel-workspace-test-verbs--with nil
    (should (equal (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--uncommitted t)
                   '(((:stand nil) (:stand nil :force t))
                     ("Workspace ws-one has unfinished work (uncommitted changes, which are deleted). Close anyway? "))))
    (should (equal zettel-workspace-test-verbs--torn-down '("ws-one")))))

(ert-deftest zettel-workspace-verbs-finish-deparenting-refused-for-landing-merges-asks-and-forces ()
  "A de-parenting finish refused for merges landing into it asks, and yes forces
it."
  (zettel-workspace-test-verbs--with nil
    (let ((result (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--landing t :deparent)))
      (should (equal (car result) '((:stand nil :deparent-children t)
                                    (:stand nil :deparent-children t :force t))))
      (should (string-match-p "merges queued into it by .+ are discarded" (car (cadr result)))))
    (should (equal zettel-workspace-test-verbs--torn-down '("ws-one")))))

(ert-deftest zettel-workspace-verbs-finish-forced-over-a-deploying-merge-says-so ()
  "A forced de-parenting finish still refused for a landing merge asks no more."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--finish-over zettel-workspace-test-verbs--landing t :deparent
                                        zettel-workspace-test-verbs--landing)
    (should (zettel-workspace-test-verbs--messaged-p "are deploying"))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-finish-repository-lead-is-a-family-answer ()
  "A finish of a repository's lead is worded as the family rule it is."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :repository-lead :value nil))))))
    (zettel-workspace-verb-finish "ws-one" :delivered)
    (should (zettel-workspace-test-verbs--messaged-p
             "finish refused: this is the repository's lead, which always stays open"))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-finish-transport-failure-leaves-the-tab ()
  "Nobody answering is not permission to tear the tab down."
  (zettel-workspace-test-verbs--with '((:finish . (:failure (:kind :transport))))
    (zettel-workspace-verb-finish "ws-one" :delivered)
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-kill-success-keeps-the-tab ()
  "A kill ends the session only: its success leaves the tab standing."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-kill "ws-one")
    (should-not zettel-workspace-test-verbs--torn-down)))

;;;; ---- Kill: the session's end arrives on the channel ----

(ert-deftest zettel-workspace-verbs-an-accepted-kill-keeps-the-tab ()
  "The daemon's `accepted' ack leaves the tab standing: the workspace stays open."
  (zettel-workspace-test-verbs--with '((:kill . (:response (:arm :accepted :value (:op-id "op")))))
    ;; Act
    (zettel-workspace-verb-kill "ws-one")
    ;; Assert
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-an-accepted-kill-awaits-its-end-on-the-channel ()
  "The op stays registered after the ack: its end arrives on the channel."
  (zettel-workspace-test-verbs--with '((:kill . (:response (:arm :accepted :value (:op-id "op")))))
    (zettel-workspace-verb-kill "ws-one")
    (should (gethash (plist-get (zettel-workspace-test-verbs--request :kill) :op-id)
                     zettel-workspace-mutation-progress--pending))))

(ert-deftest zettel-workspace-verbs-a-failed-kill-is-recorded-and-echoed ()
  "A kill that failed after its ack is an ERROR and an echo; the tab stays."
  (zettel-workspace-test-verbs--with '((:kill . (:response (:arm :accepted :value (:op-id "op")))))
    (zettel-workspace-verb-kill "ws-one")
    (let ((op-id (plist-get (zettel-workspace-test-verbs--request :kill) :op-id))
          errors)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        ;; Act
        (zettel-workspace-mutation-progress-handle
         (list :op-id op-id
               :event '(:arm :kill :value (:arm :failed :value (:internal "could not stop"))))))
      ;; Assert
      (should (cl-some (lambda (e) (string-match-p "elisp.verbs.kill-failed ws=ws-one" e)) errors))
      (should (zettel-workspace-test-verbs--messaged-p "kill of ws-one FAILED: could not stop"))
      (should-not zettel-workspace-test-verbs--torn-down))))

(ert-deftest zettel-workspace-verbs-a-refused-kill-forgets-its-op-and-keeps-the-tab ()
  "A synchronous refusal ends the op: nothing will be pushed for it."
  (zettel-workspace-test-verbs--with
      '((:kill . (:response (:arm :error :value (:cause (:arm :unknown-workspace :value nil))))))
    (zettel-workspace-verb-kill "ws-one")
    (should-not (gethash (plist-get (zettel-workspace-test-verbs--request :kill) :op-id)
                         zettel-workspace-mutation-progress--pending))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-an-unanswered-kill-forgets-its-op-and-keeps-the-tab ()
  "Nobody answering ends the op too."
  (zettel-workspace-test-verbs--with '((:kill . (:failure (:kind :transport))))
    (zettel-workspace-verb-kill "ws-one")
    (should-not (gethash (plist-get (zettel-workspace-test-verbs--request :kill) :op-id)
                         zettel-workspace-mutation-progress--pending))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-land-success-says-enqueued-only ()
  "A landing's success means ENQUEUED; Emacs holds no further deploy state."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-land "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "deploy enqueued"))
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-error-arm-does-not-tear-the-tab-down ()
  "A daemon-authored refusal changes no editor state."
  (zettel-workspace-test-verbs--with
      '((:kill . (:response (:arm :error
                             :value (:cause (:arm :unknown-workspace :value nil))))))
    (zettel-workspace-verb-kill "ws-one")
    (should-not zettel-workspace-test-verbs--torn-down)))

;;;; ---- Arm-generic refusal handling ----
;;
;; Every `<Rpc>Error' spells its refusal as a `cause' oneof whose ARM IS THE
;; REASON, so the handling is generic over the arm rather than a table this
;; file would have to keep in step with the contract.

(ert-deftest zettel-workspace-verbs-refusal-names-the-arm ()
  "A refusal draws the arm keyword, whatever arm the daemon chose."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :already-queued :value nil))))))
    (zettel-workspace-verb-land "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "land refused: already-queued"))))

(ert-deftest zettel-workspace-verbs-refusal-draws-an-unmodelled-arm-too ()
  "An arm this file has never heard of still reaches the user by name.
The point of arm-generic handling: a new refusal arm works the day the
daemon starts sending it, with no table to update here."
  (zettel-workspace-test-verbs--with
      '((:restart . (:response (:arm :error
                                :value (:cause (:arm :some-future-arm :value nil))))))
    (zettel-workspace-verb-restart "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "restart refused: some-future-arm"))))

(ert-deftest zettel-workspace-verbs-refusal-carries-the-arms-own-fields ()
  "Fields living inside the arm are drawn beside it."
  (zettel-workspace-test-verbs--with
      '((:kill . (:response (:arm :error
                             :value (:cause (:arm :workspace-ref-mismatch
                                             :value (:registry-dir "/tmp/real")))))))
    (zettel-workspace-verb-kill "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "/tmp/real"))))

(ert-deftest zettel-workspace-verbs-open-vendor-start-failure-names-the-arm ()
  "An open refused because the VENDOR would not start names that arm."
  (zettel-workspace-test-verbs--with
      '((:open . (:response (:arm :error
                            :value (:cause (:arm :vendor-start-failed
                                            :value (:detail "the sdk threw")))))))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "open refused: vendor-start-failed"))))

(ert-deftest zettel-workspace-verbs-open-vendor-start-failure-echoes-the-detail ()
  "The shim's own account is the user's only lead, so it is drawn too."
  (zettel-workspace-test-verbs--with
      '((:open . (:response (:arm :error
                            :value (:cause (:arm :vendor-start-failed
                                            :value (:detail "the sdk threw")))))))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "the sdk threw"))))

(defconst zettel-workspace-test-verbs--unrestorable-refusal
  '((:open . (:response (:arm :error
                         :value (:cause (:arm :worktree-unrestorable
                                         :value (:dir "/tmp/gone" :branch "feature/gone"
                                                 :detail "the workspace's directory /tmp/gone is gone and its branch feature/gone no longer exists in /tmp/repo; there is nothing to restore it from")))))))
  "An OpenWorkspace refusal for a row with nothing left to restore from.")

(ert-deftest zettel-workspace-verbs-open-unrestorable-draws-the-daemons-sentence ()
  "An unrestorable row is drawn as the daemon's own sentence, not an arm keyword."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--unrestorable-refusal
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/gone"))
    (should (zettel-workspace-test-verbs--messaged-p
             "open refused: the workspace's directory /tmp/gone is gone and its branch feature/gone no longer exists"))))

(ert-deftest zettel-workspace-verbs-open-unrestorable-is-recorded-at-info ()
  "A user picking an unrestorable row is an ordinary answer: INFO, never WARN or
ERROR."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--unrestorable-refusal
    (let (infos faults)
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos))
                ((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into faults))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into faults)))
        (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/gone")))
      (should (cl-some (lambda (m) (string-prefix-p "elisp.verbs.open-unrestorable" m)) infos))
      (should-not (cl-some (lambda (m) (string-match-p "unrestorable\\|-refused" m)) faults)))))

(defun zettel-workspace-test-verbs--lock-holder-refusal (how)
  "An OpenWorkspace refusal whose lock holder /b/shim-lock failed as HOW."
  `((:open . (:response (:arm :error
                          :value (:cause (:arm :lock-holder-unavailable
                                          :value (:failure (:binary "/b/shim-lock" :how ,how)))))))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-says-the-helper-failed ()
  "An open refused because the shim's lock helper failed names the helper."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :spawn-failed :value (:os-error "spawn ENOENT")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "the shim's lock helper /b/shim-lock could not be spawned"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-echoes-the-os-error ()
  "The OS error is the user's lead to the broken binary, so it is drawn too."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :spawn-failed :value (:os-error "spawn ENOENT")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p ": spawn ENOENT;"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-states-the-exit-code ()
  "A holder that exited is drawn with its code and stderr."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :exited :value (:code 1 :stderr "EACCES")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "exited with code 1 before taking the lock (EACCES)"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-states-the-signal ()
  "A holder a signal killed is drawn with the signal."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :signaled :value (:signal "SIGSEGV" :stderr "")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "was killed by SIGSEGV before taking the lock;"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-states-the-line ()
  "A holder that answered the wrong line is drawn with that line."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :misanswered :value (:line "ok")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "answered \"ok\" instead of \"locked\" and was killed"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-states-the-bound ()
  "A holder that never answered is drawn with the bound the shim waited."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :silent :value (:timeout-ms 5000)))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "gave no \"locked\" answer within 5000 ms and was killed"))))

(ert-deftest zettel-workspace-verbs-open-lock-holder-unavailable-denies-an-owner ()
  "The refusal must never read as another process owning the conversation."
  (zettel-workspace-test-verbs--with
      (zettel-workspace-test-verbs--lock-holder-refusal '(:arm :exited :value (:code 1 :stderr "")))
    (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "closed-id" "/tmp/closed"))
    (should (zettel-workspace-test-verbs--messaged-p "no other process owns this conversation"))))

(ert-deftest zettel-workspace-verbs-empty-arm-draws-no-empty-fields ()
  "An empty arm is its own whole assertion and renders no trailing payload."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :already-deploying :value nil))))))
    (zettel-workspace-verb-land "ws-one")
    (should (zettel-workspace-test-verbs--messaged-p "land refused: already-deploying"))
    (should-not (zettel-workspace-test-verbs--messaged-p "already-deploying ("))))

(ert-deftest zettel-workspace-verbs-transferring-away-goes-to-the-handover ()
  "`transferring_away' is the handover's ordering, not a user-facing failure."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :transferring-away
                                              :value (:address "127.0.0.1:9999")))))))
    (zettel-workspace-verb-land "ws-one")
    (should (equal (length zettel-workspace-test-verbs--handover) 1))
    (should (equal (car (car zettel-workspace-test-verbs--handover)) "ws-one"))
    (should (equal (plist-get (nth 1 (car zettel-workspace-test-verbs--handover)) :value)
                   '(:address "127.0.0.1:9999")))))

(ert-deftest zettel-workspace-verbs-transferring-away-draws-nothing ()
  "The rollout it belongs to is supposed to be invisible, so it is silent."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :transferring-away
                                              :value (:address "127.0.0.1:9999")))))))
    (zettel-workspace-verb-land "ws-one")
    (should-not (zettel-workspace-test-verbs--messaged-p "refused"))))

(ert-deftest zettel-workspace-verbs-not-yet-adopted-goes-to-the-handover ()
  "`not_yet_adopted' is the successor's own too-early refusal, also silent."
  (zettel-workspace-test-verbs--with
      '((:kill . (:response (:arm :error
                             :value (:cause (:arm :not-yet-adopted :value nil))))))
    (zettel-workspace-verb-kill "ws-one")
    (should (equal (length zettel-workspace-test-verbs--handover) 1))
    (should-not (zettel-workspace-test-verbs--messaged-p "refused"))))

(ert-deftest zettel-workspace-verbs-handover-refusal-changes-no-editor-state ()
  "A handover refusal is not a finish: the tab stays where it is."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :not-yet-adopted :value nil))))))
    (zettel-workspace-verb-finish "ws-one" :delivered)
    (should-not zettel-workspace-test-verbs--torn-down)))

(ert-deftest zettel-workspace-verbs-finish-non-blocked-arm-falls-through ()
  "A finish claims only `blocked' and `uncommitted_changes'; every other arm
gets the generic report."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :error
                              :value (:cause (:arm :unknown-workspace :value nil))))))
    (zettel-workspace-verb-finish "ws-one" :delivered)
    (should (zettel-workspace-test-verbs--messaged-p "finish refused: unknown-workspace"))
    (should-not zettel-workspace-test-verbs--torn-down)))

(defun zettel-workspace-test-verbs--close-all (tab-of-child)
  "Finish \"ws-one\" abandoned, answering a to the question about its one child.
TAB-OF-CHILD is the child\='s tab, nil for none.  The daemon refuses the
first finish for the open child and finishes every later one.  Return the
\(ID OUTCOME) of every finish sent, in order."
  (let ((sent nil))
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?a))
              ((symbol-function 'zettel-workspace--ws-by-ref-id)
               (lambda (id) (and (equal id "c") tab-of-child)))
              ((symbol-function 'zettel-workspace-rpc-finish-workspace)
               (lambda (_conn request &rest keys)
                 (push (list (plist-get (plist-get request :workspace) :id)
                             (plist-get (plist-get request :outcome) :arm))
                       sent)
                 (funcall (plist-get keys :on-response)
                          (if (cdr sent)
                              '(:arm :success :value (:outcome (:arm :finished :value nil)))
                            '(:arm :error
                              :value (:cause (:arm :has-open-children
                                              :value (:parent (:id "p" :dir "/w/parent")
                                                      :children ((:id "c" :dir "/w/kid"))
                                                      :landing-into nil)))))))))
      (zettel-workspace-verb-finish "ws-one" :abandoned))
    (nreverse sent)))

(ert-deftest zettel-workspace-verbs-finish-close-all-finishes-the-child-then-the-parent ()
  "Close all finishes the child by its ref, with the same outcome, then the
parent, and tears each one\='s tab down."
  (zettel-workspace-test-verbs--with nil
    (let* ((parent (plist-get (zettel-workspace-verbs--ref "ws-one") :id))
           (sent (zettel-workspace-test-verbs--close-all "kid-tab")))
      (should (equal sent (list (list parent :abandoned) '("c" :abandoned) (list parent :abandoned))))
      (should (equal (reverse zettel-workspace-test-verbs--torn-down) '("kid-tab" "ws-one"))))))

(ert-deftest zettel-workspace-verbs-finish-close-all-finishes-a-child-with-no-tab ()
  "Close all finishes a child this editor holds no tab for, which tears no tab
of its own down, and the parent goes after it."
  (zettel-workspace-test-verbs--with nil
    (let* ((parent (plist-get (zettel-workspace-verbs--ref "ws-one") :id))
           (sent (zettel-workspace-test-verbs--close-all nil)))
      (should (equal sent (list (list parent :abandoned) '("c" :abandoned) (list parent :abandoned))))
      (should (equal zettel-workspace-test-verbs--torn-down '("ws-one"))))))

(ert-deftest zettel-workspace-verbs-create-refusal-names-its-arm ()
  "A create refusal reports the daemon's own reason, e.g. an unknown repo."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :unknown-repository :value nil))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the daemon refused it: unknown-repository"))))

(ert-deftest zettel-workspace-verbs-create-one-shot-policy-missing-names-the-directory ()
  "A one-shot refused for want of a repository policy names the directory the
user must write.  EMACS NEVER LOOKS AT THE FILESYSTEM FOR THIS: the daemon
detects the absence and Emacs draws the refusal it sent."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :one-shot-policy-missing
                                               :value (:repository-root "/src/p"
                                                       :policy-dir "/src/p/.zettel/prompts"
                                                       :missing-files ("oneshot-completion-directive.md"))))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :one-shot
                            :prompt "ship it")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: /src/p states no one-shot policy -- write oneshot-completion-directive.md in /src/p/.zettel/prompts"))))

(ert-deftest zettel-workspace-verbs-create-one-shot-policy-missing-is-recorded-as-an-error ()
  "The refusal is a FAILED create and is recorded at the ERROR rung (owner
ruling, 2026-09-27), which is what a durable sweep for failed creates reads."
  (let (levels)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws level &rest _) (push level levels))))
      (zettel-workspace-test-verbs--with
          '((:create . (:response (:arm :error
                                   :value (:cause (:arm :one-shot-policy-missing
                                                   :value (:repository-root "/src/p"
                                                           :policy-dir "/src/p/.zettel/prompts"
                                                           :missing-files nil)))))))
        (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :one-shot
                                :prompt "ship it")))
    (should (member "error" levels))))

(ert-deftest zettel-workspace-verbs-create-one-shot-policy-missing-with-no-files-names-the-directory-alone ()
  "With no file list the directory is still the answer, and no empty list is
drawn beside it."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :one-shot-policy-missing
                                               :value (:repository-root "/src/p"
                                                       :policy-dir "/src/p/.zettel/prompts"
                                                       :missing-files nil)))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :one-shot
                            :prompt "ship it")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: /src/p states no one-shot policy -- write /src/p/.zettel/prompts"))))

(ert-deftest zettel-workspace-verbs-create-other-refusals-still-fall-through ()
  "The one-shot policy handler CLAIMS only its own arm; every other create
refusal still reaches the generic reporting."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :unknown-owner
                                               :value (:owner (:id "gone" :dir "/w/gone"))))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the daemon refused it: unknown-owner"))))

(ert-deftest zettel-workspace-verbs-create-temporary-repository-names-the-folder ()
  "A create refused for a temporary repository names the folder and why."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :inside-temporary-directory
                                               :value (:dir "/private/tmp/scratch"
                                                       :temporary-root "/private/tmp")))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: /private/tmp/scratch is inside the temporary directory /private/tmp; Zettel does not register temporary folders"))))

(ert-deftest zettel-workspace-verbs-register-refusal-sentence-falls-through-an-unknown-arm ()
  "A RegisterWorkspace arm with no sentence is named by keyword, never dropped."
  (should (equal (zettel-workspace-verbs-register-refusal-sentence
                  "/w/x" '(:cause (:arm :some-new-arm :value nil)))
                 "the daemon refused /w/x: some-new-arm")))

;; A SUPPLIED NAME THAT BREAKS THE NAMING RULE: one case per rule, plus the
;; empty-component wording and the streamed form the incident took.

(defun zettel-workspace-test-verbs--invalid-name-refusal (name component rule)
  "A decoded `invalid_name' refusal of NAME at COMPONENT under RULE."
  (list :cause (list :arm :invalid-name
                     :value (list :name name :component component :rule rule))))

(ert-deftest zettel-workspace-verbs-create-invalid-name-slug-names-the-last-part ()
  "A name whose last part is not a slug quotes the name, the part and the rule."
  (zettel-workspace-test-verbs--with
      (list (cons :create (list :response (list :arm :error
                                                :value (zettel-workspace-test-verbs--invalid-name-refusal
                                                        "let's look" "let's look" :slug)))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "let's look")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the name \"let's look\" is not a workspace name: its last part \"let's look\" must be lowercase words joined by single hyphens, like fix-login"))))

(ert-deftest zettel-workspace-verbs-create-invalid-name-prefix-names-the-prefix ()
  "A name whose prefix is not letters and digits quotes that prefix."
  (zettel-workspace-test-verbs--with
      (list (cons :create (list :response (list :arm :error
                                                :value (zettel-workspace-test-verbs--invalid-name-refusal
                                                        "a b/fix" "a b" :prefix)))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "a b/fix")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the name \"a b/fix\" is not a workspace name: its prefix \"a b\" must be letters and digits joined by single . _ or -"))))

(ert-deftest zettel-workspace-verbs-create-invalid-name-reserved-names-the-standing-name ()
  "A name ending in a standing workspace's name says the name is Zettel's."
  (zettel-workspace-test-verbs--with
      (list (cons :create (list :response (list :arm :error
                                                :value (zettel-workspace-test-verbs--invalid-name-refusal
                                                        "fix/prod-mediator" "prod-mediator" :reserved)))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "fix/prod-mediator")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the name \"fix/prod-mediator\" is not a workspace name: \"prod-mediator\" is the name Zettel keeps for its own standing workspace"))))

(ert-deftest zettel-workspace-verbs-create-invalid-name-empty-part-says-so ()
  "An empty part between slashes is named as such, not quoted as \"\"."
  (zettel-workspace-test-verbs--with
      (list (cons :create (list :response (list :arm :error
                                                :value (zettel-workspace-test-verbs--invalid-name-refusal
                                                        "ABC//fix" "" :prefix)))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "ABC//fix")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the name \"ABC//fix\" is not a workspace name: it has an empty part between slashes"))))

(ert-deftest zettel-workspace-verbs-create-streamed-invalid-name-reaches-the-minibuffer ()
  "The incident's shape: the refusal arrives LATER on the progress stream
and is echoed as the create's failure."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :accepted :value nil))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "Fix It")
    (zettel-workspace-mutation-progress-handle
     (list :op-id (plist-get (zettel-workspace-test-verbs--request :create) :op-id)
           :event (list :arm :create
                        :value (list :arm :failed
                                     :value (list :arm :refusal
                                                  :value (zettel-workspace-test-verbs--invalid-name-refusal
                                                          "Fix It" "Fix It" :slug))))))
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the name \"Fix It\" is not a workspace name"))))

(ert-deftest zettel-workspace-verbs-create-held-for-the-network-waits-then-is-created ()
  "A create held for the network is drawn as waiting, never as FAILED, and its
later creation is drawn as any async create's is."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :accepted :value (:op-id "op" :joined nil)))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (let ((op-id (plist-get (zettel-workspace-test-verbs--request :create) :op-id)))
      (zettel-workspace-mutation-progress-handle
       (list :op-id op-id :event (list :arm :create
                                       :value '(:arm :waiting-for-network :value (:create (:id "create-1"))))))
      (should (zettel-workspace-test-verbs--messaged-p
               "zettel: creating workspace: no network, so it waits"))
      (should-not (zettel-workspace-test-verbs--messaged-p "FAILED"))
      (zettel-workspace-mutation-progress-handle
       (list :op-id op-id :event (list :arm :create
                                       :value '(:arm :succeeded
                                                :value (:workspace (:id "w" :dir "/d") :name "minted")))))
      (should (zettel-workspace-test-verbs--messaged-p "zettel: workspace created: minted")))))

(ert-deftest zettel-workspace-verbs-create-joined-ack-says-it-joined ()
  "An ack that joined an identical pending create says so, not merely accepted."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :accepted
                               :value (:op-id "op" :joined (:create (:id "create-1")))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: creating workspace: an identical create is already under way, and this request joined it"))))

(ert-deftest zettel-workspace-verbs-create-naming-failed-names-the-cause ()
  "A create refused because the workspace could not be named states the cause
the daemon read off the failure."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :naming-failed
                                               :value (:model "haiku" :cause "timeout"
                                                       :attempts 2 :answer "")))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the workspace could not be named (timeout, 2 attempts)"))))

(ert-deftest zettel-workspace-verbs-create-naming-failed-quotes-the-model-s-answer ()
  "An INVALID answer is drawn, because it is what says whether to retry or to
supply a name by hand."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :naming-failed
                                               :value (:model "haiku" :cause "invalid_answer"
                                                       :attempts 2 :answer "Fix The Login")))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (should (zettel-workspace-test-verbs--messaged-p "the model answered \"Fix The Login\""))))

(ert-deftest zettel-workspace-verbs-create-naming-failed-is-recorded-as-an-error ()
  "The refusal is a FAILED create and is recorded at the ERROR rung (owner
ruling, 2026-09-27), never only as a warning."
  (let (levels)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws level &rest _) (push level levels))))
      (zettel-workspace-test-verbs--with
          '((:create . (:response (:arm :error
                                   :value (:cause (:arm :naming-failed
                                                   :value (:model "haiku" :cause "timeout"
                                                           :attempts 2 :answer "")))))))
        (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                                :initial-prompt "fix the flaky login test")))
    (should (member "error" levels))))

(ert-deftest zettel-workspace-verbs-create-streamed-naming-failed-reaches-the-minibuffer ()
  "The incident's shape: a naming refusal that arrives LATER on the progress
stream is echoed as the create's failure, not left as a *Messages* warning."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :accepted :value nil))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :owner (zettel-workspace-test-verbs--ref) :fork-of (zettel-workspace-test-verbs--ref))
    (zettel-workspace-mutation-progress-handle
     (list :op-id (plist-get (zettel-workspace-test-verbs--request :create) :op-id)
           :event (list :arm :create
                        :value (list :arm :failed
                                     :value (list :arm :refusal
                                                  :value '(:cause (:arm :naming-failed
                                                                   :value (:cause "invalid_answer" :attempts 2
                                                                           :answer "Describe the work"))))))))
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation FAILED: the workspace could not be named (invalid_answer, 2 attempts)"))))

(ert-deftest zettel-workspace-verbs-create-handover-refusal-is-not-a-failure ()
  "A handover arm is the rollout's ordering: it goes to the handover and is
never echoed as a failed create."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error
                               :value (:cause (:arm :not-yet-adopted :value nil))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (equal (length zettel-workspace-test-verbs--handover) 1))
    (should-not (zettel-workspace-test-verbs--messaged-p "FAILED"))))

(ert-deftest zettel-workspace-verbs-create-echoes-the-daemon-s-acceptance ()
  "The option-B ack is the first fact of the sequence, and it is shown."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :accepted :value nil))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: creating workspace: request accepted…"))))

(ert-deftest zettel-workspace-verbs-create-acceptance-overtaken-by-a-stage-is-not-echoed ()
  "An ack arriving after the daemon's first stage push would put an older line
over a newer one, so it is recorded and not echoed."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-rpc-create-workspace)
               (lambda (_conn request &rest keys)
                 (push (cons :create request) zettel-workspace-test-verbs--sent)
                 (zettel-workspace-mutation-progress-handle
                  (list :op-id (plist-get request :op-id)
                        :event (list :arm :create
                                     :value (list :arm :entered-stage :value :deriving-name))))
                 (funcall (plist-get keys :on-response) (list :arm :accepted :value nil)))))
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                              :initial-prompt "fix the flaky login test"))
    (should-not (zettel-workspace-test-verbs--messaged-p "request accepted"))))

(ert-deftest zettel-workspace-verbs-create-synchronous-success-reports-completion ()
  "A daemon that answered success on the rpc still says the create is done."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :success
                               :value (:workspace (:id "new-id" :dir "/tmp/new-ws"))))))
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "chosen")
    (should (zettel-workspace-test-verbs--messaged-p "zettel: workspace created: /tmp/new-ws"))))

(ert-deftest zettel-workspace-verbs-create-acks-immediately ()
  "A create echoes the ack the instant it runs, before any slow work: under
option B the minibuffer reflects the create at once and the real outcome
rides the progress channel."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flaky login test")
    (should (zettel-workspace-test-verbs--messaged-p "zettel: creating workspace…"))))

(ert-deftest zettel-workspace-verbs-create-sends-an-op-id ()
  "Every create carries a client-minted op_id -- the token that correlates it
to the staged progress the daemon pushes on the WatchDaemon channel."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :name "chosen-name")
    (should (plist-get (zettel-workspace-test-verbs--request :create) :op-id))))

(ert-deftest zettel-workspace-verbs-create-stage-message-renders-deriving-name ()
  "The deriving-name stage renders the owner's exact minibuffer line."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verbs--create-stage-message :deriving-name)
    (should (zettel-workspace-test-verbs--messaged-p "zettel: creating workspace: deriving its name…"))))

(ert-deftest zettel-workspace-verbs-create-stage-message-renders-creating-worktree ()
  "The creating-worktree stage renders the owner's exact minibuffer line."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verbs--create-stage-message :creating-worktree)
    (should (zettel-workspace-test-verbs--messaged-p "zettel: creating workspace: creating its git worktree…"))))

(ert-deftest zettel-workspace-verbs-create-failure-internal-messages-the-error ()
  "An internal failure event surfaces the daemon's sentence loudly."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verbs--create-failure :internal "materialize worktree: boom")
    (should (zettel-workspace-test-verbs--messaged-p
             "zettel: workspace creation failed: materialize worktree: boom"))))

(ert-deftest zettel-workspace-verbs-missing-ref-refuses-before-sending ()
  "A workspace with no daemon identity cannot be addressed at all."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      (should-error (zettel-workspace-verb-finish "ws-one" :delivered) :type 'user-error)
      (should-not zettel-workspace-test-verbs--sent))))

;;;; ---- Interactive command behavior ----

(ert-deftest zettel-workspace-verbs-finish-command-asks-delivered-or-abandoned ()
  "`SPC j d' asks how the work ended, offering exactly delivered and
abandoned, requiring a match and naming no default."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (let (asked)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &optional _pred require-match _initial _hist default)
                   (setq asked (list candidates require-match default))
                   "delivered")))
        ;; Act
        (zettel-workspace-finish-workspace))
      ;; Assert
      (should (equal asked '(("delivered" "abandoned") t nil))))))

(ert-deftest zettel-workspace-verbs-finish-command-sends-delivered-when-chosen ()
  "Choosing delivered sends the delivered arm, not standing."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "delivered")))
      ;; Act
      (zettel-workspace-finish-workspace))
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                   '(:arm :delivered :value (:stand nil))))))

(ert-deftest zettel-workspace-verbs-finish-command-sends-abandoned-when-chosen ()
  "Choosing abandoned sends the abandoned arm, not standing."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "abandoned")))
      ;; Act
      (zettel-workspace-finish-workspace))
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                   '(:arm :abandoned :value (:stand nil))))))

(ert-deftest zettel-workspace-verbs-finish-command-with-no-answer-sends-nothing ()
  "An empty answer is no outcome: nothing finishes, and the user is told."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
      ;; Act / Assert
      (should-error (zettel-workspace-finish-workspace) :type 'user-error)
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-finish-command-tears-the-tab-down-when-finished ()
  "The command's finish tears the tab down on the `finished' answer."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "delivered")))
      ;; Act
      (zettel-workspace-finish-workspace))
    ;; Assert
    (should (equal zettel-workspace-test-verbs--torn-down '("ws-one")))))

(ert-deftest zettel-workspace-verbs-finish-command-takes-an-outcome-in-advance ()
  "A caller naming the outcome is not asked."
  (zettel-workspace-test-verbs--with zettel-workspace-test-verbs--finished
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "the outcome must not be asked"))))
      ;; Act
      (zettel-workspace-finish-workspace "ws-one" :abandoned))
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                   '(:arm :abandoned :value (:stand nil))))))

(defmacro zettel-workspace-test-verbs--as-repository-lead (lead-p &rest body)
  "Run BODY with the shown workspace leading, or not leading, repository /r/one."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-ws-repository-lead)
              (lambda (_ws) (list :id ,(if lead-p "ws-id-1" "ws-id-other") :dir "/r/one")))
             ((symbol-function 'zettel-workspace-roster-ws-repository)
              (lambda (_ws) (list :id "repo-1" :dir "/r/one"))))
     ,@body))

(ert-deftest zettel-workspace-verbs-finish-on-a-repository-lead-forgets-the-repository ()
  "On a repository's lead the command forgets the project, by a path inside it."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--as-repository-lead t
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (error "no finish outcome is asked of a lead"))))
        ;; Act
        (zettel-workspace-finish-workspace))
      ;; Assert
      (should (equal (zettel-workspace-test-verbs--request :forget-repository) '(:path "/r/one")))
      (should-not (zettel-workspace-test-verbs--request :finish)))))

(ert-deftest zettel-workspace-verbs-forget-repository-reports-the-workspaces-removed ()
  "A success says the repository was forgotten and how many workspaces went."
  (zettel-workspace-test-verbs--with
      '((:forget-repository
         :response (:arm :success
                    :value (:forgotten ((:repository (:id "repo-1" :dir "/r/one")
                                         :workspaces ((:id "a" :dir "/r/one") (:id "b" :dir "/w/b"))))))))
    (zettel-workspace-test-verbs--as-repository-lead t
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (zettel-workspace-finish-workspace)))
    (should (zettel-workspace-test-verbs--messaged-p "repository forgotten: /r/one, 2 workspace(s)"))))

(ert-deftest zettel-workspace-verbs-forget-repository-declined-sends-nothing ()
  "Answering no to the confirmation sends no request."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--as-repository-lead t
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
        (zettel-workspace-finish-workspace)))
    (should-not zettel-workspace-test-verbs--sent)))

(ert-deftest zettel-workspace-verbs-forget-repository-confirmation-says-no-file-is-touched ()
  "The question names the repository and that no file is touched."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--as-repository-lead t
      (let (asked)
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) nil)))
          (zettel-workspace-finish-workspace))
        (should (string-match-p "/r/one" asked))
        (should (string-match-p "no file is touched" asked))))))

(ert-deftest zettel-workspace-verbs-finish-on-a-non-lead-still-finishes ()
  "A workspace that leads nothing keeps the finish, never a forget."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--as-repository-lead nil
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "delivered")))
        (zettel-workspace-finish-workspace)))
    (should (zettel-workspace-test-verbs--request :finish))
    (should-not (zettel-workspace-test-verbs--request :forget-repository))))

(ert-deftest zettel-workspace-verbs-forget-repository-refusal-is-reported-not-swallowed ()
  "A merge-pending refusal reaches the user and logs a warning with its fields."
  (zettel-workspace-test-verbs--with
      '((:forget-repository
         :response (:arm :error
                    :value (:cause (:arm :merge-pending
                                    :value (:workspace (:id "w" :dir "/w/w") :merge-state "queued"))))))
    (let (warnings)
      (zettel-workspace-test-verbs--as-repository-lead t
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warnings)))
          (zettel-workspace-finish-workspace)))
      (should (zettel-workspace-test-verbs--messaged-p "forget-repository refused: merge-pending"))
      (should (cl-some (lambda (w) (string-match-p "forget-repository-refused" w)) warnings)))))

(ert-deftest zettel-workspace-verbs-forget-repository-handover-arm-is-a-failure-not-a-route ()
  "A handover arm forgot nothing: it is reported as a failure, not routed."
  (zettel-workspace-test-verbs--with
      '((:forget-repository
         :response (:arm :error :value (:cause (:arm :transferring-away :value (:address "127.0.0.1:1"))))))
    (zettel-workspace-test-verbs--as-repository-lead t
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (zettel-workspace-finish-workspace)))
    (should (zettel-workspace-test-verbs--messaged-p "forgetting the repository FAILED"))
    (should-not zettel-workspace-test-verbs--handover)))

(ert-deftest zettel-workspace-verbs-nuke-command-is-gone ()
  "The nuke left the contract with no replacement: its command is gone."
  (should-not (fboundp 'zettel-workspace-nuke-workspace))
  (should-not (fboundp 'zettel-workspace-verb-nuke)))

(ert-deftest zettel-workspace-verbs-close-command-is-gone ()
  "The close left the contract: the finish is the one way a workspace ends."
  (should-not (fboundp 'zettel-workspace-close-workspace))
  (should-not (fboundp 'zettel-workspace-verb-close)))

(ert-deftest zettel-workspace-verbs-kill-command-confirms-before-sending ()
  "`SPC j x' asks y/n first, and a yes sends the kill."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_p) t)))
      (zettel-workspace-kill-workspace)
      (should (zettel-workspace-test-verbs--request :kill)))))

(ert-deftest zettel-workspace-verbs-kill-command-declined-sends-nothing ()
  "Declining the kill confirmation sends no request."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_p) nil)))
      (zettel-workspace-kill-workspace)
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-kill-command-declined-is-logged ()
  "A declined kill is recorded, so the non-action is visible in the log."
  (zettel-workspace-test-verbs--with nil
    (let (logged)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_p) nil))
                ((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logged)))
        (zettel-workspace-kill-workspace)
        (should (cl-some (lambda (m) (string-prefix-p "elisp.verbs.kill-declined" m)) logged))))))

(ert-deftest zettel-workspace-verbs-restart-command-takes-no-prefix-argument ()
  "`zettel-workspace-restart-workspace' is not prefix-sensitive: its interactive
spec is bare."
  (should (equal (cadr (interactive-form 'zettel-workspace-restart-workspace)) nil)))

(ert-deftest zettel-workspace-verbs-restart-command-sends-the-one-immediate-restart ()
  "The command sends a restart request with no force key."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-restart-workspace)
    (should-not (plist-member (zettel-workspace-test-verbs--request :restart) :force))))

(ert-deftest zettel-workspace-verbs-open-command-offers-only-closed-rows ()
  "The open picker's candidates are exactly the roster's FINISHED rows."
  (let* ((open-row (zettel-workspace-test-verbs--row :name (list :text "open-row")))
         (closed-row (zettel-workspace-test-verbs--row
                      :workspace (list :workspace (zettel-workspace-test-verbs--ref "cid" "/tmp/c"))
                      :name (list :text "closed-row")
                      :finished (list :finished t)))
         (zettel-workspace-roster-view (zettel-workspace-test-verbs--roster (list open-row closed-row)))
         (offered nil))
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p candidates &rest _) (setq offered candidates) "closed-row")))
        (zettel-workspace-open-workspace)
        (should (equal offered '("closed-row")))
        (should (equal (plist-get (zettel-workspace-test-verbs--request :open) :workspace)
                       (zettel-workspace-test-verbs--ref "cid" "/tmp/c")))))))

(ert-deftest zettel-workspace-verbs-open-command-refuses-with-no-closed-rows ()
  "With nothing finished there is nothing to open, and that is a refusal."
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)))))
    (zettel-workspace-test-verbs--with nil
      (should-error (zettel-workspace-open-workspace) :type 'user-error))))

(ert-deftest zettel-workspace-verbs-closed-rows-walks-children ()
  "A closed CHILD row is reachable: the walk is depth-first over children."
  (let* ((child (zettel-workspace-test-verbs--row
                 :workspace (list :workspace (zettel-workspace-test-verbs--ref "kid" "/tmp/kid"))
                 :name (list :text "kid") :finished (list :finished t)))
         (parent (zettel-workspace-test-verbs--row :children (list child)))
         (roster (zettel-workspace-test-verbs--roster (list parent))))
    (zettel-workspace-test-verbs--with nil
      (should (equal (mapcar #'zettel-workspace-roster-row-name
                             (zettel-workspace-verbs--finished-rows roster))
                     '("kid"))))))

(ert-deftest zettel-workspace-verbs-closed-rows-includes-the-merged-pages ()
  "Every merged workspace is paged after the closed stream's rows: it reopens too."
  (let* ((closed (zettel-workspace-test-verbs--row
                  :workspace (list :workspace (zettel-workspace-test-verbs--ref "c" "/tmp/c"))
                  :name (list :text "closed-one") :finished (list :finished t)))
         (roster (zettel-workspace-test-verbs--roster (list closed)))
         (zettel-workspace-test-verbs--merged
          (list (zettel-workspace-test-verbs--row
                 :workspace (list :workspace (zettel-workspace-test-verbs--ref "m" "/tmp/m"))
                 :name (list :text "merged-one") :finished (list :finished t)))))
    (zettel-workspace-test-verbs--with nil
      (should (equal (mapcar #'zettel-workspace-roster-row-name
                             (zettel-workspace-verbs--finished-rows roster))
                     '("closed-one" "merged-one"))))))

(ert-deftest zettel-workspace-verbs-open-command-surfaces-a-merged-page-it-could-not-read ()
  "A merged page the daemon refuses fails the open picker loudly, sending nothing."
  (let ((zettel-workspace-roster-view (zettel-workspace-test-verbs--roster nil))
        (errors nil)
        (asked nil))
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-rpc-list-merged-workspaces-sync)
                 (lambda (&rest _) '(:arm :error :value (:cause (:arm :not-ready :value nil)))))
                ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into errors))
                ((symbol-function 'completing-read) (lambda (&rest _) (setq asked t) "x")))
        (let ((err (should-error (zettel-workspace-open-workspace)
                                 :type 'zettel-workspace-roster-merged-error)))
          (should (equal (list (cdr err) asked errors (zettel-workspace-test-verbs--request :open))
                         '((0 "error-arm :not-ready") nil
                           ("elisp.roster.merged-page-failed: page=0 cause=error-arm :not-ready")
                           nil))))))))

;;;; ---- The row walk ----

(ert-deftest zettel-workspace-verbs-all-rows-is-the-roster-walk ()
  "The verbs walk the rows `zettel-workspace-roster-walk' walks, in its order.
ONE WALK serves the tab bar and the verbs, so a hand-rolled verb walk that
skipped a section the bar walks fails here rather than passing silently.
A merged workspace is in no stream, so the walk holds none."
  (let* ((kid (zettel-workspace-test-verbs--row
               :workspace (list :workspace (zettel-workspace-test-verbs--ref "kid" "/tmp/kid"))
               :name (list :text "kid")))
         (parent (zettel-workspace-test-verbs--row :children (list kid)))
         (merged (zettel-workspace-test-verbs--row
                  :workspace (list :workspace (zettel-workspace-test-verbs--ref "m" "/tmp/m"))
                  :name (list :text "merged-one")))
         (roster (zettel-workspace-test-verbs--roster (list parent) (list merged))))
    (should (equal (zettel-workspace-verbs--all-rows roster)
                   (mapcar (lambda (entry) (plist-get entry :row))
                           (zettel-workspace-roster-walk roster))))
    (should (equal (mapcar #'zettel-workspace-roster-row-name
                           (zettel-workspace-verbs--all-rows roster))
                   '("lead-repo-one" "row-one" "kid")))))

(ert-deftest zettel-workspace-verbs-all-rows-defaults-to-the-live-roster ()
  "With no ROSTER the walk reads `zettel-workspace-roster-view'."
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)))))
    (should (equal (mapcar #'zettel-workspace-roster-row-name (zettel-workspace-verbs--all-rows))
                   '("lead-repo-one" "row-one")))))

(ert-deftest zettel-workspace-verbs-all-rows-of-no-roster-is-empty ()
  "Before the first push there is no roster, and so no rows."
  (let ((zettel-workspace-roster-view nil))
    (should (null (zettel-workspace-verbs--all-rows)))))

;;;; ---- Create: the standard form ----

(ert-deftest zettel-workspace-verbs-create-standard-sends-the-repository-and-form ()
  "A standard create names its repository and sets the standard form arm."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "n")
    (let ((request (zettel-workspace-test-verbs--request :create)))
      (should (equal (plist-get request :repository) (zettel-workspace-test-verbs--repo-ref)))
      (should (eq (plist-get (plist-get request :form) :arm) :standard)))))

(ert-deftest zettel-workspace-verbs-create-omits-absent-facts ()
  "Absent creation facts are OMITTED: absence is what the proto reads."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (let ((request (zettel-workspace-test-verbs--request :create)))
      (should-not (plist-get request :model))
      (should-not (plist-get request :priority))
      (should-not (plist-get request :allow-ungated)))))

(ert-deftest zettel-workspace-verbs-fork-into-primary-forks-the-context-of-a-primary ()
  "`SPC TAB f\=' forks the conversation into a PRIMARY workspace: the
current workspace is the forked context, and the relationship is peer."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "fork it")))
      (zettel-workspace-fork-workspace-into-primary)
      (let ((request (zettel-workspace-test-verbs--request :create)))
        (should (equal (plist-get request :context-origin)
                       (list :arm :fork :value (zettel-workspace-test-verbs--ref))))
        (should (equal (zettel-workspace-test-verbs--relationship request) '(:arm :peer)))))))

(ert-deftest zettel-workspace-verbs-fork-command-is-a-child-forked-from-its-owner ()
  "`SPC TAB c\=' makes a child of the current workspace, forked from it."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "fork it")))
      (zettel-workspace-fork-workspace)
      (let ((request (zettel-workspace-test-verbs--request :create)))
        (should (equal (zettel-workspace-test-verbs--relationship request)
                       (list :arm :child :value (list :parent (zettel-workspace-test-verbs--ref)))))
        (should (equal (plist-get request :context-origin)
                       (list :arm :fork :value (zettel-workspace-test-verbs--ref))))))))

;;;; ---- Create: the four modes and the questions each one asks ----

(ert-deftest zettel-workspace-verbs-fork-command-asks-no-repository ()
  "A fork is a DYNAMIC mode too: prompt only, repository derived."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)))))
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "fork it"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (error "a fork must not ask for a repository"))))
        ;; Act.
        (zettel-workspace-fork-workspace)
        ;; Assert.
        (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                       (zettel-workspace-test-verbs--repo-ref)))))))

(ert-deftest zettel-workspace-verbs-oneshot-asks-no-repository ()
  "The one-shot finds its repository instead of asking."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces))))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission"))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (error "a one-shot must not ask for a repository"))))
          ;; Act.
          (zettel-workspace-create-oneshot nil)
          ;; Assert.
          (should zettel-workspace-test-verbs--sent))))))

(ert-deftest zettel-workspace-verbs-oneshot-lands-in-zettels-repository-from-another-repository ()
  "`SPC TAB o\=' from a workspace in another repository still lands in zettel\='s."
  ;; Arrange: the current workspace sits in repo-one, not Zettel's repository.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces))))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission")))
          ;; Act.
          (zettel-workspace-create-oneshot nil)
          ;; Assert.
          (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                         (zettel-workspace-test-verbs--repo-ref
                          "zettel-workspace-repo" "/tmp/zettel-workspace-test/doom"))))))))

(ert-deftest zettel-workspace-verbs-oneshot-lands-in-zettels-repository-without-a-current-workspace ()
  "`SPC TAB o\=' needs no current workspace: its repository is never derived."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces))))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
                  ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :none :shown nil)))
                  ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission")))
          ;; Act.
          (zettel-workspace-create-oneshot nil)
          ;; Assert.
          (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                         (zettel-workspace-test-verbs--repo-ref
                          "zettel-workspace-repo" "/tmp/zettel-workspace-test/doom"))))))))

(ert-deftest zettel-workspace-verbs-oneshot-refuses-when-zettels-repository-is-not-on-the-roster ()
  "`SPC TAB o\=' never falls back to the current workspace\='s repository."
  ;; Arrange: the roster carries only the current workspace's repository.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row))))
        (logged nil))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into logged))
                  ((symbol-function 'zettel-workspace-verbs--read-prompt)
                   (lambda (_p &optional _history-file _unseeded) (error "the commission must not be asked"))))
          ;; Act.
          (let ((err (should-error (zettel-workspace-create-oneshot nil) :type 'user-error)))
            ;; Assert.
            (should (string-match-p "is not on the roster" (cadr err)))
            (should-not zettel-workspace-test-verbs--sent)
            (should (cl-some (lambda (m)
                               (string-match-p
                                "\\`elisp.verbs.zettel-workspace-repository-unregistered module-root=.+ main=/tmp/zettel-workspace-test/doom\\'"
                                m))
                             logged))))))))

;;;; ---- The name minibuffer asks the daemon before it closes ----

(unless (get 'zettel-workspace-connect-error 'error-conditions)
  (define-error 'zettel-workspace-connect-error "Zettel transport failure"))

(defvar zettel-workspace-test-verbs--name-checks nil
  "The names the stubbed ValidateWorkspaceName was asked about, newest first.")
(defvar zettel-workspace-test-verbs--minibuffer-messages nil
  "What the name minibuffer told the user, newest first.")
(defvar zettel-workspace-test-verbs--exited nil
  "Non-nil once the name minibuffer exited.")
(defvar zettel-workspace-test-verbs--logged nil
  "Every INFO and ERROR record the name check wrote, newest first.")

(defmacro zettel-workspace-test-verbs--with-name-minibuffer (contents answer &rest body)
  "Run BODY as the name minibuffer holding CONTENTS, the daemon answering ANSWER.
ANSWER is the decoded ValidateWorkspaceNameResponse plist, or a function
called with the request that answers or signals."
  (declare (indent 2))
  `(let ((zettel-workspace-test-verbs--name-checks nil)
         (zettel-workspace-test-verbs--minibuffer-messages nil)
         (zettel-workspace-test-verbs--exited nil)
         (zettel-workspace-test-verbs--logged nil)
         (zettel-workspace-verbs--name-blank-refusal "a static workspace IS its name"))
     (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () ,contents))
               ((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
               ((symbol-function 'zettel-workspace-rpc-validate-workspace-name-sync)
                (lambda (_conn request &optional _timeout)
                  (push (plist-get request :name) zettel-workspace-test-verbs--name-checks)
                  (let ((answer ,answer))
                    (if (functionp answer) (funcall answer request) answer))))
               ((symbol-function 'minibuffer-message)
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) zettel-workspace-test-verbs--minibuffer-messages)))
               ((symbol-function 'exit-minibuffer)
                (lambda () (setq zettel-workspace-test-verbs--exited t)))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged))
               ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged)))
       ,@body)))

(ert-deftest zettel-workspace-verbs-name-minibuffer-keeps-an-invalid-name-open-with-the-reason ()
  "A name breaking the slug rule keeps the minibuffer open with the daemon's
reason."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-name-minibuffer "Please fix the login page."
      '(:arm :success :value (:verdict (:arm :invalid
                                        :value (:name "Please fix the login page."
                                                :component "Please fix the login page."
                                                :rule :slug))))
    ;; Act.
    (zettel-workspace-verbs-name-minibuffer-exit)
    ;; Assert.
    (should-not zettel-workspace-test-verbs--exited)
    (should (equal zettel-workspace-test-verbs--name-checks '("Please fix the login page.")))
    (should (string-match-p "\\`zettel: the name \"Please fix the login page.\" is not a workspace name: its last part .* must be lowercase words"
                            (car zettel-workspace-test-verbs--minibuffer-messages)))
    (should (member "elisp.verbs.name-validated name=\"Please fix the login page.\" verdict=invalid component=\"Please fix the login page.\" rule=:slug"
                    zettel-workspace-test-verbs--logged))))

(ert-deftest zettel-workspace-verbs-name-minibuffer-passes-a-legal-name ()
  "A name the daemon judges legal leaves the minibuffer, trimmed for the check."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-name-minibuffer "  fix-login  "
      '(:arm :success :value (:verdict (:arm :legal :value nil)))
    ;; Act.
    (zettel-workspace-verbs-name-minibuffer-exit)
    ;; Assert.
    (should zettel-workspace-test-verbs--exited)
    (should (equal zettel-workspace-test-verbs--name-checks '("fix-login")))
    (should-not zettel-workspace-test-verbs--minibuffer-messages)))

(ert-deftest zettel-workspace-verbs-name-minibuffer-keeps-a-blank-name-open-without-asking ()
  "A blank name keeps the minibuffer open with the blank refusal, asking nobody."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-name-minibuffer "   "
      (lambda (_request) (error "a blank name must not be sent"))
    ;; Act.
    (zettel-workspace-verbs-name-minibuffer-exit)
    ;; Assert.
    (should-not zettel-workspace-test-verbs--exited)
    (should-not zettel-workspace-test-verbs--name-checks)
    (should (equal zettel-workspace-test-verbs--minibuffer-messages
                   '("zettel: a static workspace IS its name")))))

(ert-deftest zettel-workspace-verbs-name-minibuffer-signals-a-failed-transport ()
  "A check the transport fails is recorded at ERROR and signalled; the minibuffer
stays."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-name-minibuffer "fix-login"
      (lambda (_request) (signal 'zettel-workspace-connect-error (list '(:kind :timeout :message "no answer"))))
    ;; Act.
    (let ((err (should-error (zettel-workspace-verbs-name-minibuffer-exit) :type 'error)))
      ;; Assert.
      (should (string-match-p "could not check the name with the daemon" (cadr err)))
      (should-not zettel-workspace-test-verbs--exited)
      (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.name-validation-failed name=\"fix-login\" cause=zettel-workspace-connect-error detail=.*no answer" m))
                       zettel-workspace-test-verbs--logged)))))

(ert-deftest zettel-workspace-verbs-name-minibuffer-signals-the-daemons-error-arm ()
  "The daemon's error arm is a failed check, recorded at ERROR and signalled, never
legal."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-name-minibuffer "fix-login" '(:arm :error :value nil)
    ;; Act.
    (let ((err (should-error (zettel-workspace-verbs-name-minibuffer-exit) :type 'error)))
      ;; Assert.
      (should (string-match-p "the daemon could not check the name \"fix-login\"" (cadr err)))
      (should-not zettel-workspace-test-verbs--exited)
      (should (member "elisp.verbs.name-validation-failed name=\"fix-login\" cause=error-arm response=(:arm :error :value nil)"
                      zettel-workspace-test-verbs--logged)))))

;;;; ---- The one synchronous creation question ----

(defun zettel-workspace-test-verbs--ask (answer)
  "Ask the daemon one synchronous question answered by ANSWER.
ANSWER is a decoded response or a function that signals.  The INFO and
ERROR records land in `zettel-workspace-test-verbs--logged\='."
  (let ((rpc (lambda (conn request &optional _timeout)
               (should (eq conn 'conn))
               (should (equal request '(:q 1)))
               (if (functionp answer) (funcall answer) answer))))
    (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
              ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged))
              ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged)))
      (zettel-workspace-verbs--ask-sync rpc '(:q 1) "elisp.verbs.q-failed" (cons "q" "it")
                                  "could not ask" "the daemon could not answer"))))

(ert-deftest zettel-workspace-verbs-ask-sync-answers-the-success-value ()
  "A success answer is its value, and nothing is recorded."
  (let ((zettel-workspace-test-verbs--logged nil))
    (should (equal (zettel-workspace-test-verbs--ask '(:arm :success :value (:a 1))) '(:a 1)))
    (should-not zettel-workspace-test-verbs--logged)))

(ert-deftest zettel-workspace-verbs-ask-sync-signals-a-failed-transport ()
  "A failed transport is recorded at ERROR with the subject and signalled."
  (let ((zettel-workspace-test-verbs--logged nil))
    (let ((err (should-error
                (zettel-workspace-test-verbs--ask
                 (lambda () (signal 'zettel-workspace-connect-error (list '(:kind :timeout :message "no answer")))))
                :type 'error)))
      (should (string-match-p "\\`zettel: could not ask: " (cadr err)))
      (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.q-failed q=\"it\" cause=zettel-workspace-connect-error detail=.*no answer" m))
                       zettel-workspace-test-verbs--logged)))))

(ert-deftest zettel-workspace-verbs-ask-sync-signals-the-daemons-error-arm ()
  "The daemon's error arm is recorded at ERROR with the response and signalled."
  (let ((zettel-workspace-test-verbs--logged nil))
    (let ((err (should-error (zettel-workspace-test-verbs--ask '(:arm :error :value nil)) :type 'error)))
      (should (equal (cadr err) "zettel: the daemon could not answer"))
      (should (member "elisp.verbs.q-failed q=\"it\" cause=error-arm response=(:arm :error :value nil)"
                      zettel-workspace-test-verbs--logged)))))

(ert-deftest zettel-workspace-verbs-ask-sync-is-every-creation-questions-shape ()
  "The name check and the model catalog both ask through the one helper."
  (let (asked)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--ask-sync)
               (lambda (rpc _request event &rest _)
                 (push (cons rpc event) asked)
                 (if (eq rpc #'zettel-workspace-rpc-validate-workspace-name-sync)
                     '(:verdict (:arm :legal :value nil))
                   '(:config-dir "/c" :catalog (:arm :unknown :value nil)))))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore))
      (zettel-workspace-verbs--name-refusal "fix-login")
      (zettel-workspace-verbs--creation-models (zettel-workspace-test-verbs--repo-ref))
      (should (equal (reverse asked)
                     (list (cons #'zettel-workspace-rpc-validate-workspace-name-sync "elisp.verbs.name-validation-failed")
                           (cons #'zettel-workspace-rpc-list-creation-models-sync "elisp.verbs.creation-models-failed")))))))

(ert-deftest zettel-workspace-verbs-read-name-asks-what-it-wants-and-checks-on-exit ()
  "The name question says it wants a slug, and its minibuffer's exit is the check."
  ;; Arrange.
  (let (asked exit-command blank-refusal)
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt &rest _)
                 (setq asked prompt)
                 (with-temp-buffer
                   (use-local-map minibuffer-local-map)
                   (run-hooks 'minibuffer-setup-hook)
                   (setq exit-command (lookup-key (current-local-map) [remap exit-minibuffer])
                         blank-refusal zettel-workspace-verbs--name-blank-refusal))
                 "fix-login")))
      ;; Act.
      (let ((name (zettel-workspace-verbs--read-name (zettel-workspace-test-verbs--repo-ref) "a named fork IS its name")))
        ;; Assert.
        (should (equal name "fix-login"))
        (should (equal asked (format "Workspace name (%s) (slug, no prompt): "
                                (zettel-workspace-verbs--repository-name (zettel-workspace-test-verbs--repo-ref)))))
        (should (eq exit-command #'zettel-workspace-verbs-name-minibuffer-exit))
        (should (equal blank-refusal "a named fork IS its name"))))))

(ert-deftest zettel-workspace-verbs-named-fork-into-primary-sends-the-name-and-no-prompt ()
  "`SPC TAB F\=' names the fork into the primary branch and asks no prompt."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (_p &optional _history-file _unseeded) (error "a named fork asks for no prompt")))
              ((symbol-function 'read-string) (lambda (&rest _) "named-one")))
      ;; Act.
      (zettel-workspace-fork-workspace-into-primary-static)
      ;; Assert.
      (let ((request (zettel-workspace-test-verbs--request :create)))
        (should (equal (plist-get request :context-origin)
                       (list :arm :fork :value (zettel-workspace-test-verbs--ref))))
        (should (equal (zettel-workspace-test-verbs--relationship request) '(:arm :peer)))
        (should (equal (plist-get (plist-get (plist-get request :form) :value) :name)
                       "named-one"))
        (should-not (plist-get (plist-get (plist-get request :form) :value) :initial-prompt))))))

;;;; ---- Create: the named fork ----

(ert-deftest zettel-workspace-verbs-named-fork-sends-the-name-as-a-child-forked-from-its-owner ()
  "`SPC TAB C\=' sends its name, the current workspace as owner, and the fork."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'read-string) (lambda (&rest _) "named-fork")))
      ;; Act.
      (zettel-workspace-fork-workspace-static)
      ;; Assert.
      (let ((request (zettel-workspace-test-verbs--request :create)))
        (should (equal (plist-get (plist-get (plist-get request :form) :value) :name)
                       "named-fork"))
        (should (equal (zettel-workspace-test-verbs--relationship request)
                       (list :arm :child :value (list :parent (zettel-workspace-test-verbs--ref)))))
        (should (equal (plist-get request :context-origin)
                       (list :arm :fork :value (zettel-workspace-test-verbs--ref))))))))

(ert-deftest zettel-workspace-verbs-named-fork-sends-no-initial-prompt ()
  "`SPC TAB F\=' asks no prompt and sends none: the fork comes up idle."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (_p &optional _history-file _unseeded) (error "a named fork asks for no prompt")))
              ((symbol-function 'read-string) (lambda (&rest _) "named-fork")))
      ;; Act.
      (zettel-workspace-fork-workspace-static)
      ;; Assert.
      (should-not (plist-get (plist-get (plist-get (zettel-workspace-test-verbs--request :create)
                                                   :form)
                                        :value)
                             :initial-prompt)))))

(ert-deftest zettel-workspace-verbs-named-fork-refuses-a-blank-name ()
  "The named fork\='s name is REQUIRED: a blank one is refused before send."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
              ((symbol-function 'read-string) (lambda (&rest _) "   ")))
      ;; Act / Assert.
      (should-error (zettel-workspace-fork-workspace-static) :type 'user-error)
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-named-fork-asks-no-repository ()
  "The named fork targets the CURRENT workspace\='s repository, never a picked one."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)))))
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "named-fork"))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (error "a named fork must not ask for a repository"))))
        ;; Act.
        (zettel-workspace-fork-workspace-static)
        ;; Assert.
        (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                       (zettel-workspace-test-verbs--repo-ref)))))))

;;;; ---- Create: invocation and abandoned-read logging ----

(defconst zettel-workspace-test-verbs--creation-commands
  '(zettel-workspace-create-workspace
    zettel-workspace-create-workspace-mousecat
    zettel-workspace-create-workspace-in-repository
    zettel-workspace-fork-workspace
    zettel-workspace-fork-workspace-static
    zettel-workspace-fork-workspace-into-primary
    zettel-workspace-fork-workspace-into-primary-static
    zettel-workspace-create-oneshot
    zettel-workspace-create-oneshot-for-current-workspace)
  "Every interactive creation command.")

(defun zettel-workspace-test-verbs--quits-p (command)
  "Return non-nil when calling COMMAND signals `quit'.
`should-error' cannot observe a quit: it catches `error' conditions only,
and a quit escaping a test is reported as QUIT rather than as a failure."
  (condition-case nil
      (progn (funcall command) nil)
    (quit t)))

(ert-deftest zettel-workspace-verbs-creation-commands-log-their-invocation-before-reading ()
  "Each creation command records its invocation BEFORE its first question.
A fork that left no trace was indistinguishable from one never run."
  (dolist (command zettel-workspace-test-verbs--creation-commands)
    (ert-info ((symbol-name command))
      ;; Arrange: the first question records what was logged, then quits.
      (let (logs logged-at-first-read)
        (zettel-workspace-test-verbs--with nil
          (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                     (zettel-workspace-test--record-into logs))
                    ((symbol-function 'zettel-workspace-verbs--dynamic-repository)
                     (lambda (_c)
                       (setq logged-at-first-read (copy-sequence logs))
                       (signal 'quit nil)))
                    ((symbol-function 'zettel-workspace-verbs--zettel-repository)
                     (lambda ()
                       (setq logged-at-first-read (copy-sequence logs))
                       (signal 'quit nil)))
                    ((symbol-function 'zettel-workspace-verbs--mousecat-repository)
                     (lambda ()
                       (setq logged-at-first-read (copy-sequence logs))
                       (signal 'quit nil)))
                    ((symbol-function 'zettel-workspace-verbs--read-repository)
                     (lambda ()
                       (setq logged-at-first-read (copy-sequence logs))
                       (signal 'quit nil))))
            ;; Act.
            (should (zettel-workspace-test-verbs--quits-p command))))
        ;; Assert.
        (should (member (format "elisp.verbs.create-invoked command=%s" command)
                        logged-at-first-read))))))

(ert-deftest zettel-workspace-verbs-creation-commands-log-a-quit-read-and-resignal-it ()
  "A quit out of a creation question is recorded, then propagates as a quit."
  ;; Arrange: each command, and the question it is quit out of.
  (dolist (case '((zettel-workspace-create-workspace prompt)
                  (zettel-workspace-create-workspace-mousecat prompt)
                  (zettel-workspace-create-workspace-in-repository prompt)
                  (zettel-workspace-fork-workspace prompt)
                  (zettel-workspace-fork-workspace-static name)
                  (zettel-workspace-fork-workspace-into-primary prompt)
                  (zettel-workspace-fork-workspace-into-primary-static name)
                  (zettel-workspace-create-oneshot prompt)
                  (zettel-workspace-create-oneshot-for-current-workspace prompt)))
    (pcase-let ((`(,command ,read) case))
      (ert-info ((symbol-name command))
        (let (logs)
          (zettel-workspace-test-verbs--with nil
            (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                       (zettel-workspace-test--record-into logs))
                      ((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
                       (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
                      ((symbol-function 'zettel-workspace-verbs--read-repository)
                       (lambda () (zettel-workspace-test-verbs--repo-ref)))
                      ((symbol-function 'zettel-workspace-verbs--zettel-repository)
                       (lambda () (zettel-workspace-test-verbs--repo-ref)))
                      ((symbol-function 'zettel-workspace-verbs--mousecat-repository)
                       (lambda () (zettel-workspace-test-verbs--repo-ref)))
                      ;; The model is answered, so `SPC TAB C-n' reaches its prompt.
                      ((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) nil))
                      ((symbol-function 'zettel-workspace-verbs--read-prompt)
                       (lambda (_p &optional _history-file _unseeded) (signal 'quit nil)))
                      ((symbol-function 'read-string)
                       (lambda (&rest _) (signal 'quit nil))))
              ;; Act / Assert: the quit still reaches the caller.
              (should (zettel-workspace-test-verbs--quits-p command))
              (should-not zettel-workspace-test-verbs--sent)))
          ;; Assert: and it was recorded, naming the question.
          (should (seq-some
                   (lambda (text)
                     (string-search
                      (format "elisp.verbs.create-read-abandoned command=%s read=%s signal=quit"
                              command read)
                      text))
                   logs)))))))

(ert-deftest zettel-workspace-verbs-named-fork-logs-a-refused-blank-name ()
  "A blank name's `user-error\=' is recorded against the name question."
  ;; Arrange.
  (let (logs)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logs))
                ((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
                 (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
                ((symbol-function 'read-string) (lambda (&rest _) "")))
        ;; Act.
        (should-error (zettel-workspace-fork-workspace-static) :type 'user-error)))
    ;; Assert.
    (should (seq-some
             (lambda (text)
               (string-search
                "elisp.verbs.create-read-abandoned command=zettel-workspace-fork-workspace-static read=name signal=user-error"
                text))
             logs))))

;;;; ---- Create: standing on what was just created ----

(ert-deftest zettel-workspace-verbs-a-second-mint-supersedes-a-waiting-landing ()
  "The user stands in ONE place, so a newer mint replaces one still waiting."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "first" "/tmp/a") 0)
      ;; Act.
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "second" "/tmp/b") 0)
      ;; Assert.
      (should (equal (plist-get zettel-workspace-verbs--pending-landing :id) "second")))))

(ert-deftest zettel-workspace-verbs-select-minted-without-a-dir-is-reported ()
  "A minted ref carrying no dir is REPORTED, never silently skipped.
The decoder already refuses an answer without the ref, so a missing dir
is a contract breach and the user is owed the reason nothing came up."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    ;; Act.
    (zettel-workspace-verbs-select-minted (list :id "no-dir" :dir "") 0)
    ;; Assert.
    (should-not zettel-workspace-test-verbs--selected)
    (should (zettel-workspace-test-verbs--messaged-p "no directory to switch to"))))

;;;; ---- The sidebar's new project ----

(ert-deftest zettel-workspace-verbs-a-made-project-lands-through-the-minted-landing-on-its-tab ()
  "A made project lands as a registered main worktree does: by its tab.
The switch count is the one standing as the push arrives, so a later
switch in Emacs withdraws the landing."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let ((landed nil)
          (ref (zettel-workspace-test-verbs--ref "fresh" "/work/fresh")))
      (cl-letf (((symbol-function 'zettel-workspace-host-editor-switch-count) (lambda () 7))
                ((symbol-function 'zettel-workspace--panels-note-arrival-reason) #'ignore)
                ((symbol-function 'zettel-workspace-verbs-select-minted)
                 (lambda (r at lander) (push (list r at lander) landed))))
        ;; Act.
        (zettel-workspace-verbs-project-created ref))
      ;; Assert.
      (should (equal landed (list (list ref 7 #'zettel-workspace-verbs--land-on-tab)))))))

(ert-deftest zettel-workspace-verbs-a-made-project-arrives-as-a-registered-workspace ()
  "The made project's workspace arrives on its panels as a registered one."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let ((noted nil))
      (cl-letf (((symbol-function 'zettel-workspace--panels-note-arrival-reason)
                 (lambda (id reason) (push (cons id reason) noted)))
                ((symbol-function 'zettel-workspace-verbs-select-minted) #'ignore))
        ;; Act.
        (zettel-workspace-verbs-project-created (zettel-workspace-test-verbs--ref "fresh" "/work/fresh")))
      ;; Assert.
      (should (equal noted '(("fresh" . "registered")))))))

;;;; ---- Create: the one-shot form ----

(ert-deftest zettel-workspace-verbs-oneshot-sends-no-finish ()
  "A one-shot carries its prompt and NOTHING else: there is no finish choice,
because what happens on completion is the repository's own directive."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission")))
      (zettel-workspace-create-oneshot nil)
      (let ((one-shot (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form)
                                 :value)))
        (should (plist-get one-shot :prompt))
        (should-not (plist-member one-shot :finish))))))

(ert-deftest zettel-workspace-verbs-oneshot-carries-its-prompt ()
  "A one-shot IS its prompt, so the prompt travels as a UserSaid text block."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission")))
      (zettel-workspace-create-oneshot nil)
      (let ((one-shot (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form)
                                 :value)))
        (should (equal (plist-get one-shot :prompt)
                       (list :content
                             (list :blocks
                                   (list (list :arm :text
                                               :value (list :text "commission")))))))))))

(ert-deftest zettel-workspace-verbs-oneshot-refuses-a-blank-commission ()
  "A one-shot with no prompt is refused before a request is built."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "   ")))
      (should-error (zettel-workspace-create-oneshot nil) :type 'user-error)
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-oneshot-prefix-arg-picks-a-model ()
  "A prefix argument threads the chosen model onto the shared facts."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission"))
              ((symbol-function 'zettel-workspace-verbs--read-model)
               (lambda (repository)
                 (should (equal repository (zettel-workspace-test-verbs--repo-ref)))
                 "haiku")))
      (zettel-workspace-create-oneshot t)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :model) "haiku")))))

;;;; ---- Create: the one-shot about the current workspace ----

(defmacro zettel-workspace-test-verbs--with-oneshot-reads (prompts &rest body)
  "Run BODY with the one-shot\='s repository and commission reads stubbed.
Every prompt label the commission read is offered is pushed onto PROMPTS."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
              (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
             ((symbol-function 'zettel-workspace-verbs--zettel-repository)
              (lambda () (zettel-workspace-test-verbs--repo-ref)))
             ((symbol-function 'zettel-workspace-verbs--read-prompt)
              (lambda (label &optional _history-file _unseeded) (push label ,prompts) "fix its feed")))
     ,@body))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-names-it-as-the-context ()
  "`SPC TAB M-o\=' sends the current workspace\='s ref as the one-shot\='s context."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        ;; Act.
        (zettel-workspace-create-oneshot-for-current-workspace nil)
        ;; Assert.
        (let ((one-shot (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form) :value)))
          (should (equal (plist-get one-shot :context) (zettel-workspace-test-verbs--ref)))
          (should (plist-get one-shot :prompt)))))))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-stays-primary ()
  "The context one-shot is no child and no fork: primary, with a fresh context."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        ;; Act.
        (zettel-workspace-create-oneshot-for-current-workspace nil)
        ;; Assert.
        (let ((request (zettel-workspace-test-verbs--request :create)))
          (should (equal (zettel-workspace-test-verbs--relationship request) '(:arm :peer)))
          (should (equal (plist-get request :context-origin) '(:arm :fresh))))))))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-prompt-names-the-workspace ()
  "The commission prompt names the workspace the commission is about."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        ;; Act.
        (zettel-workspace-create-oneshot-for-current-workspace nil)
        ;; Assert.
        (should (equal prompts '("One-shot fix for ws-one (repo): ")))))))

(ert-deftest zettel-workspace-verbs-oneshot-sends-no-context ()
  "`SPC TAB o\=' names no context workspace: its commission stands on its own words."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        ;; Act.
        (zettel-workspace-create-oneshot nil)
        ;; Assert.
        (let ((one-shot (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form) :value)))
          (should-not (plist-get one-shot :context))
          (should (equal prompts '("One-shot (repo): "))))))))

(ert-deftest zettel-workspace-verbs-oneshot-prompt-names-a-fixed-repository ()
  "A one-shot fixed to another repository (`SPC TAB O\=') names it in its prompt."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        (cl-letf (((symbol-function 'zettel-workspace-verbs--mousecat-repository)
                   (lambda () (zettel-workspace-test-verbs--repo-ref
                               "repo-id-2" "/tmp/zettel-workspace-test/MouseCat"))))
          ;; Act.
          (zettel-workspace-create-mousecat-oneshot nil)
          ;; Assert.
          (should (equal prompts '("One-shot (MouseCat): "))))))))

(ert-deftest zettel-workspace-verbs-repository-name-is-the-directory-basename ()
  "A repository is named by its main checkout\='s basename."
  (should (equal (zettel-workspace-verbs--repository-name
                  (zettel-workspace-test-verbs--repo-ref "id" "/home/u/.config/doom"))
                 "doom")))

(ert-deftest zettel-workspace-verbs-repository-name-ignores-a-trailing-slash ()
  "A directory written with a trailing slash names the same repository."
  (should (equal (zettel-workspace-verbs--repository-name
                  (zettel-workspace-test-verbs--repo-ref "id" "/home/u/.config/doom/"))
                 "doom")))

(ert-deftest zettel-workspace-verbs-repository-name-without-a-directory-fails-hard ()
  "A `RepositoryRef\=' without a directory is a bug: logged, then a hard failure."
  (let (errors)
    (cl-letf (((symbol-function 'zettel-workspace--emit-error)
               (zettel-workspace-test--record-into errors)))
      ;; Act
      (let ((err (should-error (zettel-workspace-verbs--repository-name '(:id "id")))))
        ;; Assert
        (should (string-match-p "has no directory" (cadr err)))
        (should (equal errors
                       '("elisp.verbs.repository-name repository=(:id \"id\") cause=no-directory")))))))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-without-a-ref-sends-nothing ()
  "A current workspace with no daemon identity refuses the create before any send."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil))
                  ((symbol-function 'zettel-workspace-verbs--roster-ref) (lambda (_ws) nil)))
          ;; Act.
          (let ((err (should-error (zettel-workspace-create-oneshot-for-current-workspace nil)
                                   :type 'user-error)))
            ;; Assert.
            (should (string-match-p "has no daemon identity" (cadr err)))
            (should-not zettel-workspace-test-verbs--sent)))))))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-prefix-arg-picks-a-model ()
  "A prefix argument threads the chosen model onto the context one-shot too."
  (let (prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        (cl-letf (((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) "haiku")))
          ;; Act.
          (zettel-workspace-create-oneshot-for-current-workspace t)
          ;; Assert.
          (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :model) "haiku")))))))

(ert-deftest zettel-workspace-verbs-oneshot-with-model-asks-the-model-before-the-prompt ()
  "`SPC TAB C-o\=' reads the model first, so the commission is written knowing it."
  (let (asked)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref)))
                ((symbol-function 'zettel-workspace-verbs--read-model)
                 (lambda (_repository) (push 'model asked) "haiku"))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (&rest _) (push 'prompt asked) "fix its feed")))
        ;; Act.
        (zettel-workspace-create-oneshot-with-model)
        ;; Assert.
        (should (equal (reverse asked) '(model prompt)))))))

(ert-deftest zettel-workspace-verbs-oneshot-commands-share-the-one-shot-composition ()
  "Both one-shot commands compose through
`zettel-workspace-verbs--create-oneshot='."
  (let (calls prompts)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-oneshot-reads prompts
        (cl-letf (((symbol-function 'zettel-workspace-verbs--create-oneshot)
                   (lambda (command pick-model about-current repository-fn)
                     (push (list command pick-model about-current repository-fn) calls))))
          ;; Act.
          (zettel-workspace-create-oneshot nil)
          (zettel-workspace-create-oneshot-for-current-workspace t)
          (zettel-workspace-create-explanation-engine-oneshot t)
          ;; Assert.
          (should (equal (reverse calls)
                         '((zettel-workspace-create-oneshot nil nil zettel-workspace-verbs--zettel-repository)
                           (zettel-workspace-create-oneshot-for-current-workspace t t zettel-workspace-verbs--oneshot-repository)
                           (zettel-workspace-create-explanation-engine-oneshot
                            t nil zettel-workspace-verbs--explanation-engine-repository)))))))))

(ert-deftest zettel-workspace-verbs-oneshot-with-model-is-the-zettel-oneshot-asking-for-the-model ()
  "`SPC TAB C-o\=' is `SPC TAB o\=' with the model asked for."
  ;; Arrange.
  (let (calls)
    (cl-letf (((symbol-function 'zettel-workspace-create-oneshot)
               (lambda (&optional pick-model) (push pick-model calls))))
      ;; Act.
      (zettel-workspace-create-oneshot-with-model)
      ;; Assert.
      (should (equal calls '(t))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-with-model-asks-for-the-model ()
  "`SPC TAB C-S-o\=' is `SPC TAB O\=' with the model asked for."
  ;; Arrange.
  (let (calls)
    (cl-letf (((symbol-function 'zettel-workspace-create-explanation-engine-oneshot)
               (lambda (&optional pick-model) (push pick-model calls))))
      ;; Act.
      (zettel-workspace-create-explanation-engine-oneshot-with-model)
      ;; Assert.
      (should (equal calls '(t))))))

(ert-deftest zettel-workspace-verbs-oneshot-with-model-sends-the-model-it-read ()
  "`SPC TAB C-o\=' sends the model it read, through the real one-shot path."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces)))
        (order nil))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace-verbs--read-model)
                   (lambda (_repository) (push 'model order) "sonnet"))
                  ((symbol-function 'zettel-workspace-verbs--read-prompt)
                   (lambda (_p &optional _history-file _unseeded) (push 'prompt order) "commission")))
          ;; Act.
          (zettel-workspace-create-oneshot-with-model)
          ;; Assert.
          (should (equal (sort order #'string<) '(model prompt)))
          (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :model) "sonnet")))))))

(ert-deftest zettel-workspace-verbs-oneshot-for-current-workspace-lands-in-the-current-workspaces-repository ()
  "`SPC TAB M-o\=' takes the current workspace\='s repository, not zettel\='s."
  ;; Arrange: Zettel's repository is on the roster beside repo-one.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces))))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "fix its feed")))
          ;; Act.
          (zettel-workspace-create-oneshot-for-current-workspace nil)
          ;; Assert.
          (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                         (zettel-workspace-test-verbs--repo-ref))))))))

(ert-deftest zettel-workspace-verbs-oneshot-repository-is-the-current-workspaces ()
  "`SPC TAB M-o\=''s resolver takes the repository the current workspace sits in."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
               (lambda (&rest _) (zettel-workspace-test-verbs--repo-space))))
      ;; Act / Assert.
      (should (equal (zettel-workspace-verbs--oneshot-repository) (zettel-workspace-test-verbs--repo-ref))))))

;;;; ---- Create: the explanation-engine one-shot ----

(defvar zettel-workspace-daemon-multi-repo-root)

(defun zettel-workspace-test-verbs--ee-spaces ()
  "Return two spaces: the explanation-engine checkout, and the current workspace's."
  (list (zettel-workspace-test-verbs--space
         (zettel-workspace-test-verbs--repo-ref "ee-repo" "/tmp/zettel-workspace-test/work/explanation-engine")
         "explanation-engine" nil)
        (zettel-workspace-test-verbs--space
         (zettel-workspace-test-verbs--repo-ref) "repo-one" (list (zettel-workspace-test-verbs--row)))))

(defmacro zettel-workspace-test-verbs--with-ee (root &rest body)
  "Run BODY with `MULTI_REPO_ROOT\=' at ROOT and the explanation-engine roster.
The Chess.com features are on, which the explanation-engine commands need.
Paths canonicalize by trailing-slash removal alone, so the fixture
directories need not exist."
  (declare (indent 1))
  `(let ((zettel-workspace-chesscom-features t)
         (zettel-workspace-daemon-multi-repo-root ,root)
         (zettel-workspace-roster-view
          (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--ee-spaces))))
     (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
       ,@body)))

(defmacro zettel-workspace-test-verbs--with-mousecat (&rest body)
  "Run BODY with mousecat on the roster at /tmp/zettel-workspace-test/MouseCat.
Paths canonicalize by trailing-slash removal alone, so the fixture
directory need not exist."
  (declare (indent 0))
  `(let ((zettel-workspace-verbs--mousecat-directory "/tmp/zettel-workspace-test/MouseCat")
         (zettel-workspace-roster-view
          (zettel-workspace-test-verbs--roster
           nil nil
           (list (zettel-workspace-test-verbs--space
                  (zettel-workspace-test-verbs--repo-ref "mc-repo" "/tmp/zettel-workspace-test/MouseCat")
                  "MouseCat" nil)
                 (zettel-workspace-test-verbs--space
                  (zettel-workspace-test-verbs--repo-ref) "repo-one" (list (zettel-workspace-test-verbs--row)))))))
     (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
       ,@body)))

(ert-deftest zettel-workspace-verbs-mousecat-oneshot-creates-in-the-mousecat-repository ()
  "`SPC TAB O=' sends a one-shot to the mousecat checkout, with no context, not the
current repository."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (zettel-workspace-test-verbs--with-mousecat
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional _history-file _unseeded) "commission")))
        ;; Act.
        (zettel-workspace-create-mousecat-oneshot nil)
        ;; Assert.
        (let ((request (zettel-workspace-test-verbs--request :create)))
          (should (equal (plist-get request :repository)
                         (zettel-workspace-test-verbs--repo-ref "mc-repo" "/tmp/zettel-workspace-test/MouseCat")))
          (should (eq (plist-get (plist-get request :form) :arm) :one-shot))
          (should-not (plist-get (plist-get (plist-get request :form) :value) :context)))))))

(ert-deftest zettel-workspace-verbs-mousecat-oneshot-refuses-when-the-repository-is-not-on-the-roster ()
  "A mousecat checkout missing from the roster is refused before the commission is
read."
  (zettel-workspace-test-verbs--with nil
    (let ((zettel-workspace-roster-view (zettel-workspace-test-verbs--roster nil nil nil))
          (zettel-workspace-verbs--mousecat-directory "/tmp/zettel-workspace-test/MouseCat"))
      (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name)
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional _history-file _unseeded) (error "the commission must not be read"))))
        ;; Act / Assert.
        (should-error (zettel-workspace-create-mousecat-oneshot nil) :type 'user-error)
        (should-not zettel-workspace-test-verbs--sent)))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-creates-in-the-explanation-engine-repository ()
  "`SPC TAB O=' sends a one-shot to the explanation-engine checkout, not the
current repository."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional _history-file _unseeded) "commission")))
        ;; Act.
        (zettel-workspace-create-explanation-engine-oneshot nil)
        ;; Assert.
        (let ((request (zettel-workspace-test-verbs--request :create)))
          (should (equal (plist-get request :repository)
                         (zettel-workspace-test-verbs--repo-ref
                          "ee-repo" "/tmp/zettel-workspace-test/work/explanation-engine")))
          (should (eq (plist-get (plist-get request :form) :arm) :one-shot)))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-sends-no-context ()
  "The explanation-engine one-shot names no context workspace."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional _history-file _unseeded) "commission")))
        ;; Act.
        (zettel-workspace-create-explanation-engine-oneshot nil)
        ;; Assert.
        (should-not (plist-get (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form)
                                          :value)
                               :context))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-needs-no-current-workspace ()
  "The repository is fixed, so commissioning from no workspace still creates."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
      (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws) (lambda (&rest _) nil))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional _history-file _unseeded) "commission")))
        ;; Act.
        (zettel-workspace-create-explanation-engine-oneshot nil)
        ;; Assert.
        (should (zettel-workspace-test-verbs--request :create))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-refuses-without-multi-repo-root ()
  "An unset `MULTI_REPO_ROOT=' is refused and logged as an error before the
commission is read.
The one request it sends tells the current workspace of the unset root."
  ;; Arrange.
  (let (logged)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-ee nil
        (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                   (zettel-workspace-test--record-into logged))
                  ((symbol-function 'zettel-workspace-verbs--read-prompt)
                   (lambda (_p &optional _history-file _unseeded) (error "the commission must not be read"))))
          ;; Act.
          (let ((err (should-error (zettel-workspace-create-explanation-engine-oneshot nil) :type 'user-error)))
            ;; Assert.
            (should (string-match-p "MULTI_REPO_ROOT is unset" (cadr err)))
            (should (equal (mapcar #'car zettel-workspace-test-verbs--sent) '(:report-unconfigured-feature)))
            (should (string-match-p "SPC TAB C-S-o"
                                    (plist-get (plist-get (plist-get (cdr (car zettel-workspace-test-verbs--sent)) :feature)
                                                          :value)
                                               :refused)))
            (should (member "elisp.verbs.explanation-engine-repository-unresolved cause=multi-repo-root-unset"
                            logged))))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-commands-refuse-while-the-chesscom-features-are-off ()
  "With the Chess.com features off, the commands refuse before the commission is
read.
The one request they send tells the current workspace the features are off."
  ;; Arrange.
  (let (logged)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
        (let ((zettel-workspace-chesscom-features nil))
          (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
                    ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "ws-one")))
                    ((symbol-function 'zettel-workspace--emit-warn)
                     (zettel-workspace-test--record-into logged))
                    ((symbol-function 'zettel-workspace-verbs--read-prompt)
                     (lambda (_p &optional _history-file _unseeded) (error "the commission must not be read"))))
            ;; Act.
            (let ((err (should-error (zettel-workspace-create-explanation-engine-oneshot nil) :type 'user-error)))
              ;; Assert.
              (should (string-match-p "ZETTEL_CHESSCOM=on" (cadr err)))
              (should (equal (mapcar #'car zettel-workspace-test-verbs--sent) '(:report-unconfigured-feature)))
              (should (eq (plist-get (plist-get (cdr (car zettel-workspace-test-verbs--sent)) :feature) :arm)
                          :chesscom-features))
              (should (member "elisp.verbs.explanation-engine-repository-unresolved cause=chesscom-features-off"
                              logged)))))))))

(ert-deftest zettel-workspace-verbs-explanation-engine-oneshot-refuses-when-the-repository-is-not-on-the-roster ()
  "An explanation-engine checkout missing from the roster is refused and logged as
a warning."
  ;; Arrange.
  (let (logged)
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/elsewhere"
        (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into logged))
                  ((symbol-function 'zettel-workspace-verbs--read-prompt)
                   (lambda (_p &optional _history-file _unseeded) (error "the commission must not be read"))))
          ;; Act.
          (let ((err (should-error (zettel-workspace-create-explanation-engine-oneshot nil) :type 'user-error)))
            ;; Assert.
            (should (string-match-p "not on the roster; register it with SPC TAB p" (cadr err)))
            (should-not zettel-workspace-test-verbs--sent)
            (should (member (concat "elisp.verbs.explanation-engine-repository-unregistered"
                                    " root=/tmp/zettel-workspace-test/elsewhere"
                                    " main=/tmp/zettel-workspace-test/elsewhere/explanation-engine")
                            logged))))))))

;;;; ---- Create: the roster lookup of a fixed repository ----

(ert-deftest zettel-workspace-verbs-roster-repository-at-answers-the-matching-section ()
  "The section whose canonical directory is MAIN answers its `RepositoryRef'."
  (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
    ;; Act / Assert.
    (should (equal (zettel-workspace-verbs--roster-repository-at "/tmp/zettel-workspace-test/work/explanation-engine")
                   (zettel-workspace-test-verbs--repo-ref
                    "ee-repo" "/tmp/zettel-workspace-test/work/explanation-engine")))))

(ert-deftest zettel-workspace-verbs-roster-repository-at-canonicalizes-the-space-directory ()
  "A repository space's directory with a trailing slash still matches its canonical
MAIN."
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster
          nil nil
          (list (zettel-workspace-test-verbs--space
                 (zettel-workspace-test-verbs--repo-ref "slash" "/tmp/zettel-workspace-test/x/") "x" nil)))))
    (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
      ;; Act / Assert.
      (should (equal (plist-get (zettel-workspace-verbs--roster-repository-at "/tmp/zettel-workspace-test/x") :id)
                     "slash")))))

(ert-deftest zettel-workspace-verbs-roster-repository-at-answers-nil-for-no-section ()
  "A directory no section carries answers nil, leaving the refusal to the caller."
  (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
    ;; Act / Assert.
    (should-not (zettel-workspace-verbs--roster-repository-at "/tmp/zettel-workspace-test/nowhere"))))

(ert-deftest zettel-workspace-verbs-fixed-repository-creates-share-the-roster-lookup ()
  "The explanation-engine repository is found by
`zettel-workspace-verbs--roster-repository-at'."
  ;; Arrange.
  (let (asked)
    (zettel-workspace-test-verbs--with-ee "/tmp/zettel-workspace-test/work"
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace-verbs--roster-repository-at)
                   (lambda (main) (push main asked) (list :id main))))
          ;; Act.
          (zettel-workspace-verbs--zettel-repository)
          (zettel-workspace-verbs--explanation-engine-repository)
          ;; Assert.
          (should (equal (reverse asked)
                         '("/tmp/zettel-workspace-test/doom"
                           "/tmp/zettel-workspace-test/work/explanation-engine"))))))))

;;;; ---- Create: the shared one-shot composition ----

(ert-deftest zettel-workspace-verbs-create-oneshot-helper-logs-its-command-and-sends-a-one-shot ()
  "The shared one-shot composition logs the COMMAND it was handed and sends a
one-shot."
  ;; Arrange.
  (let (logs)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into logs))
                ((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
                 (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
                ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) "commission")))
        ;; Act.
        (zettel-workspace-verbs--create-oneshot 'some-oneshot-command nil nil
                                          #'zettel-workspace-verbs--oneshot-repository)
        ;; Assert.
        (should (member "elisp.verbs.create-invoked command=some-oneshot-command" logs))
        (should (eq (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form) :arm)
                    :one-shot))))))

;;;; ---- Create: the required-prompt reader ----

(ert-deftest zettel-workspace-verbs-read-required-prompt-returns-the-text-as-read ()
  "A non-blank answer comes back untouched, surrounding whitespace included."
  ;; Arrange.
  (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) " ask \n")))
    ;; Act / Assert.
    (should (equal (zettel-workspace-verbs--read-required-prompt "Q: " "refused") " ask \n"))))

(ert-deftest zettel-workspace-verbs-read-required-prompt-refuses-a-blank-answer ()
  "A whitespace-only answer is refused with the caller's refusal."
  ;; Arrange.
  (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (_p &optional _history-file _unseeded) " \t\n")))
    ;; Act.
    (let ((err (should-error (zettel-workspace-verbs--read-required-prompt "Q: " "it IS its prompt")
                             :type 'user-error)))
      ;; Assert.
      (should (equal (cadr err) "zettel: it IS its prompt")))))

;;;; ---- Create: the prompt's color ----

(ert-deftest zettel-workspace-verbs-read-prompt-string-draws-the-prompt-purple ()
  "The prompt text handed to the minibuffer carries the one purple."
  ;; Arrange.
  (let (seen)
    (cl-letf (((symbol-function 'read-string)
               (lambda (prompt &rest _) (setq seen prompt) "x")))
      ;; Act.
      (zettel-workspace-verbs--read-prompt-string "One-shot (doom): " nil))
    ;; Assert.
    (should (equal (substring-no-properties seen) "One-shot (doom): "))
    (should (equal (plist-get (get-text-property 0 'face seen) :foreground)
                   zettel-workspace--color-merging-purple))))

;;;; ---- Create: no creation prompt is seeded from the composer ----

(defun zettel-workspace-test-verbs--read-prompt-with-a-draft ()
  "Read a prompt from a workspace whose composer holds a draft.
Return a plist of the `:initial' text the read was offered and whether the
composer was `:read'."
  (let (offered composer-read)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "ws"))
              ((symbol-function 'zettel-workspace--read-input-buffer)
               (lambda (_ws) (setq composer-read t) "  the draft  "))
              ((symbol-function 'read-string)
               (lambda (_prompt initial &rest _) (setq offered initial) "typed")))
      (zettel-workspace-verbs--read-prompt "Commission: "))
    (list :initial offered :read composer-read)))

(ert-deftest zettel-workspace-verbs-read-prompt-offers-no-initial-text ()
  "A creation prompt starts empty though the composer holds a draft."
  ;; Act.
  (let ((read (zettel-workspace-test-verbs--read-prompt-with-a-draft)))
    ;; Assert.
    (should-not (plist-get read :initial))))

(ert-deftest zettel-workspace-verbs-read-prompt-never-reads-the-composer ()
  "A creation prompt leaves the composer unread."
  ;; Act.
  (let ((read (zettel-workspace-test-verbs--read-prompt-with-a-draft)))
    ;; Assert.
    (should-not (plist-get read :read))))

(ert-deftest zettel-workspace-verbs-read-prompt-without-a-workspace-logs-no-missing-composer ()
  "A read outside a workspace records no missing composer: it never looks."
  ;; Arrange.
  (let (logged)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log)
               (lambda (&rest _) (setq logged t)))
              ((symbol-function 'read-string)
               (lambda (_prompt initial &rest _) initial)))
      ;; Act.
      (zettel-workspace-verbs--read-prompt "Commission: "))
    ;; Assert.
    (should-not logged)))

(ert-deftest zettel-workspace-verbs-read-prompt-with-a-history-file-offers-no-initial-text ()
  "A persisted-history prompt starts empty though the composer holds a draft."
  ;; Arrange.
  (let (offered)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () "ws"))
              ((symbol-function 'zettel-workspace--read-input-buffer)
               (lambda (_ws) "  the draft  "))
              ((symbol-function 'zettel-workspace-verbs--read-string-persisted)
               (lambda (_prompt initial _file) (setq offered (list initial)) "typed")))
      ;; Act.
      (zettel-workspace-verbs--read-prompt "Commission: " "/tmp/h.el"))
    ;; Assert.
    (should (equal offered '(nil)))))

;;;; ---- Create: C-r searches the prompt history ----

(defvar zettel-workspace-test-verbs--minibuffer-bindings nil
  "Bindings recorded by `zettel-workspace-test-verbs--minibuffer-keys', newest
first.")

(defun zettel-workspace-test-verbs--minibuffer-keys (keys)
  "Return a `read-string' stub that records what KEYS are bound to.
The stub stands in for a minibuffer whose own local map binds `C-r' to
`evil-paste-from-register' and RET to `exit-minibuffer', as Doom's does.
It runs `minibuffer-setup-hook' as the real minibuffer does, then pushes
an alist of each key in KEYS and its local binding onto
`zettel-workspace-test-verbs--minibuffer-bindings'."
  (lambda (&rest _)
    (with-temp-buffer
      (let ((own (make-sparse-keymap)))
        (define-key own (kbd "C-r") #'evil-paste-from-register)
        (define-key own (kbd "RET") #'exit-minibuffer)
        (use-local-map own))
      (run-hooks 'minibuffer-setup-hook)
      (push (mapcar (lambda (key) (cons key (lookup-key (current-local-map) (kbd key))))
                    keys)
            zettel-workspace-test-verbs--minibuffer-bindings)
      "typed")))

(defun zettel-workspace-test-verbs--prompt-bindings (keys &optional history-file)
  "Read a creation prompt and return the bindings of KEYS in its minibuffer.
HISTORY-FILE is passed to `zettel-workspace-verbs--read-prompt'."
  (let ((zettel-workspace-test-verbs--minibuffer-bindings nil))
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'read-string) (zettel-workspace-test-verbs--minibuffer-keys keys)))
      (zettel-workspace-verbs--read-prompt "Commission: " history-file))
    (car zettel-workspace-test-verbs--minibuffer-bindings)))

(ert-deftest zettel-workspace-verbs-read-prompt-c-r-searches-history-backward ()
  "`C-r' in a creation prompt is the history isearch, not Doom's register paste."
  ;; Act.
  (let ((bindings (zettel-workspace-test-verbs--prompt-bindings '("C-r"))))
    ;; Assert.
    (should (eq (alist-get "C-r" bindings nil nil #'equal) #'isearch-backward))))

(ert-deftest zettel-workspace-verbs-read-prompt-with-a-history-file-c-r-searches-history-backward ()
  "`C-r' searches the history in a prompt whose history lives in a file too."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Act.
    (let ((bindings (zettel-workspace-test-verbs--prompt-bindings '("C-r") file)))
      ;; Assert.
      (should (eq (alist-get "C-r" bindings nil nil #'equal) #'isearch-backward)))))

(ert-deftest zettel-workspace-verbs-read-prompt-keeps-the-minibuffer-s-other-keys ()
  "The history map covers only `C-r'; the minibuffer's own keys still answer."
  ;; Act.
  (let ((bindings (zettel-workspace-test-verbs--prompt-bindings '("RET"))))
    ;; Assert.
    (should (eq (alist-get "RET" bindings nil nil #'equal) #'exit-minibuffer))))

(ert-deftest zettel-workspace-verbs-read-prompt-history-map-stays-in-its-own-minibuffer ()
  "A minibuffer opened after the creation prompt keeps its own `C-r'."
  (let ((zettel-workspace-test-verbs--minibuffer-bindings nil))
    ;; Arrange.
    (zettel-workspace-test-verbs--prompt-bindings '("C-r"))
    ;; Act.
    (funcall (zettel-workspace-test-verbs--minibuffer-keys '("C-r")))
    ;; Assert.
    (should (eq (alist-get "C-r" (car zettel-workspace-test-verbs--minibuffer-bindings) nil nil #'equal)
                #'evil-paste-from-register))))

(ert-deftest zettel-workspace-verbs-prompt-history-map-binds-c-r-to-isearch-backward ()
  "The map installed over a creation prompt's minibuffer puts `C-r' on the search."
  ;; Act / Assert.
  (should (eq (lookup-key zettel-workspace-verbs--prompt-history-map (kbd "C-r"))
              #'isearch-backward)))

;;;; ---- Create: the persisted prompt history ----

(defmacro zettel-workspace-test-verbs--with-history-file (var &rest body)
  "Run BODY with VAR naming a history file in a fresh temporary directory."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "zettel-workspace-test-history-" t))
          (,var (expand-file-name "history.el" dir)))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defun zettel-workspace-test-verbs--fake-minibuffer (typed &optional during ending)
  "Return a `read-string' stub standing in for the minibuffer.
The stub inserts its INITIAL input, runs `minibuffer-setup-hook' as the
real minibuffer does, then inserts each string of TYPED as a separate
edit.  DURING, when given, is called with the HIST value after the edits,
while the read is still open.  ENDING `quit' signals a quit instead of
returning the text."
  (lambda (_prompt initial hist)
    (with-temp-buffer
      (when initial (insert initial))
      (run-hooks 'minibuffer-setup-hook)
      (dolist (text typed)
        (goto-char (point-max))
        (insert text))
      (when during (funcall during (symbol-value hist)))
      (if (eq ending 'quit)
          (signal 'quit nil)
        (buffer-string)))))

(ert-deftest zettel-workspace-verbs-persisted-history-entries-blank-text-adds-nothing ()
  "A blank text leaves the history as it was."
  ;; Act / Assert.
  (should (equal (zettel-workspace-verbs--persisted-history-entries " \n" '("a" "b")) '("a" "b"))))

(ert-deftest zettel-workspace-verbs-persisted-history-entries-moves-an-equal-entry-to-the-head ()
  "A text already in the history appears once, at its head."
  ;; Act / Assert.
  (should (equal (zettel-workspace-verbs--persisted-history-entries "b" '("a" "b" "c")) '("b" "a" "c"))))

(ert-deftest zettel-workspace-verbs-persisted-history-entries-cut-to-history-length ()
  "The history is cut to `history-length'."
  ;; Arrange.
  (let ((history-length 2))
    ;; Act / Assert.
    (should (equal (zettel-workspace-verbs--persisted-history-entries "new" '("a" "b")) '("new" "a")))))

(ert-deftest zettel-workspace-verbs-persisted-history-load-absent-file-is-empty ()
  "A history file that does not exist yet is an empty history."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Act / Assert.
    (should-not (zettel-workspace-verbs--persisted-history-load file))))

(ert-deftest zettel-workspace-verbs-persisted-history-load-invalid-file-is-logged-and-signalled ()
  "A history file holding anything but a list of strings is a broken invariant."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (zettel-workspace--write-sexp-file file '("ok" 42))
    (let (logged)
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into logged)))
        ;; Act.
        (should-error (zettel-workspace-verbs--persisted-history-load file)))
      ;; Assert.
      (should (= (length logged) 1))
      (should (string-match-p "persisted-history-invalid" (car logged)))
      (should (string-match-p (regexp-quote file) (car logged))))))

(ert-deftest zettel-workspace-verbs-read-persisted-saves-each-edit-before-the-read-ends ()
  "Text typed into the minibuffer is on disk while the read is still open.
That is what survives a crash: nothing waits for the read to end."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (zettel-workspace--write-sexp-file file '("older"))
    (let (on-disk)
      (cl-letf (((symbol-function 'read-string)
                 (zettel-workspace-test-verbs--fake-minibuffer
                  '("fix " "the bug")
                  (lambda (_hist) (setq on-disk (zettel-workspace--read-sexp-file file))))))
        ;; Act.
        (zettel-workspace-verbs--read-string-persisted "Q: " nil file))
      ;; Assert.
      (should (equal on-disk '("fix the bug" "older"))))))

(ert-deftest zettel-workspace-verbs-read-persisted-offers-the-file-history ()
  "The read's history, walked by `M-p' and the up arrow, is the file's."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (zettel-workspace--write-sexp-file file '("draft before the crash" "older"))
    (let (offered)
      (cl-letf (((symbol-function 'read-string)
                 (zettel-workspace-test-verbs--fake-minibuffer
                  '("x") (lambda (hist) (setq offered hist)))))
        ;; Act.
        (zettel-workspace-verbs--read-string-persisted "Q: " nil file))
      ;; Assert.
      (should (equal offered '("draft before the crash" "older"))))))

(ert-deftest zettel-workspace-verbs-read-persisted-submit-leaves-the-text-at-the-head-once ()
  "A submitted text heads the saved history exactly once."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (zettel-workspace--write-sexp-file file '("older"))
    (cl-letf (((symbol-function 'read-string)
               (zettel-workspace-test-verbs--fake-minibuffer '("do" " it"))))
      ;; Act.
      (let ((text (zettel-workspace-verbs--read-string-persisted "Q: " nil file)))
        ;; Assert.
        (should (equal text "do it"))
        (should (equal (zettel-workspace--read-sexp-file file) '("do it" "older")))))))

(ert-deftest zettel-workspace-verbs-read-persisted-quit-keeps-the-draft ()
  "A quit read keeps its typed text in the history and still quits."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (cl-letf (((symbol-function 'read-string)
               (zettel-workspace-test-verbs--fake-minibuffer '("half a thought") nil 'quit)))
      ;; Act.
      (should (eq (condition-case nil
                      (progn (zettel-workspace-verbs--read-string-persisted "Q: " nil file) 'returned)
                    (quit 'quit))
                  'quit)))
    ;; Assert.
    (should (equal (zettel-workspace--read-sexp-file file) '("half a thought")))))

(ert-deftest zettel-workspace-verbs-read-persisted-browsed-entry-keeps-the-draft ()
  "Showing an existing entry, as `M-p' does, does not displace the saved draft."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (zettel-workspace--write-sexp-file file '("older"))
    (let (on-disk)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt _initial _hist)
                   (with-temp-buffer
                     (run-hooks 'minibuffer-setup-hook)
                     (insert "my draft")
                     (erase-buffer)
                     (insert "older")
                     (setq on-disk (zettel-workspace--read-sexp-file file))
                     (signal 'quit nil)))))
        ;; Act.
        (should (eq (condition-case nil
                        (progn (zettel-workspace-verbs--read-string-persisted "Q: " nil file) 'returned)
                      (quit 'quit))
                    'quit)))
      ;; Assert.
      (should (equal on-disk '("my draft" "older")))
      (should (equal (zettel-workspace--read-sexp-file file) '("my draft" "older"))))))

(ert-deftest zettel-workspace-verbs-read-persisted-cleared-minibuffer-keeps-the-draft ()
  "Emptying the minibuffer does not erase the saved draft."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt _initial _hist)
                 (with-temp-buffer
                   (run-hooks 'minibuffer-setup-hook)
                   (insert "my draft")
                   (erase-buffer)
                   (signal 'quit nil)))))
      ;; Act.
      (condition-case nil
          (zettel-workspace-verbs--read-string-persisted "Q: " nil file)
        (quit nil)))
    ;; Assert.
    (should (equal (zettel-workspace--read-sexp-file file) '("my draft")))))

(ert-deftest zettel-workspace-verbs-read-persisted-failed-save-aborts-the-read ()
  "A save that fails mid-read aborts the read and is logged with its file."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (let (logged returned)
      (cl-letf (((symbol-function 'rename-file)
                 (lambda (&rest _) (signal 'file-error '("disk full"))))
                ((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into logged))
                ((symbol-function 'read-string)
                 (zettel-workspace-test-verbs--fake-minibuffer '("words"))))
        ;; Act.
        (should-error (setq returned (zettel-workspace-verbs--read-string-persisted "Q: " nil file))
                      :type 'file-error))
      ;; Assert.
      (should-not returned)
      (should-not (file-exists-p file))
      (should logged)
      (should (cl-every (lambda (line) (string-match-p (regexp-quote file) line)) logged)))))

(ert-deftest zettel-workspace-verbs-read-prompt-with-a-history-file-reads-persisted ()
  "A creation prompt given a history file keeps its history in that file."
  ;; Arrange.
  (let (read-with)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace-verbs--read-string-persisted)
               (lambda (_prompt _initial file) (setq read-with file) "text")))
      ;; Act.
      (zettel-workspace-verbs--read-prompt "Commission: " "/tmp/h.el"))
    ;; Assert.
    (should (equal read-with "/tmp/h.el"))))

(ert-deftest zettel-workspace-verbs-oneshot-reads-its-commission-with-the-oneshot-history ()
  "The one-shot commission prompt keeps its history in the one-shot file."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange.
    (let (history-files)
      (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref)))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (_p &optional history-file _unseeded) (push history-file history-files) "commission")))
        ;; Act.
        (zettel-workspace-create-oneshot nil))
      ;; Assert.
      (should (equal history-files (list (zettel-workspace-verbs--oneshot-history-file)))))))

(ert-deftest zettel-workspace-verbs-oneshot-history-file-lives-in-the-global-state-dir ()
  "The one-shot history is process-wide, under the global state directory."
  ;; Act / Assert.
  (should (equal (file-name-directory (zettel-workspace-verbs--oneshot-history-file))
                 (zettel-workspace--global-state-dir))))

;;;; ---- Create: Zettel's own repository ----

(defmacro zettel-workspace-test-verbs--with-zettel-repo (common-dir &rest body)
  "Run BODY with Zettel's module root resolving to COMMON-DIR.
COMMON-DIR is the git common-dir `zettel-workspace--repo-key-for-dir' answers
for the module root (nil: not a git repository).  Paths canonicalize by
trailing-slash removal alone, so the fixture directories need not exist."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace--repo-key-for-dir) (lambda (_dir) ,common-dir))
             ((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
     ,@body))

(defun zettel-workspace-test-verbs--zettel-spaces ()
  "Return two spaces: Zettel's repository, and the current workspace's other one."
  (list (zettel-workspace-test-verbs--space
         (zettel-workspace-test-verbs--repo-ref "zettel-workspace-repo" "/tmp/zettel-workspace-test/doom")
         "doom" nil)
        (zettel-workspace-test-verbs--space
         (zettel-workspace-test-verbs--repo-ref) "repo-one" (list (zettel-workspace-test-verbs--row)))))

;;;; ---- Create: the three standard workspace commands ----

(defmacro zettel-workspace-test-verbs--with-standard-creates (&rest body)
  "Run BODY on a roster holding doom\='s and the current workspace\='s repositories.
The module root resolves to doom\='s checkout, the prompt answers \"do a thing\"
and the current workspace sits in the other repository."
  (declare (indent 0))
  `(let ((zettel-workspace-roster-view
          (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)) nil
                                         (zettel-workspace-test-verbs--zettel-spaces))))
     (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
       (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
         (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
                    (lambda (p &optional _history-file _unseeded)
                      (push p zettel-workspace-test-verbs--asked-prompts)
                      "do a thing")))
           (let ((zettel-workspace-test-verbs--asked-prompts nil))
             ,@body))))))

(defvar zettel-workspace-test-verbs--asked-prompts nil
  "The prompt labels `zettel-workspace-test-verbs--with-standard-creates' saw,
newest first.")

(defun zettel-workspace-test-verbs--create-form-value ()
  "Return the standard form\='s fields of the recorded create request."
  (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form) :value))

(defconst zettel-workspace-test-verbs--doom-repo-ref
  '(:id "zettel-workspace-repo" :dir "/tmp/zettel-workspace-test/doom")
  "The `RepositoryRef\=' of doom\='s checkout in the fixture roster.")

(ert-deftest zettel-workspace-verbs-create-workspace-lands-in-doom-whatever-the-current-repository ()
  "`SPC TAB n=' sends doom='s repository although the current workspace sits in
another."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    ;; Act.
    (zettel-workspace-create-workspace)
    ;; Assert.
    (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :repository)
                   (zettel-workspace-test-verbs--repo-ref "zettel-workspace-repo" "/tmp/zettel-workspace-test/doom")))))

(ert-deftest zettel-workspace-verbs-create-workspace-asks-only-the-prompt ()
  "`SPC TAB n\=' asks neither a repository, a name nor a model."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (error "`SPC TAB n' asks for no repository or model")))
              ((symbol-function 'read-string)
               (lambda (&rest _) (error "`SPC TAB n' asks for no name"))))
      ;; Act.
      (zettel-workspace-create-workspace)
      ;; Assert.
      (let ((standard (zettel-workspace-test-verbs--create-form-value)))
        (should (equal (plist-get standard :initial-prompt) (zettel-workspace-verbs--said "do a thing")))
        (should-not (plist-get standard :name))
        (should-not (plist-get (zettel-workspace-test-verbs--request :create) :model))))))

(ert-deftest zettel-workspace-verbs-create-workspace-prompt-names-doom ()
  "`SPC TAB n\=' asks `Initial prompt (doom): \='."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    ;; Act.
    (zettel-workspace-create-workspace)
    ;; Assert.
    (should (equal zettel-workspace-test-verbs--asked-prompts '("Initial prompt (doom): ")))))

(ert-deftest zettel-workspace-verbs-create-workspace-is-primary ()
  "`SPC TAB n\=' is never a child: its relationship is peer."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    ;; Act.
    (zettel-workspace-create-workspace)
    ;; Assert.
    (should (equal (zettel-workspace-test-verbs--relationship (zettel-workspace-test-verbs--request :create))
                   '(:arm :peer)))))

(ert-deftest zettel-workspace-verbs-create-workspace-works-without-a-current-workspace ()
  "`SPC TAB n\=' derives nothing from the current workspace, so none is needed."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
      ;; Act.
      (zettel-workspace-create-workspace)
      ;; Assert.
      (should (zettel-workspace-test-verbs--request :create)))))

(ert-deftest zettel-workspace-verbs-create-workspace-blank-prompt-sends-no-initial-prompt ()
  "A blank prompt makes an idle workspace: no initial prompt is sent."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (_p &optional _history-file _unseeded) "   ")))
      ;; Act.
      (zettel-workspace-create-workspace)
      ;; Assert.
      (should-not (plist-get (zettel-workspace-test-verbs--create-form-value) :initial-prompt)))))

(ert-deftest zettel-workspace-verbs-create-workspace-refuses-when-doom-is-not-on-the-roster ()
  "`SPC TAB n=' refuses, and sends nothing, when doom='s repository is
unregistered."
  ;; Arrange.
  (zettel-workspace-test-verbs--with-standard-creates
    (let ((zettel-workspace-roster-view (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)))))
      ;; Act.
      (let ((err (should-error (zettel-workspace-create-workspace) :type 'user-error)))
        ;; Assert.
        (should (string-match-p "register it with SPC TAB p" (cadr err)))
        (should-not zettel-workspace-test-verbs--sent)
        (should-not zettel-workspace-test-verbs--asked-prompts)))))

(ert-deftest zettel-workspace-verbs-create-workspace-mousecat-lands-in-mousecat ()
  "`SPC TAB N\=' sends the mousecat checkout and its prompt."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (zettel-workspace-test-verbs--with-mousecat
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (p &optional _history-file _unseeded)
                   (should (equal p "Initial prompt (MouseCat): "))
                   "do a thing")))
        ;; Act.
        (zettel-workspace-create-workspace-mousecat)
        ;; Assert.
        (let ((request (zettel-workspace-test-verbs--request :create)))
          (should (equal (plist-get request :repository)
                         (zettel-workspace-test-verbs--repo-ref "mc-repo" "/tmp/zettel-workspace-test/MouseCat")))
          (should (equal (plist-get (plist-get (plist-get request :form) :value) :initial-prompt)
                         (zettel-workspace-verbs--said "do a thing")))
          (should (equal (zettel-workspace-test-verbs--relationship request) '(:arm :peer)))
          (should-not (plist-get request :model)))))))

(ert-deftest zettel-workspace-verbs-create-workspace-mousecat-refuses-when-the-repository-is-not-on-the-roster ()
  "`SPC TAB N=' refuses, creating nothing, when mousecat is not on the roster, and
logs a warning."
  ;; Arrange.
  (let (logged)
    (zettel-workspace-test-verbs--with nil
      (let ((zettel-workspace-roster-view (zettel-workspace-test-verbs--roster nil nil nil))
            (zettel-workspace-verbs--mousecat-directory "/tmp/zettel-workspace-test/MouseCat"))
        (cl-letf (((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name)
                  ((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into logged)))
          ;; Act.
          (let ((err (should-error (zettel-workspace-create-workspace-mousecat) :type 'user-error)))
            ;; Assert.
            (should (string-match-p "not on the roster; register it with SPC TAB p" (cadr err)))
            (should-not zettel-workspace-test-verbs--sent)
            (should (member "elisp.verbs.mousecat-repository-unregistered main=/tmp/zettel-workspace-test/MouseCat"
                            logged))))))))

(ert-deftest zettel-workspace-verbs-multi-repo-root-unset-with-no-workspace-tells-none ()
  "With no current workspace the unset root is told to no workspace, and logged."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :none :shown nil))))
      (let ((logged nil))
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into logged)))
          ;; Act.
          (zettel-workspace-verbs--report-multi-repo-root-unset "SPC TAB O")
          ;; Assert.
          (should-not zettel-workspace-test-verbs--sent)
          (should (member "elisp.verbs.report-unconfigured-feature-skipped feature=multi_repo_root cause=no-current-workspace"
                          logged)))))))

(ert-deftest zettel-workspace-verbs-report-unconfigured-sends-the-arm-and-what-was-refused ()
  "A gap is sent for the current workspace as its arm and what it refused."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-one"))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "ws-one"))))
      ;; Act.
      (zettel-workspace-verbs--report-unconfigured :chesscom-features "chesscom_features" "SPC TAB N")
      ;; Assert.
      (let ((request (cdr (car zettel-workspace-test-verbs--sent))))
        (should (equal (mapcar #'car zettel-workspace-test-verbs--sent) '(:report-unconfigured-feature)))
        (should (equal (plist-get request :feature)
                       '(:arm :chesscom-features :value (:refused "SPC TAB N"))))))))

(ert-deftest zettel-workspace-verbs-report-unconfigured-with-no-workspace-names-the-feature ()
  "With no current workspace nothing is sent, and the skip names the feature."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () nil))
              ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :none :shown nil))))
      (let ((logged nil))
        (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                   (zettel-workspace-test--record-into logged)))
          ;; Act.
          (zettel-workspace-verbs--report-unconfigured :chesscom-features "chesscom_features" "SPC TAB N")
          ;; Assert.
          (should-not zettel-workspace-test-verbs--sent)
          (should (member "elisp.verbs.report-unconfigured-feature-skipped feature=chesscom_features cause=no-current-workspace"
                          logged)))))))

(ert-deftest zettel-workspace-verbs-create-workspace-in-repository-sends-repository-prompt-and-model ()
  "`SPC TAB C-n\=' sends the picked repository, the prompt and the picked model."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--read-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref "picked" "/tmp/zettel-workspace-test/picked")))
              ((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (p &optional _history-file _unseeded)
                 (should (equal p "Initial prompt (picked): "))
                 "do a thing"))
              ((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) "haiku")))
      ;; Act.
      (zettel-workspace-create-workspace-in-repository)
      ;; Assert.
      (let ((request (zettel-workspace-test-verbs--request :create)))
        (should (equal (plist-get request :repository)
                       (zettel-workspace-test-verbs--repo-ref "picked" "/tmp/zettel-workspace-test/picked")))
        (should (equal (plist-get (plist-get (plist-get request :form) :value) :initial-prompt)
                       (zettel-workspace-verbs--said "do a thing")))
        (should (equal (plist-get request :model) "haiku"))
        (should (equal (zettel-workspace-test-verbs--relationship request) '(:arm :peer)))))))

(ert-deftest zettel-workspace-verbs-create-workspace-in-repository-asks-repository-then-model-then-prompt ()
  "`SPC TAB C-n\=' asks its three questions in that order."
  ;; Arrange.
  (let (asked)
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-repository)
                 (lambda () (push 'repository asked) (zettel-workspace-test-verbs--repo-ref)))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (&rest _) (push 'prompt asked) "do a thing"))
                ((symbol-function 'zettel-workspace-verbs--read-model)
                 (lambda (_repository) (push 'model asked) nil)))
        ;; Act.
        (zettel-workspace-create-workspace-in-repository)
        ;; Assert.
        (should (equal (reverse asked) '(repository model prompt)))))))

(ert-deftest zettel-workspace-verbs-create-workspace-in-repository-blank-model-omits-the-model ()
  "A blank model answer leaves the model to the daemon: none is sent."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--read-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (&rest _) "do a thing"))
              ((symbol-function 'zettel-workspace-verbs--creation-models)
               (lambda (_repository) (plist-get zettel-workspace-test-verbs--catalog :value)))
              ((symbol-function 'completing-read) (lambda (&rest _) "")))
      ;; Act.
      (zettel-workspace-create-workspace-in-repository)
      ;; Assert.
      (should-not (plist-get (zettel-workspace-test-verbs--request :create) :model)))))

(ert-deftest zettel-workspace-verbs-create-workspace-in-repository-quit-at-the-model-sends-nothing ()
  "Quitting the model question aborts the create: nothing is sent."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--read-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt) (lambda (&rest _) "do a thing"))
              ((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) (signal 'quit nil))))
      ;; Act / Assert.
      (should (zettel-workspace-test-verbs--quits-p #'zettel-workspace-create-workspace-in-repository))
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-create-workspace-in-repository-quit-at-the-model-never-asks-the-prompt ()
  "Quitting the model question ends the questions: the prompt is never asked."
  ;; Arrange.
  (let (prompt-asked)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-verbs--read-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref)))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (&rest _) (setq prompt-asked t) "do a thing"))
                ((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) (signal 'quit nil))))
        ;; Act.
        (zettel-workspace-test-verbs--quits-p #'zettel-workspace-create-workspace-in-repository)
        ;; Assert.
        (should-not prompt-asked)))))

(ert-deftest zettel-workspace-verbs-standard-creates-share-one-body ()
  "Every standard create command runs `zettel-workspace-verbs--create-standard='
under its own name."
  ;; Arrange.
  (dolist (case '((zettel-workspace-create-workspace zettel-workspace-verbs--zettel-repository nil)
                  (zettel-workspace-create-workspace-mousecat
                   zettel-workspace-verbs--mousecat-repository nil)
                  (zettel-workspace-create-workspace-in-repository zettel-workspace-verbs--read-repository t)))
    (pcase-let ((`(,command ,repository-fn ,pick-model) case))
      (ert-info ((symbol-name command))
        (let (seen)
          (cl-letf (((symbol-function 'zettel-workspace-verbs--create-standard)
                     (lambda (&rest args) (setq seen args))))
            ;; Act.
            (funcall command)
            ;; Assert.
            (should (equal seen (list command repository-fn pick-model)))))))))

;;;; ---- Create: no creation moves the user ----

(defmacro zettel-workspace-test-verbs--with-create-commands (&rest body)
  "Run BODY with the creation commands' questions answered.
The repository is the current workspace's section, and the prompt and the
name are fixed."
  (declare (indent 0))
  `(let ((zettel-workspace-roster-view
          (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row)) nil
                                         (zettel-workspace-test-verbs--zettel-spaces))))
     (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
       (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
                  (lambda (&rest _) (zettel-workspace-test-verbs--repo-space)))
                 ((symbol-function 'zettel-workspace-verbs--read-repository)
                  (lambda (&rest _) (zettel-workspace-test-verbs--repo-ref)))
                 ((symbol-function 'zettel-workspace-verbs--explanation-engine-repository)
                  (lambda () (zettel-workspace-test-verbs--repo-ref)))
                 ((symbol-function 'zettel-workspace-verbs--mousecat-repository)
                  (lambda () (zettel-workspace-test-verbs--repo-ref)))
                 ((symbol-function 'zettel-workspace-verbs--read-model) (lambda (_repository) nil))
                 ((symbol-function 'zettel-workspace-verbs--read-prompt)
                  (lambda (_p &optional _history-file _unseeded) "do a thing"))
                 ((symbol-function 'zettel-workspace-verbs--read-required-prompt)
                  (lambda (_p _refusal &optional _history-file _unseeded) "a question"))
                 ((symbol-function 'read-string) (lambda (&rest _) "named")))
         ,@body))))

(defconst zettel-workspace-test-verbs--standard-creation-commands
  '(zettel-workspace-create-workspace
    zettel-workspace-create-workspace-mousecat
    zettel-workspace-create-workspace-in-repository
    zettel-workspace-fork-workspace
    zettel-workspace-fork-workspace-static
    zettel-workspace-fork-workspace-into-primary
    zettel-workspace-fork-workspace-into-primary-static)
  "Every command that creates a standard workspace from a keybinding.")

(defun zettel-workspace-test-verbs--create-and-arrive (command)
  "Run creation COMMAND, then deliver the roster arrival of its tab.
Answers the moves the user saw: every workspace switched to and every
project landed on."
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created
                                (zettel-workspace-test-verbs--ref "new-id" "/tmp/zettel-workspace-test/new"))
    (zettel-workspace-test-verbs--with-create-commands
      (funcall command)
      (zettel-workspace-test-verbs--tab-arrives "new-id" "new-ws")
      (list :landed zettel-workspace-test-verbs--selected
            :switched zettel-workspace-test-verbs--tab-switched
            :requested zettel-workspace-test-verbs--switch-requests
            :pending zettel-workspace-verbs--pending-landing))))

(ert-deftest zettel-workspace-verbs-dynamic-create-stands-still ()
  "`SPC TAB n' leaves the user where they are once its tab arrives."
  ;; Arrange / Act.
  (let ((moves (zettel-workspace-test-verbs--create-and-arrive 'zettel-workspace-create-workspace)))
    ;; Assert.
    (should (equal moves '(:landed nil :switched nil :requested nil :pending nil)))))

(ert-deftest zettel-workspace-verbs-child-fork-stands-still ()
  "`SPC TAB c' leaves the user on the parent once the fork's tab arrives."
  ;; Arrange / Act.
  (let ((moves (zettel-workspace-test-verbs--create-and-arrive 'zettel-workspace-fork-workspace)))
    ;; Assert.
    (should (equal moves '(:landed nil :switched nil :requested nil :pending nil)))))

(ert-deftest zettel-workspace-verbs-named-child-fork-stands-still ()
  "`SPC TAB C' leaves the user on the parent once the fork's tab arrives."
  ;; Arrange / Act.
  (let ((moves (zettel-workspace-test-verbs--create-and-arrive 'zettel-workspace-fork-workspace-static)))
    ;; Assert.
    (should (equal moves '(:landed nil :switched nil :requested nil :pending nil)))))

(ert-deftest zettel-workspace-verbs-primary-fork-stands-still ()
  "`SPC TAB f' leaves the user where they are once the fork's tab arrives."
  ;; Arrange / Act.
  (let ((moves (zettel-workspace-test-verbs--create-and-arrive 'zettel-workspace-fork-workspace-into-primary)))
    ;; Assert.
    (should (equal moves '(:landed nil :switched nil :requested nil :pending nil)))))

(ert-deftest zettel-workspace-verbs-named-primary-fork-stands-still ()
  "`SPC TAB F' leaves the user where they are once the fork's tab arrives."
  ;; Arrange / Act.
  (let ((moves (zettel-workspace-test-verbs--create-and-arrive
                'zettel-workspace-fork-workspace-into-primary-static)))
    ;; Assert.
    (should (equal moves '(:landed nil :switched nil :requested nil :pending nil)))))

(ert-deftest zettel-workspace-verbs-no-creation-command-asks-to-select ()
  "Every creation command creates through `zettel-workspace-verb-create' with no
selection argument at all, so a new creation path cannot select by habit."
  (dolist (command zettel-workspace-test-verbs--standard-creation-commands)
    ;; Arrange.
    (let (args)
      (cl-letf (((symbol-function 'zettel-workspace-verb-create)
                 (lambda (&rest a) (setq args a))))
        (zettel-workspace-test-verbs--with nil
          (zettel-workspace-test-verbs--with-create-commands
            ;; Act.
            (funcall command))))
      ;; Assert.
      (should args)
      (should-not (plist-member (cddr args) :select)))))

(ert-deftest zettel-workspace-verbs-create-refuses-a-select-argument ()
  "`zettel-workspace-verb-create' has no SELECT key: asking it to select is an
error."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
    ;; Act / Assert.
    (should-error (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :select t))))

(ert-deftest zettel-workspace-verbs-zettel-repository-refuses-when-the-module-is-in-no-repository ()
  "No git common-dir for the module root is refused and logged as an error."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces)))
        (logged nil))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo nil
        (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                   (zettel-workspace-test--record-into logged)))
          ;; Act / Assert.
          (should-error (zettel-workspace-verbs--zettel-repository) :type 'user-error)
          (should (cl-some (lambda (m)
                             (string-match-p
                              "\\`elisp.verbs.zettel-workspace-repository-unresolved module-root=.+ cause=not-a-git-repository\\'"
                              m))
                           logged)))))))

(ert-deftest zettel-workspace-verbs-zettel-repository-refuses-when-the-repository-is-not-on-the-roster ()
  "Zettel's repository missing from the roster is refused and logged as a warning."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster (list (zettel-workspace-test-verbs--row))))
        (logged nil))
    (zettel-workspace-test-verbs--with nil
      (zettel-workspace-test-verbs--with-zettel-repo "/tmp/zettel-workspace-test/doom/.git"
        (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into logged)))
          ;; Act / Assert.
          (should-error (zettel-workspace-verbs--zettel-repository) :type 'user-error)
          (should (cl-some (lambda (m)
                             (string-match-p
                              "\\`elisp.verbs.zettel-workspace-repository-unregistered module-root=.+ main=/tmp/zettel-workspace-test/doom\\'"
                              m))
                           logged)))))))

(ert-deftest zettel-workspace-verbs-zettel-repository-resolves-through-the-shared-main-worktree-helper ()
  "zettel's repository is found by `zettel-workspace--main-worktree-for-dir', not a
hand-rolled derivation."
  ;; Arrange.
  (let ((zettel-workspace-roster-view
         (zettel-workspace-test-verbs--roster nil nil (zettel-workspace-test-verbs--zettel-spaces)))
        (asked nil))
    (cl-letf (((symbol-function 'zettel-workspace--main-worktree-for-dir)
               (lambda (dir) (push dir asked) "/tmp/zettel-workspace-test/doom"))
              ((symbol-function 'zettel-workspace--repo-key-for-dir)
               (lambda (_dir) (error "the derivation must go through the shared helper")))
              ((symbol-function 'zettel-workspace--path-canonical) #'directory-file-name))
      ;; Act.
      (let ((ref (zettel-workspace-verbs--zettel-repository)))
        ;; Assert.
        (should (equal asked (list (file-name-directory zettel-workspace-metaprompt-file))))
        (should (equal ref (zettel-workspace-test-verbs--repo-ref
                            "zettel-workspace-repo" "/tmp/zettel-workspace-test/doom")))))))

;;;; ---- Repository selection ----

(ert-deftest zettel-workspace-verbs-read-repository-defaults-to-the-current-section ()
  "The repository defaults to the section the current workspace's row sits in."
  (let* ((row (zettel-workspace-test-verbs--row))
         (zettel-workspace-roster-view (zettel-workspace-test-verbs--roster (list row)))
         (seen-default nil))
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p _c &optional _pr _rm _ii _h default)
                   (setq seen-default default) "repo-one")))
        (should (equal (zettel-workspace-verbs--read-repository)
                       (zettel-workspace-test-verbs--repo-ref)))
        (should (equal seen-default "repo-one"))))))

(ert-deftest zettel-workspace-verbs-read-repository-refuses-with-no-spaces ()
  "With no repositories on the roster there is nothing to create in.
The roster is built inline rather than through the fixture: the fixture
supplies a default space precisely so the other tests have one, and
this test needs the genuinely spaceless roster."
  (let ((zettel-workspace-roster-view
         (list :repository (list :spaces nil)
               :recently-merged (list :header (list :label (list :text "Recently Merged"))
                                      :groups nil)
               :current nil)))
    (zettel-workspace-test-verbs--with nil
      (should-error (zettel-workspace-verbs--read-repository) :type 'user-error))))

;;;; ---- Shutdown schedule ----

(ert-deftest zettel-workspace-verbs-shutdown-schedule-carries-at-ms-and-reason ()
  "A scheduled drain carries its deadline instant and its typed reason."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-shutdown-schedule
     (list :arm :schedule :at-ms 1700000000000 :reason (list :arm :deploy)))
    (let ((action (plist-get (zettel-workspace-test-verbs--request :shutdown-schedule) :action)))
      (should (eq (plist-get action :arm) :schedule))
      (should (equal (plist-get (plist-get action :value) :at-ms) 1700000000000))
      (should (eq (plist-get (plist-get (plist-get action :value) :reason) :arm) :deploy)))))

(ert-deftest zettel-workspace-verbs-shutdown-cancel-carries-an-empty-arm ()
  "Cancel is the whole assertion: the arm carries no payload."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-shutdown-schedule (list :arm :cancel))
    (should (equal (plist-get (zettel-workspace-test-verbs--request :shutdown-schedule) :action)
                   (list :arm :cancel :value nil)))))

(ert-deftest zettel-workspace-verbs-shutdown-schedule-command-requires-a-reason ()
  "The schedule command always reads a reason: the proto requires one."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "maintenance")))
      (zettel-workspace-daemon-shutdown-schedule 5)
      (let* ((action (plist-get (zettel-workspace-test-verbs--request :shutdown-schedule) :action))
             (reason (plist-get (plist-get action :value) :reason)))
        (should (eq (plist-get reason :arm) :maintenance))))))

(ert-deftest zettel-workspace-verbs-operator-reason-refuses-a-blank-note ()
  "An operator reason's note is REQUIRED non-blank, refused before send."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "operator"))
              ((symbol-function 'read-string) (lambda (&rest _) "   ")))
      (should-error (zettel-workspace-daemon-shutdown-schedule 5) :type 'user-error)
      (should-not zettel-workspace-test-verbs--sent))))

(ert-deftest zettel-workspace-verbs-operator-reason-carries-its-note ()
  "A non-blank operator note travels inside the arm that owns it."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "operator"))
              ((symbol-function 'read-string) (lambda (&rest _) "rolling the daemon")))
      (zettel-workspace-daemon-shutdown-now)
      (let* ((action (plist-get (zettel-workspace-test-verbs--request :shutdown-schedule) :action))
             (reason (plist-get (plist-get action :value) :reason)))
        (should (equal (plist-get (plist-get reason :value) :note) "rolling the daemon"))))))

;;;; ---- Deploy ----

(defconst zettel-workspace-test-verbs--deploy-success
  '(:arm :success
    :value (:components
            ((:component :daemon :build "d1"
              :outcome (:arm :handing-over :value (:workspaces 3 :busy 1 :forced nil)))
             (:component :shim :build "s1"
              :outcome (:arm :shims
                        :value (:bounces ((:workspace "ws-a" :when (:arm :bounced-now :value (:forced nil)))
                                          (:workspace "ws-b" :when (:arm :registered
                                                                    :value (:turn-in-flight t :detached-work 0)))))))
             (:component :webapp :build "w1" :outcome (:arm :reload-pushed :value (:recipients 2)))
             (:component :store :build "st1" :outcome (:arm :restarted :value nil))
             (:component :sidecar :build "sc1" :outcome (:arm :up-to-date :value nil))
             (:component :elisp :build "e1" :outcome (:arm :deferred-to-successor :value nil)))))
  "A DeploySuccess naming one outcome of every arm.")

(defconst zettel-workspace-test-verbs--deploy-errors
  '(((:arm :already-deploying :value nil)
     "zettel: deploy refused: a deploy is already running; ask again when it ends")
    ((:arm :already-rolling-out :value (:waiting-on ("ws-a" "ws-b")))
     "zettel: deploy refused: a handover is already in flight, waiting on ws-a, ws-b")
    ((:arm :joining :value nil)
     "zettel: deploy refused: this daemon is a successor still joining a handover"))
  "Every DeployError cause arm the verb echoes, and the line it is echoed by.")

(defconst zettel-workspace-test-verbs--deploy-fault-errors
  '((:arm :build-failed :value (:step "webapp" :detail "tsc: 2 errors" :log "/tmp/b.log"))
    (:arm :service-restart-failed :value (:component :store :detail "exit 78"))
    (:arm :install-failed :value (:component :daemon :detail "EACCES")))
  "Every DeployError cause arm the daemon also stands as a `deploy_failed' fault.
Its minibuffer line is the pushed fault's, never the verb's.")

(ert-deftest zettel-workspace-verbs-deploy-unforced-sends-no-force ()
  "Without a prefix the deploy is unforced and asks nothing."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (let ((asked nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (setq asked t) t)))
        ;; Act
        (zettel-workspace-deploy nil))
      ;; Assert
      (should (equal (list (zettel-workspace-test-verbs--request :deploy) asked)
                     '((:force nil) nil))))))

(ert-deftest zettel-workspace-verbs-deploy-prefix-sends-force-once-confirmed ()
  "With a prefix and a yes, the deploy is sent FORCED."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      ;; Act
      (zettel-workspace-deploy '(4)))
    ;; Assert
    (should (equal (zettel-workspace-test-verbs--request :deploy) '(:force t)))))

(ert-deftest zettel-workspace-verbs-deploy-forced-confirmation-names-running-turns ()
  "The forced deploy's question says it ends running turns."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (let ((prompt nil))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (p) (setq prompt p) t)))
        ;; Act
        (zettel-workspace-deploy '(4)))
      ;; Assert
      (should (string-search "ends every running turn" prompt)))))

(ert-deftest zettel-workspace-verbs-deploy-forced-declined-sends-nothing ()
  "A declined forced deploy sends nothing and says so."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      ;; Act / Assert
      (should-error (zettel-workspace-deploy '(4)) :type 'user-error))
    (should-not (zettel-workspace-test-verbs--request :deploy))))

(ert-deftest zettel-workspace-verbs-deploy-waits-the-deploy-timeout ()
  "The deploy waits its own long deadline, not an ordinary verb's."
  (zettel-workspace-test-verbs--with nil
    ;; Arrange
    (let ((timeout nil)
          (zettel-workspace-deploy-timeout-seconds 1234))
      (cl-letf (((symbol-function 'zettel-workspace-rpc-deploy)
                 (lambda (_conn _request &rest keys) (setq timeout (plist-get keys :timeout)))))
        ;; Act
        (zettel-workspace-deploy nil))
      ;; Assert
      (should (equal timeout 1234)))))

(ert-deftest zettel-workspace-verbs-deploy-success-is-one-line-naming-every-decision ()
  "A deploy's answer is one echo-area line naming each component's decision."
  (zettel-workspace-test-verbs--with
      `((:deploy . (:response ,zettel-workspace-test-verbs--deploy-success)))
    ;; Act
    (zettel-workspace-deploy nil)
    ;; Assert
    (should (equal (car zettel-workspace-test-verbs--messages)
                   "zettel: deploy: daemon handing over 3 workspaces (1 busy); shim 1 bounced now, 1 registered; webapp reload pushed to 2; store restarted; sidecar up to date; elisp deferred to the successor"))))

(ert-deftest zettel-workspace-verbs-deploy-restarting-names-both-layouts ()
  "A layout restart's decision names the running and the fresh state layout."
  (zettel-workspace-test-verbs--with
      '((:deploy . (:response (:arm :success
                               :value (:components
                                       ((:component :daemon :build "d"
                                         :outcome (:arm :restarting
                                                   :value (:running-state-layout 7
                                                           :fresh-state-layout 8
                                                           :workspaces 3 :busy 1
                                                           :forced t)))))))))
    ;; Act
    (zettel-workspace-deploy nil)
    ;; Assert
    (should (equal (car zettel-workspace-test-verbs--messages)
                   "zettel: deploy: daemon restarting for state layout 7→8, 3 workspaces (1 busy, forced)"))))

(ert-deftest zettel-workspace-verbs-deploy-forced-success-says-forced ()
  "A forced deploy's answer says it was forced."
  (zettel-workspace-test-verbs--with
      '((:deploy . (:response (:arm :success
                               :value (:components ((:component :daemon :build "d"
                                                     :outcome (:arm :up-to-date :value nil))))))))
    ;; Arrange
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
      ;; Act
      (zettel-workspace-deploy '(4)))
    ;; Assert
    (should (equal (car zettel-workspace-test-verbs--messages)
                   "zettel: deploy (forced): daemon up to date"))))

(ert-deftest zettel-workspace-verbs-deploy-success-logs-every-component ()
  "Each component's outcome is its own log record, with its build."
  (zettel-workspace-test-verbs--with
      `((:deploy . (:response ,zettel-workspace-test-verbs--deploy-success)))
    ;; Arrange
    (let ((records nil))
      (cl-letf (((symbol-function 'zettel-workspace--emit-info)
                 (lambda (_ws fmt &rest args)
                   (when (string-prefix-p "elisp.verbs.deploy-component" (zettel-workspace-log-site-template fmt))
                     (push (zettel-workspace-log-site-render fmt args) records)))))
        ;; Act
        (zettel-workspace-deploy nil))
      ;; Assert
      (should (equal (mapcar (lambda (r) (and (string-match "component=\\([a-z]+\\) build=\\([a-z0-9]+\\)" r)
                                              (list (match-string 1 r) (match-string 2 r))))
                             (reverse records))
                     '(("daemon" "d1") ("shim" "s1") ("webapp" "w1") ("store" "st1")
                       ("sidecar" "sc1") ("elisp" "e1")))))))

(ert-deftest zettel-workspace-verbs-deploy-every-refusal-is-echoed-with-its-detail ()
  "Every DeployError arm reaches the echo area with its detail."
  (dolist (case zettel-workspace-test-verbs--deploy-errors)
    (zettel-workspace-test-verbs--with
        `((:deploy . (:response (:arm :error :value (:cause ,(car case))))))
      ;; Act
      (zettel-workspace-deploy nil)
      ;; Assert
      (should (equal (car zettel-workspace-test-verbs--messages) (cadr case))))))

(defun zettel-workspace-test-verbs--deploy-error-records (cause)
  "Refuse a deploy with CAUSE and answer the ERROR records it made."
  (let ((errors nil))
    (zettel-workspace-test-verbs--with
        `((:deploy . (:response (:arm :error :value (:cause ,cause)))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-error)
                 (zettel-workspace-test--record-into errors)))
        (zettel-workspace-deploy nil)))
    errors))

(defun zettel-workspace-test-verbs--deploy-refused-record (cause)
  "The ERROR record a deploy refused with CAUSE is expected to make."
  (format "elisp.verbs.deploy-refused arm=%S fields=%S"
          (plist-get cause :arm) (plist-get cause :value)))

(ert-deftest zettel-workspace-verbs-deploy-every-refusal-is-an-error-record ()
  "Every DeployError arm the verb echoes is recorded at ERROR with its fields."
  (dolist (case zettel-workspace-test-verbs--deploy-errors)
    ;; Arrange / Act
    (let ((errors (zettel-workspace-test-verbs--deploy-error-records (car case))))
      ;; Assert
      (should (equal errors (list (zettel-workspace-test-verbs--deploy-refused-record (car case))))))))

(ert-deftest zettel-workspace-verbs-deploy-every-fault-refusal-is-an-error-record ()
  "Every DeployError arm its fault echoes is still recorded at ERROR here."
  (dolist (cause zettel-workspace-test-verbs--deploy-fault-errors)
    ;; Arrange / Act
    (let ((errors (zettel-workspace-test-verbs--deploy-error-records cause)))
      ;; Assert
      (should (equal errors (list (zettel-workspace-test-verbs--deploy-refused-record cause)))))))

(ert-deftest zettel-workspace-verbs-deploy-every-fault-refusal-leaves-the-echo-to-its-fault ()
  "A failure the daemon stands as a fault is not echoed by the verb.
Its pushed fault's line is the one minibuffer line (daemon-link.el)."
  (dolist (cause zettel-workspace-test-verbs--deploy-fault-errors)
    (zettel-workspace-test-verbs--with
        `((:deploy . (:response (:arm :error :value (:cause ,cause)))))
      ;; Act
      (zettel-workspace-deploy nil)
      ;; Assert
      (should-not (zettel-workspace-test-verbs--messaged-p "deploy refused")))))

(ert-deftest zettel-workspace-verbs-deploy-fault-refusal-records-its-sentence ()
  "A failure left to its fault still records the verb's own sentence for it."
  (let ((records nil))
    (zettel-workspace-test-verbs--with
        '((:deploy . (:response (:arm :error
                                 :value (:cause (:arm :install-failed
                                                 :value (:component :daemon :detail "EACCES")))))))
      ;; Arrange
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (lambda (_ws fmt &rest args)
                   (when (string-prefix-p "elisp.verbs.deploy-refusal-echoed-by-its-fault" (zettel-workspace-log-site-template fmt))
                     (push (zettel-workspace-log-site-render fmt args) records)))))
        ;; Act
        (zettel-workspace-deploy nil)))
    ;; Assert
    (should (equal records
                   '("elisp.verbs.deploy-refusal-echoed-by-its-fault arm=:install-failed sentence=\"the daemon artifact could not be installed, so nothing was restarted: EACCES\"")))))

(ert-deftest zettel-workspace-verbs-deploy-fault-arms-are-every-step-failure ()
  "The verb leaves the echo to the fault for exactly the three step failures."
  (should (equal zettel-workspace-verbs--deploy-fault-arms
                 (mapcar (lambda (cause) (plist-get cause :arm))
                         '((:arm :build-failed) (:arm :install-failed)
                           (:arm :service-restart-failed))))))

(ert-deftest zettel-workspace-verbs-deploy-unanswered-is-a-transport-failure ()
  "A daemon that does not answer the deploy is reported as a failure."
  (zettel-workspace-test-verbs--with
      '((:deploy . (:failure (:kind :transport :message "refused"))))
    ;; Act
    (zettel-workspace-deploy nil)
    ;; Assert
    (should (zettel-workspace-test-verbs--messaged-p "deploy failed -- the daemon did not answer"))))

;;;; ---- Merge queue ----

(defmacro zettel-workspace-test-verbs--with-repository (repository &rest body)
  "Run BODY with the roster answering REPOSITORY for any workspace id."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-roster-repository-of)
              (lambda (&rest _) ,repository)))
     ,@body))

(ert-deftest zettel-workspace-verbs-merge-queue-pause-names-the-current-repository ()
  "THE QUEUE IS PER REPOSITORY, so a plain pause names the one the current
workspace's roster section is keyed by."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-repository (zettel-workspace-test-verbs--repo-ref)
      (zettel-workspace-merge-queue-pause)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :merge-queue) :action)
                     (list :arm :pause
                           :value (list :repository (zettel-workspace-test-verbs--repo-ref))))))))

(ert-deftest zettel-workspace-verbs-merge-queue-pause-daemon-wide-omits-the-repository ()
  "A prefix argument means every repository that has a queue: UNSET."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-repository
        (error "a daemon-wide pause must not consult the roster")
      (zettel-workspace-merge-queue-pause t)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :merge-queue) :action)
                     (list :arm :pause :value (list :repository nil)))))))

(ert-deftest zettel-workspace-verbs-merge-queue-pause-without-a-repository-refuses ()
  "No section for the workspace means no scope to send; pausing every
repository instead would exceed what the caller asked for."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-repository nil
      (should-error (zettel-workspace-merge-queue-pause) :type 'user-error))))

(ert-deftest zettel-workspace-verbs-merge-queue-resume-names-the-current-repository ()
  "Resume carries the same per-repository scope as pause."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-repository (zettel-workspace-test-verbs--repo-ref)
      (zettel-workspace-merge-queue-resume)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :merge-queue) :action)
                     (list :arm :resume
                           :value (list :repository (zettel-workspace-test-verbs--repo-ref))))))))

(ert-deftest zettel-workspace-verbs-merge-queue-resume-daemon-wide-omits-the-repository ()
  "A prefix argument resumes every repository that has a queue."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-repository
        (error "a daemon-wide resume must not consult the roster")
      (zettel-workspace-merge-queue-resume t)
      (should (equal (plist-get (zettel-workspace-test-verbs--request :merge-queue) :action)
                     (list :arm :resume :value (list :repository nil)))))))

(ert-deftest zettel-workspace-verbs-merge-queue-unknown-repository-names-the-repository ()
  "The arm is EMPTY, so the repository the user is told about is the one this
pause sent."
  (zettel-workspace-test-verbs--with
      '((:merge-queue . (:response (:arm :error
                                    :value (:cause (:arm :unknown-repository :value nil))))))
    (zettel-workspace-test-verbs--with-repository (zettel-workspace-test-verbs--repo-ref)
      (zettel-workspace-merge-queue-pause)
      (should (zettel-workspace-test-verbs--messaged-p
               (format "merge-queue refused: the daemon's registry does not hold repository %S"
                       (zettel-workspace-test-verbs--repo-ref)))))))

(ert-deftest zettel-workspace-verbs-merge-queue-unknown-repository-logs-the-repository ()
  "The dynamic values go in the log context, never baked into the slug."
  (let ((records nil))
    (zettel-workspace-test-verbs--with
        '((:merge-queue . (:response (:arm :error
                                      :value (:cause (:arm :unknown-repository :value nil))))))
      (zettel-workspace-test-verbs--with-repository (zettel-workspace-test-verbs--repo-ref)
        (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                   (zettel-workspace-test--record-into records)))
          (zettel-workspace-merge-queue-pause))))
    (should (cl-find-if
             (lambda (record)
               (string-prefix-p "elisp.verbs.merge-queue-unknown-repository action=:pause"
                                record))
             records))))

(ert-deftest zettel-workspace-verbs-merge-queue-other-arms-still-report-generically ()
  "Claiming one arm must not swallow the rest: another arm reports as always."
  (zettel-workspace-test-verbs--with
      '((:merge-queue . (:response (:arm :error
                                    :value (:cause (:arm :already-paused :value nil))))))
    (zettel-workspace-test-verbs--with-repository (zettel-workspace-test-verbs--repo-ref)
      (zettel-workspace-merge-queue-pause)
      (should (zettel-workspace-test-verbs--messaged-p "merge-queue refused: already-paused")))))

(ert-deftest zettel-workspace-verbs-merge-queue-evict-names-the-workspace ()
  "Evict takes ONE workspace's merge off the queue, named by its ref."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-merge-queue-evict)
    (let ((action (plist-get (zettel-workspace-test-verbs--request :merge-queue) :action)))
      (should (eq (plist-get action :arm) :evict))
      (should (equal (plist-get (plist-get action :value) :workspace)
                     (zettel-workspace-test-verbs--ref))))))

;;;; ---- Health ----

(defun zettel-workspace-test-verbs--health-text ()
  "Return the health buffer's contents."
  (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer)
    (buffer-string)))

(ert-deftest zettel-workspace-verbs-health-insert-shows-the-health-buffer-in-the-popup ()
  "The health report is shown through the ONE shared popup."
  (zettel-workspace-test--recording-popups
    ;; Act
    (zettel-workspace-verbs--health-insert '("daemon: HEALTHY"))
    ;; Assert
    (should (equal zettel-workspace-test--popups-shown
                   (list (get-buffer zettel-workspace-verbs-health-buffer))))))

(ert-deftest zettel-workspace-verbs-daemon-health-healthy-says-so ()
  "A healthy daemon renders the verdict and no faults."
  (zettel-workspace-test-verbs--with
      '((:daemon-health . (:response (:arm :success
                                      :value (:arm :healthy :value nil)))))
    (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
    (zettel-workspace-daemon-health)
    (should (string-match-p "daemon: HEALTHY" (zettel-workspace-test-verbs--health-text)))))

(ert-deftest zettel-workspace-verbs-daemon-health-unhealthy-prints-each-fault ()
  "UNHEALTHY IS AN ANSWER: its faults' details are printed verbatim."
  (zettel-workspace-test-verbs--with
      '((:daemon-health
         . (:response (:arm :success
                       :value (:arm :unhealthy
                               :value (:faults ((:detail "shim adoption stalled"
                                                 :kind (:arm :adoption-window-expired
                                                        :value nil))
                                                (:detail "store socket absent"
                                                 :kind (:arm :log-sink-poisoned
                                                        :value nil)))))))))
    (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
    (zettel-workspace-daemon-health)
    (let ((text (zettel-workspace-test-verbs--health-text)))
      (should (string-match-p "daemon: UNHEALTHY (2 fault(s))" text))
      (should (string-match-p "shim adoption stalled" text))
      (should (string-match-p "store socket absent" text)))))

(ert-deftest zettel-workspace-verbs-session-health-includes-standing-host-faults ()
  "The host stream's STANDING faults are printed beside the pulled ones."
  (zettel-workspace-test-verbs--with
      '((:session-health . (:response (:arm :success
                                       :value (:arm :healthy :value nil)))))
    (cl-letf (((symbol-function 'zettel-workspace-host-faults)
               (lambda (_ws) (list (list :detail "generation fault window open"
                                         :kind (list :arm :link-severed :value nil))))))
      (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
      (zettel-workspace-session-health "ws-one")
      (let ((text (zettel-workspace-test-verbs--health-text)))
        (should (string-match-p "session ws-one: HEALTHY" text))
        (should (string-match-p "standing host faults (1)" text))
        (should (string-match-p "generation fault window open" text))))))

(ert-deftest zettel-workspace-verbs-daemon-fault-line-names-its-kind ()
  "A DaemonFault renders its KIND beside the detail, never the detail alone."
  (zettel-workspace-test-verbs--with
      '((:daemon-health
         . (:response (:arm :success
                       :value (:arm :unhealthy
                               :value (:faults ((:detail "prompts dir gone"
                                                 :kind (:arm :prompts-dir-missing
                                                        :value nil)))))))))
    (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
    (zettel-workspace-daemon-health)
    (should (string-match-p "prompts-dir-missing: prompts dir gone"
                            (zettel-workspace-test-verbs--health-text)))))

(ert-deftest zettel-workspace-verbs-session-fault-line-names-its-kind ()
  "A SessionFault renders its KIND beside the detail, through the same formatter."
  (zettel-workspace-test-verbs--with
      '((:session-health
         . (:response (:arm :success
                       :value (:arm :unhealthy
                               :value (:faults ((:detail "shim exited 2"
                                                 :kind (:arm :shim-start-failed
                                                        :value nil)))))))))
    (cl-letf (((symbol-function 'zettel-workspace-host-faults) (lambda (_ws) nil)))
      (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
      (zettel-workspace-session-health "ws-one")
      (should (string-match-p "shim-start-failed: shim exited 2"
                              (zettel-workspace-test-verbs--health-text))))))

(ert-deftest zettel-workspace-verbs-standing-host-fault-line-names-its-kind ()
  "A standing HostFault renders its KIND beside the detail (audit-3 #29)."
  (zettel-workspace-test-verbs--with
      '((:session-health . (:response (:arm :success
                                       :value (:arm :healthy :value nil)))))
    (cl-letf (((symbol-function 'zettel-workspace-host-faults)
               (lambda (_ws) (list (list :detail "store socket unreachable"
                                         :kind (list :arm :bounce-unknown :value nil))))))
      (with-current-buffer (get-buffer-create zettel-workspace-verbs-health-buffer) (erase-buffer))
      (zettel-workspace-session-health "ws-one")
      (should (string-match-p "bounce-unknown: store socket unreachable"
                              (zettel-workspace-test-verbs--health-text))))))

(ert-deftest zettel-workspace-verbs-session-health-echoes-the-ref ()
  "SessionHealth is a per-workspace pull and carries the ref."
  (zettel-workspace-test-verbs--with
      '((:session-health . (:response (:arm :success
                                       :value (:arm :healthy :value nil)))))
    (zettel-workspace-session-health "ws-one")
    (should (equal (zettel-workspace-test-verbs--request :session-health)
                   (list :workspace (zettel-workspace-test-verbs--ref))))))

;;;; ---- Priority reading ----

(ert-deftest zettel-workspace-verbs-read-priority-clear-label-answers-nil ()
  "The clear entry answers nil, which is how absence is spelled."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (&rest _) zettel-workspace-verbs-priority-clear-label)))
    (should-not (zettel-workspace-verbs--read-priority))))

(ert-deftest zettel-workspace-verbs-read-priority-label-answers-its-arm ()
  "A level label answers that level's arm."
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "P0.5")))
    (should (equal (zettel-workspace-verbs--read-priority) :p05))))

;;;; ---- Flat arms to codec oneofs ----

(ert-deftest zettel-workspace-verbs-arm-wraps-a-flat-arms-fields ()
  "A flat arm's own fields become the oneof's VALUE plist."
  (should (equal (zettel-workspace-verbs--arm (list :arm :evict :workspace "ref"))
                 (list :arm :evict :value (list :workspace "ref")))))

(ert-deftest zettel-workspace-verbs-arm-gives-an-empty-arm-a-nil-value ()
  "An arm carrying nothing gets a nil VALUE: being set is its whole assertion."
  (should (equal (zettel-workspace-verbs--arm (list :arm :pause))
                 (list :arm :pause :value nil))))

(ert-deftest zettel-workspace-verbs-arm-of-nothing-is-nothing ()
  "No arm at all translates to nil rather than an unset-arm oneof."
  (should-not (zettel-workspace-verbs--arm nil)))

(ert-deftest zettel-workspace-verbs-level-arm-builds-the-priority-oneof ()
  "A bare level keyword becomes the level arm; the levels carry nothing."
  (should (equal (zettel-workspace-verbs--level-arm :p2) (list :arm :p2 :value nil))))

(ert-deftest zettel-workspace-verbs-level-arm-of-nil-clears ()
  "No level is the ABSENCE of the field, never a sentinel arm."
  (should-not (zettel-workspace-verbs--level-arm nil)))

(ert-deftest zettel-workspace-verbs-shutdown-action-translates-the-nested-reason ()
  "The `DrainReason' nested in a flat action is translated on the way past."
  (should (equal (zettel-workspace-verbs--shutdown-action
                  (list :arm :now :reason (list :arm :operator :note "n")))
                 (list :arm :now
                       :value (list :reason (list :arm :operator
                                                  :value (list :note "n")))))))

;;;; ---- Creation forms built at the verb boundary ----

(ert-deftest zettel-workspace-verbs-create-standard-wraps-the-prompt-as-user-said ()
  "A standard form's initial prompt rides as `UserSaid', not as bare text."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :initial-prompt "fix the flake")
    (let* ((form (plist-get (zettel-workspace-test-verbs--request :create) :form))
           (blocks (plist-get (plist-get (plist-get (plist-get form :value)
                                                    :initial-prompt)
                                         :content)
                              :blocks)))
      (should (equal (plist-get (plist-get (car blocks) :value) :text) "fix the flake")))))

(ert-deftest zettel-workspace-verbs-create-owner-makes-a-child ()
  "An OWNER makes the create a child of it, inside the creation form."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :owner (zettel-workspace-test-verbs--ref))
    (should (equal (zettel-workspace-test-verbs--relationship (zettel-workspace-test-verbs--request :create))
                   (list :arm :child :value (list :parent (zettel-workspace-test-verbs--ref)))))))

(ert-deftest zettel-workspace-verbs-create-without-owner-is-a-peer ()
  "No owner makes the create a PEER: the relationship is stated."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :one-shot :prompt "go")
    (should (equal (zettel-workspace-test-verbs--relationship (zettel-workspace-test-verbs--request :create))
                   '(:arm :peer)))))

(ert-deftest zettel-workspace-verbs-create-fork-of-forks-the-context ()
  "FORK-OF names the workspace whose conversation the create copies."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                            :fork-of (zettel-workspace-test-verbs--ref))
    (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :context-origin)
                   (list :arm :fork :value (zettel-workspace-test-verbs--ref))))))

(ert-deftest zettel-workspace-verbs-create-without-fork-of-is-fresh ()
  "No FORK-OF is a fresh context: the context origin is stated."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :context-origin)
                   '(:arm :fresh)))))

(ert-deftest zettel-workspace-verbs-create-is-asked-by-the-user ()
  "Every editor create names the user as its requester."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :create) :requester)
                   '(:arm :user)))))

(ert-deftest zettel-workspace-verbs-create-unknown-form-refuses ()
  "A form arm the verb does not know is refused before anything is sent."
  (zettel-workspace-test-verbs--with nil
    (should-error (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :bogus)
                  :type 'user-error)))

;;;; ---- Resolution and logging ----

(ert-deftest zettel-workspace-verbs-conn-stands-the-link-when-none-is-up ()
  "A daemon-admin verb with no standing link STANDS one rather than refusing."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () nil))
              ((symbol-function 'zettel-workspace-link-connect) (lambda () 'stood-conn)))
      (should (eq (zettel-workspace-verbs--conn) 'stood-conn)))))

(ert-deftest zettel-workspace-verbs-conn-refuses-when-the-link-cannot-be-stood ()
  "No daemon anywhere is a refusal, not a request sent into nothing."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () nil))
              ((symbol-function 'zettel-workspace-link-connect) (lambda () nil)))
      (should-error (zettel-workspace-verbs--conn) :type 'user-error))))

(ert-deftest zettel-workspace-verbs-refusal-slug-names-the-verb ()
  "A refusal's message leads with the slug `elisp.verbs.<op>-refused'."
  (let ((messages nil))
    (zettel-workspace-test-verbs--with
        '((:finish . (:response (:arm :error
                                :value (:cause (:arm :already-queued :value nil))))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn)
                 (zettel-workspace-test--record-into messages)))
        (zettel-workspace-verb-land "ws-one")))
    (should (cl-find-if (lambda (text) (string-prefix-p "elisp.verbs.land-refused" text))
                        messages))))

;;;; ---- Current-perspective target resolution ----

(defmacro zettel-workspace-test-verbs--with-registry (names dirs current &rest body)
  "Run BODY with NAMES live, DIRS as their `:project-dir's and CURRENT active.
NAMES that are absent from DIRS own no directory, which is exactly how a
persp-mode perspective such as \"main\" appears in the registry."
  (declare (indent 3))
  `(cl-letf (((symbol-function 'zettel-workspace--live-ws-names) (lambda () ,names))
             ((symbol-function 'zettel-workspace--ws-get)
              (lambda (ws key)
                (and (eq key :project-dir) (cdr (assoc ws ,dirs)))))
             ((symbol-function 'zettel-workspace--pseudo-workspace-name-p)
              (lambda (ws) (member ws '("main" "none"))))
             ((symbol-function 'zettel-workspace--ws-current-name) (lambda () ,current))
             ((symbol-function 'zettel-workspace-roster-selection)
              (lambda () (if (and ,current (not (zettel-workspace--pseudo-workspace-name-p ,current)))
                             (list :arm :settled :ws ,current)
                           (list :arm :none :shown ,current)))))
     ,@body))

;;;; ---- Verbs act on the one selection ----

(defmacro zettel-workspace-test-verbs--selecting (selection &rest body)
  "Run BODY in the verb fixture with the one selection answering SELECTION.
The frame shows \"ws-other\" throughout, so a verb that read the frame
rather than the selection would act on it.  INFO records go to `infos'."
  (declare (indent 1))
  `(zettel-workspace-test-verbs--with nil
     (let ((infos nil))
       (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "ws-other"))
                 ((symbol-function 'zettel-workspace-roster-selection) (lambda () ,selection))
                 ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos)))
         ,@body))))

(ert-deftest zettel-workspace-verbs-a-verb-while-a-switch-settles-is-refused ()
  "Finish while the highlight and the frame differ is refused and sends nothing."
  (zettel-workspace-test-verbs--selecting '(:arm :settling :selected "ws-one" :shown "ws-other")
    ;; Act
    (let ((err (should-error (zettel-workspace-finish-workspace nil :delivered) :type 'user-error)))
      ;; Assert
      (should (equal (cadr err) "zettel: the switch to ws-one has not settled yet; try again"))
      (should-not (zettel-workspace-test-verbs--request :finish))
      (should (member "elisp.verbs.selection-settling prompt=\"Finish workspace: \" selected=ws-one shown=ws-other"
                      infos)))))

(ert-deftest zettel-workspace-verbs-a-verb-after-a-rolled-back-switch-acts-on-the-shown-workspace ()
  "After a failed switch is rolled back the selection is the shown workspace,
and the verb acts on it, never on the workspace the failed switch named."
  (zettel-workspace-test-verbs--selecting '(:arm :settled :ws "ws-one")
    ;; Act
    (zettel-workspace-finish-workspace nil :delivered)
    ;; Assert
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :workspace)
                   (zettel-workspace-test-verbs--ref)))))

(ert-deftest zettel-workspace-verbs-an-unknown-selection-arm-fails-loudly ()
  "A selection arm the verbs do not know is a bug, never a guess."
  (zettel-workspace-test-verbs--selecting '(:arm :mystery)
    (should-error (zettel-workspace-finish-workspace nil :delivered) :type 'error)))

(ert-deftest zettel-workspace-verbs-finish-with-an-empty-registry-refuses-before-asking ()
  "No registered workspace at all: the picker's refusal, and no wire call."
  ;; Arrange
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry nil nil "main"
      ;; Act / Assert
      (should (equal (should-error (zettel-workspace-finish-workspace) :type 'user-error)
                     '(user-error "No Zettel workspaces registered")))
      (should (null zettel-workspace-test-verbs--sent)))))

(ert-deftest zettel-workspace-verbs-finish-with-only-pseudo-workspaces-refuses ()
  "A registry holding only persp-mode's own perspectives is an EMPTY registry."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("main" "none") nil "main"
      (should (equal (should-error (zettel-workspace-finish-workspace nil :delivered) :type 'user-error)
                     '(user-error "No Zettel workspaces registered"))))))

(ert-deftest zettel-workspace-verbs-finish-from-a-pseudo-perspective-picks ()
  "Current is \"main\" but real workspaces exist: the user PICKS one."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("main" "ws-one") '(("ws-one" . "/tmp/ws-one")) "main"
      (cl-letf (((symbol-function 'zettel-workspace--read-known-workspace)
                 (lambda (_prompt) "ws-one")))
        (zettel-workspace-finish-workspace nil :delivered))
      (should (equal (zettel-workspace-test-verbs--request :finish)
                     (list :workspace (zettel-workspace-test-verbs--ref)
                           :requester '(:arm :user)
                           :outcome '(:arm :delivered :value (:stand nil))))))))

(ert-deftest zettel-workspace-verbs-finish-from-a-registered-workspace-acts-on-it ()
  "A registered current workspace is acted on directly, with no picker."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (cl-letf (((symbol-function 'zettel-workspace--read-known-workspace)
                 (lambda (_prompt) (error "the picker must not run"))))
        (zettel-workspace-finish-workspace nil :delivered))
      (should (zettel-workspace-test-verbs--request :finish)))))

(ert-deftest zettel-workspace-verbs-finish-without-a-ref-keeps-the-identity-refusal ()
  "A REAL registered workspace with no daemon ref still refuses on identity."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
        (should (equal (should-error (zettel-workspace-finish-workspace nil :delivered) :type 'user-error)
                       '(user-error "zettel: workspace ws-one has no daemon identity yet")))))))

(ert-deftest zettel-workspace-verbs-a-closed-workspace-is-addressed-by-its-roster-ref ()
  "A finished workspace has no tab and no host entry; its roster row's ref serves."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (let ((zettel-workspace-roster-view
             (list :repository (list :spaces nil)
                   :finished (zettel-workspace-test--finished-rows
                            (list (list :workspace (list :workspace '(:id "id-1" :dir "/tmp/ws-one"))
                                        :name '(:text "ws-one")
                                        :finished '(:finished t)))))))
        (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
          (should (equal (zettel-workspace-verbs--ref "ws-one") '(:id "id-1" :dir "/tmp/ws-one"))))))))

(ert-deftest zettel-workspace-verbs-a-closed-workspace-on-a-stream-asks-for-no-merged-page ()
  "The streams answer first: a row they hold needs no merged page."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (let ((zettel-workspace-roster-view
             (list :repository (list :spaces nil)
                   :finished (zettel-workspace-test--finished-rows
                            (list (list :workspace (list :workspace '(:id "id-1" :dir "/tmp/ws-one"))
                                        :name '(:text "ws-one")
                                        :finished '(:finished t)))))))
        (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
          (zettel-workspace-verbs--ref "ws-one")
          (should (= zettel-workspace-test-verbs--merged-pages-read 0)))))))

(ert-deftest zettel-workspace-verbs-a-merged-workspace-is-addressed-by-its-merged-page-ref ()
  "A workspace that merged is in no stream: its ref is found on the merged pages."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (let ((zettel-workspace-roster-view (list :repository (list :spaces nil)))
            (zettel-workspace-test-verbs--merged
             (list (list :workspace (list :workspace '(:id "id-m" :dir "/tmp/ws-one"))
                         :name '(:text "ws-one")
                         :finished '(:finished t)))))
        (cl-letf (((symbol-function 'zettel-workspace-host-ref) (lambda (_ws) nil)))
          (should (equal (zettel-workspace-verbs--ref "ws-one") '(:id "id-m" :dir "/tmp/ws-one"))))))))

(ert-deftest zettel-workspace-verbs-a-roster-row-of-another-directory-is-no-ref ()
  "A row is matched by directory, never by a colliding name."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      (let ((zettel-workspace-roster-view
             (list :repository (list :spaces nil)
                   :finished (zettel-workspace-test--finished-rows
                            (list (list :workspace (list :workspace '(:id "id-2" :dir "/other/ws-one"))
                                        :name '(:text "ws-one")
                                        :finished '(:finished t)))))))
        (should-not (zettel-workspace-verbs--roster-ref "ws-one"))))))

(ert-deftest zettel-workspace-verbs-kill-with-an-empty-registry-refuses ()
  "The kill verb defaults to the current perspective too, and refuses alike."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry nil nil "main"
      (should (equal (should-error (zettel-workspace-kill-workspace) :type 'user-error)
                     '(user-error "No Zettel workspaces registered")))
      (should (null zettel-workspace-test-verbs--sent)))))

(ert-deftest zettel-workspace-verbs-restart-with-an-empty-registry-refuses ()
  "So does restart: same default, same refusal, nothing sent."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry nil nil "main"
      (should (equal (should-error (zettel-workspace-restart-workspace) :type 'user-error)
                     '(user-error "No Zettel workspaces registered")))
      (should (null zettel-workspace-test-verbs--sent)))))

(ert-deftest zettel-workspace-verbs-land-command-asks-as-the-user-at-the-back ()
  "`SPC TAB M\=' lands the current workspace: the user\='s ask, at the back
of the queue, naming nothing the repository\='s deploy config decides."
  ;; Arrange
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      ;; Act
      (let ((current-prefix-arg nil))
        (call-interactively #'zettel-workspace-land-workspace))
      ;; Assert
      (let ((request (zettel-workspace-test-verbs--request :finish)))
        (should (equal (plist-get request :requester) '(:arm :user)))
        (should (equal (plist-get request :outcome)
                       '(:arm :land :value (:placement (:arm :back)))))))))

(ert-deftest zettel-workspace-verbs-land-command-ignores-a-prefix ()
  "`C-u SPC TAB M\=' is the same landing: deploying work while its workspace
goes on is an async merge, which Emacs does not offer."
  ;; Arrange
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry '("ws-one") '(("ws-one" . "/tmp/ws-one")) "ws-one"
      ;; Act
      (let ((current-prefix-arg '(4)))
        (call-interactively #'zettel-workspace-land-workspace))
      ;; Assert
      (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                     '(:arm :land :value (:placement (:arm :back))))))))

(ert-deftest zettel-workspace-verbs-land-with-an-empty-registry-refuses ()
  "And land, which shares the same current-perspective default."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-registry nil nil "main"
      (should (equal (should-error (zettel-workspace-land-workspace) :type 'user-error)
                     '(user-error "No Zettel workspaces registered")))
      (should (null zettel-workspace-test-verbs--sent)))))


;;;; ---- Model selection ----

(defconst zettel-workspace-test-verbs--catalog
  '(:arm :success
    :value (:config-dir "/home/me/.claude"
            :catalog (:arm :known
                      :value (:options ((:name "opus" :display-name "Opus 5.5" :description "For complex work")
                                        (:name "sonnet" :display-name "Sonnet 5.5" :description ""))))))
  "A decoded ListCreationModels answer offering opus and sonnet.")

(defvar zettel-workspace-test-verbs--catalog-asks nil
  "The repositories the stubbed ListCreationModels was asked about, newest first.")

(defmacro zettel-workspace-test-verbs--with-catalog (answer &rest body)
  "Run BODY with ListCreationModels answering ANSWER.
ANSWER is a decoded response plist, or a function called with the request
that answers or signals.  INFO and ERROR records land in
`zettel-workspace-test-verbs--logged\='."
  (declare (indent 1))
  `(let ((zettel-workspace-test-verbs--catalog-asks nil)
         (zettel-workspace-test-verbs--logged nil))
     (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda (&optional _ws) 'conn))
               ((symbol-function 'zettel-workspace-rpc-list-creation-models-sync)
                (lambda (_conn request &optional _timeout)
                  (push (plist-get request :repository) zettel-workspace-test-verbs--catalog-asks)
                  (let ((answer ,answer))
                    (if (functionp answer) (funcall answer request) answer))))
               ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged))
               ((symbol-function 'zettel-workspace--emit-error) (zettel-workspace-test--record-into zettel-workspace-test-verbs--logged)))
       ,@body)))

(ert-deftest zettel-workspace-verbs-read-model-offers-only-the-logins-models ()
  "The picker completes over the creating login's catalog and requires a match."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let (seen-candidates seen-require-match)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p collection &optional _pr require-match &rest _)
                   (setq seen-candidates (all-completions "" collection)
                         seen-require-match require-match)
                   "sonnet")))
        (should (equal (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)) "sonnet"))
        (should (equal seen-candidates '("opus" "sonnet")))
        (should (eq seen-require-match t))
        (should (equal zettel-workspace-test-verbs--catalog-asks (list (zettel-workspace-test-verbs--repo-ref))))))))

(ert-deftest zettel-workspace-verbs-read-model-names-the-login-in-its-prompt ()
  "The picker's question names the login whose models it offers."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let (seen-prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest _) (setq seen-prompt prompt) "")))
        (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref))
        (should (equal seen-prompt
                       (format "Model for %s (blank = daemon default): "
                               (abbreviate-file-name "/home/me/.claude"))))))))

(ert-deftest zettel-workspace-verbs-read-model-annotates-each-model ()
  "Each candidate is annotated with its display name and description."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let (annotate)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p collection &rest _)
                   (setq annotate (alist-get 'annotation-function
                                             (cdr (funcall collection "" nil 'metadata))))
                   "")))
        (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref))
        (should (equal (funcall annotate "opus") "  Opus 5.5 -- For complex work"))
        (should (equal (funcall annotate "sonnet") "  Sonnet 5.5"))))))

(ert-deftest zettel-workspace-verbs-read-model-has-no-default-input ()
  "The picker opens with nothing seeded, so a bare RET asks the daemon to choose."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let ((seen-initial :unset))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_p _c &optional _pr _rm initial &rest _)
                   (setq seen-initial initial) "")))
        (should-not (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)))
        (should-not seen-initial)))))

(ert-deftest zettel-workspace-verbs-read-model-blank-answers-the-bound-default ()
  "A blank answer returns the bound default when the catalog offers it, and the
prompt says so."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let (seen-prompt (zettel-workspace-verbs--model-default "sonnet"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt &rest _) (setq seen-prompt prompt) "")))
        (should (equal (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)) "sonnet"))
        (should (string-match-p "blank = sonnet" seen-prompt))))))

(ert-deftest zettel-workspace-verbs-read-model-ignores-a-default-the-catalog-lacks ()
  "A bound default the catalog does not offer leaves a blank to the daemon."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (let ((zettel-workspace-verbs--model-default "nonexistent"))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
        (should-not (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)))))))

(ert-deftest zettel-workspace-verbs-oneshot-with-model-binds-sonnet-as-the-blank-default ()
  "The one-shot model picker binds sonnet as the default while it reads the model."
  (let (seen)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref)))
                ((symbol-function 'zettel-workspace-verbs--read-model)
                 (lambda (_repository) (setq seen zettel-workspace-verbs--model-default) nil))
                ((symbol-function 'zettel-workspace-verbs--read-prompt)
                 (lambda (&rest _) "fix")))
        (zettel-workspace-create-oneshot-with-model)
        (should (equal seen "sonnet"))))))

(ert-deftest zettel-workspace-verbs-read-model-answers-the-typed-model ()
  "A picked model is returned trimmed."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) " opus ")))
      (should (equal (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)) "opus")))))

(ert-deftest zettel-workspace-verbs-read-model-honors-a-blank-answer ()
  "A blank answer still asks the daemon to choose."
  (zettel-workspace-test-verbs--with-catalog zettel-workspace-test-verbs--catalog
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "   ")))
      (should-not (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref))))))

(ert-deftest zettel-workspace-verbs-read-model-offers-nothing-but-blank-on-a-login-with-no-catalog ()
  "A login with no catalog offers no model, says so, and still takes a blank
answer."
  (zettel-workspace-test-verbs--with-catalog
      '(:arm :success :value (:config-dir "/home/me/.claude-work" :catalog (:arm :unknown :value nil)))
    (let (seen-prompt seen-candidates seen-require-match)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt collection &optional _pr require-match &rest _)
                   (setq seen-prompt prompt
                         seen-candidates (all-completions "" collection)
                         seen-require-match require-match)
                   "")))
        (should-not (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)))
        (should (string-match-p "\\`Model for .*\\.claude-work (none known yet; blank = daemon default): \\'" seen-prompt))
        (should-not seen-candidates)
        (should (eq seen-require-match t))
        (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.read-model-offers-nothing config-dir=.*\\.claude-work cause=catalog-unknown" m))
                         zettel-workspace-test-verbs--logged))))))

(ert-deftest zettel-workspace-verbs-read-model-signals-a-failed-transport ()
  "A catalog ask the transport fails is recorded at ERROR and signalled."
  (zettel-workspace-test-verbs--with-catalog
      (lambda (_request) (signal 'zettel-workspace-connect-error (list '(:kind :timeout :message "no answer"))))
    (let ((err (should-error (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)) :type 'error)))
      (should (string-match-p "could not ask the daemon which models it may create with" (cadr err)))
      (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.creation-models-failed repository=.* cause=zettel-workspace-connect-error detail=.*no answer" m))
                       zettel-workspace-test-verbs--logged)))))

(ert-deftest zettel-workspace-verbs-read-model-signals-the-daemons-error-arm ()
  "The daemon's error arm is a failed ask, recorded at ERROR and signalled."
  (zettel-workspace-test-verbs--with-catalog
      '(:arm :error :value (:cause (:arm :unknown-repository :value nil)))
    (let ((err (should-error (zettel-workspace-verbs--read-model (zettel-workspace-test-verbs--repo-ref)) :type 'error)))
      (should (string-match-p "the daemon could not say which models" (cadr err)))
      (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.creation-models-failed repository=.* cause=error-arm response=" m))
                       zettel-workspace-test-verbs--logged)))))

(ert-deftest zettel-workspace-verbs-model-names-answers-each-options-name-in-order ()
  "The model names of a catalog are its options' names, in the vendor's order."
  (should (equal (zettel-workspace-verbs--model-names
                  '((:name "opus" :display-name "Opus" :description "")
                    (:name "haiku" :display-name "Haiku" :description "")))
                 '("opus" "haiku")))
  (should-not (zettel-workspace-verbs--model-names nil)))

(ert-deftest zettel-workspace-verbs-model-names-is-every-offered-lists-reader ()
  "The completion table and the refusal sentence both read names through one
helper."
  (let ((calls 0))
    (cl-letf* ((real (symbol-function 'zettel-workspace-verbs--model-names))
               ((symbol-function 'zettel-workspace-verbs--model-names)
                (lambda (options) (cl-incf calls) (funcall real options))))
      (zettel-workspace-verbs--create-model-not-in-catalog-sentence
       '(:model "x" :config-dir "/c" :options ((:name "opus"))))
      (should (= calls 1))
      (zettel-workspace-verbs--model-completion-table '((:name "opus")))
      (should (= calls 2)))))

(ert-deftest zettel-workspace-verbs-create-refusal-words-a-model-not-in-catalog ()
  "A `model_not_in_catalog' refusal names the model, the login and what it offers."
  (should (equal (zettel-workspace-verbs--create-refusal-sentence
                  '(:cause (:arm :model-not-in-catalog
                            :value (:model "gpt-9" :config-dir "/home/me/.claude"
                                    :options ((:name "opus" :display-name "Opus" :description "")
                                              (:name "sonnet" :display-name "Sonnet" :description ""))))))
                 (format "the login %s does not offer the model \"gpt-9\"; it offers opus, sonnet"
                         (abbreviate-file-name "/home/me/.claude")))))

(ert-deftest zettel-workspace-verbs-create-refusal-words-a-model-catalog-unknown ()
  "A `model_catalog_unknown' refusal names the login and the model."
  (should (equal (zettel-workspace-verbs--create-refusal-sentence
                  '(:cause (:arm :model-catalog-unknown
                            :value (:model "opus" :config-dir "/home/me/.claude"))))
                 (format "no models are known yet for the login %s, so the model \"opus\" could not be checked; create without a model"
                         (abbreviate-file-name "/home/me/.claude")))))

(ert-deftest zettel-workspace-verbs-register-repository-switched-away-from-moves-nothing ()
  "Registering a repository withdraws its landing on a switch in Emacs too."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
        (zettel-workspace-register-repository)))
    (zettel-workspace-test-verbs--user-switches)
    ;; Act.
    (zettel-workspace-test-verbs--tab-arrives "ws-id-1" "repo-ws")
    ;; Assert.
    (should-not zettel-workspace-test-verbs--tab-switched)))


;;;; ---- Folding the backlog at startup ----------------------------

(ert-deftest zettel-workspace-verbs-fold-backlog-asks-the-backlogged-collapse ()
  "The startup fold asks the daemon to collapse the backlog, and nothing else."
  (zettel-workspace-test-verbs--with nil
    ;; Act
    (zettel-workspace-verbs-fold-backlog 'conn)
    ;; Assert
    (should (equal (zettel-workspace-test-verbs--request :update-sidebar-view)
                   '(:change (:arm :fold-section
                              :value (:section (:arm :backlog) :fold (:arm :collapse))))))))

(ert-deftest zettel-workspace-verbs-fold-backlog-reports-a-refusal ()
  "A refused fold is logged as the verb's refusal and said in the echo area."
  (let (logged)
    (zettel-workspace-test-verbs--with
        (list (cons :update-sidebar-view
                    (list :response (list :arm :error
                                          :value (list :cause (list :arm :unknown-workspace :value nil))))))
      (cl-letf (((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into logged)))
        ;; Act
        (zettel-workspace-verbs-fold-backlog 'conn)
        ;; Assert
        (should (zettel-workspace-test-verbs--messaged-p "fold-backlog refused: unknown-workspace"))
        (should (cl-some (lambda (m) (string-match-p "\\`elisp.verbs.fold-backlog-refused ws=nil arm=:unknown-workspace" m))
                         logged))))))

(provide 'test-verbs)

;;; test-verbs.el ends here

(ert-deftest zettel-workspace-verbs-a-landing-still-waiting-for-its-tab-is-recorded ()
  "A landing that did not fire says what it is still waiting for.
Nothing here polls or times out, so for as long as the tab did not come
the log went silent between `pending-landing-registered' and nothing at
all -- which is what three minutes of waiting on a register whose row
came back CLOSED left behind."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let (logs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "waiting" "/tmp/w") 0)
        (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                   (zettel-workspace-test--record-into logs)))
          ;; Act.
          (zettel-workspace-verbs--pending-landing-fire)))
      ;; Assert.
      (should (seq-some (lambda (text)
                          (string-search "elisp.verbs.pending-landing-waiting id=waiting" text))
                        logs)))))

(ert-deftest zettel-workspace-verbs-a-landing-that-fires-records-no-wait ()
  "The wait record names a landing that is STILL pending, never one that landed."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let (logs)
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "arrives" "/tmp/w") 0))
      (cl-letf (((symbol-function 'zettel-workspace--emit-log)
                 (zettel-workspace-test--record-into logs))
                ((symbol-function 'zettel-workspace-switch-to-project) #'ignore))
        ;; Act.
        (zettel-workspace-test-verbs--tab-arrives "arrives" "arrived-ws"))
      ;; Assert.
      (should-not (seq-some (lambda (text)
                              (string-search "elisp.verbs.pending-landing-waiting" text))
                            logs)))))

(ert-deftest zettel-workspace-verbs-a-waiting-landing-is-not-cleared-by-the-record ()
  "Recording the wait must not consume the landing: the tab is still coming."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "kept" "/tmp/w") 0)
      ;; Act.
      (zettel-workspace-verbs--pending-landing-fire))
    ;; Assert.
    (should (equal (plist-get zettel-workspace-verbs--pending-landing :id) "kept"))))

;;;; ---- A landing the user switched away from is withdrawn ----

(defun zettel-workspace-test-verbs--user-switches ()
  "Record that the user switched workspaces in Emacs, as host.el counts it."
  (setq zettel-workspace-host--editor-switches (1+ zettel-workspace-host--editor-switches)))

(ert-deftest zettel-workspace-verbs-a-landing-switched-away-from-before-the-answer-moves-nothing ()
  "A user who switched in Emacs before the answer is not dragged back."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--user-switches)
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "new-ws")))
      ;; Act.
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    ;; Assert.
    (should-not zettel-workspace-test-verbs--selected)))

(ert-deftest zettel-workspace-verbs-a-landing-switched-away-from-before-the-answer-waits-for-nothing ()
  "A withdrawn landing leaves no landing pending for its tab."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--user-switches)
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      ;; Act.
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    ;; Assert.
    (should-not zettel-workspace-verbs--pending-landing)))

(ert-deftest zettel-workspace-verbs-a-withdrawn-landing-is-recorded-at-info ()
  "An automatic move that did not happen says why, with both counts."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let (infos)
      (zettel-workspace-test-verbs--user-switches)
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil))
                ((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        ;; Act.
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
      ;; Assert.
      (should (member "elisp.verbs.landing-withdrawn id=new dir=/tmp/n edge=answered reason=user-switched dispatched-at=0 now=1"
                      infos)))))

(ert-deftest zettel-workspace-verbs-a-landing-switched-away-from-while-waiting-moves-nothing ()
  "A switch in Emacs while the tab is on its way withdraws the landing."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    (zettel-workspace-test-verbs--user-switches)
    ;; Act.
    (zettel-workspace-test-verbs--tab-arrives "new" "new-ws")
    ;; Assert.
    (should-not zettel-workspace-test-verbs--selected)))

(ert-deftest zettel-workspace-verbs-a-withdrawn-waiting-landing-is-cleared ()
  "The tab arrived and the landing was judged, so nothing stays pending."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    (zettel-workspace-test-verbs--user-switches)
    ;; Act.
    (zettel-workspace-test-verbs--tab-arrives "new" "new-ws")
    ;; Assert.
    (should-not zettel-workspace-verbs--pending-landing)))

(ert-deftest zettel-workspace-verbs-a-waiting-landing-with-no-switch-still-lands ()
  "Without a switch in Emacs the tab's arrival lands the user as before."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    ;; Act.
    (zettel-workspace-test-verbs--tab-arrives "new" "new-ws")
    ;; Assert.
    (should (equal zettel-workspace-test-verbs--selected '("/tmp/n")))))

(ert-deftest zettel-workspace-verbs-a-landing-is-an-automatic-switch ()
  "The landing's own activation must not count as the user's switch."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let (automatic)
      (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "new-ws"))
                ((symbol-function 'zettel-workspace-switch-to-project)
                 (lambda (_dir) (setq automatic zettel-workspace-host-automatic-switch))))
        ;; Act.
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
      ;; Assert.
      (should automatic))))

(ert-deftest zettel-workspace-verbs-a-landing-is-held-while-a-minibuffer-is-active ()
  "A landing whose tab arrives while the user types moves nothing yet."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) nil)))
      (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0))
    (cl-letf (((symbol-function 'zettel-workspace--minibuffer-active-p) (lambda () t)))
      ;; Act.
      (zettel-workspace-test-verbs--tab-arrives "new" "new-ws"))
    ;; Assert.
    (should-not zettel-workspace-test-verbs--selected)
    (should (equal (mapcar #'car zettel-workspace--minibuffer-held) '(landing)))))

(ert-deftest zettel-workspace-verbs-a-held-landing-lands-once-the-minibuffer-exits ()
  "The held landing is made when the minibuffer has gone, as Emacs's own move."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let ((active t) automatic)
      (cl-letf (((symbol-function 'zettel-workspace--minibuffer-active-p) (lambda () active))
                ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) "new-ws"))
                ((symbol-function 'zettel-workspace-switch-to-project)
                 (lambda (dir)
                   (setq automatic zettel-workspace-host-automatic-switch)
                   (push dir zettel-workspace-test-verbs--selected))))
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0)
        (setq active nil)
        ;; Act.
        (zettel-workspace--minibuffer-release))
      ;; Assert.
      (should (equal zettel-workspace-test-verbs--selected '("/tmp/n")))
      (should automatic))))

(ert-deftest zettel-workspace-verbs-a-held-landing-whose-workspace-left-is-dropped ()
  "A workspace gone from the roster by the release is not landed on: the drop is
said."
  ;; Arrange.
  (zettel-workspace-test-verbs--with nil
    (let ((active t) (tab "new-ws") infos)
      (cl-letf (((symbol-function 'zettel-workspace--minibuffer-active-p) (lambda () active))
                ((symbol-function 'zettel-workspace--ws-by-ref-id) (lambda (_id) tab))
                ((symbol-function 'zettel-workspace--emit-info)
                 (zettel-workspace-test--record-into infos)))
        (zettel-workspace-verbs-select-minted (zettel-workspace-test-verbs--ref "new" "/tmp/n") 0)
        (setq active nil tab nil)
        ;; Act.
        (zettel-workspace--minibuffer-release))
      ;; Assert.
      (should-not zettel-workspace-test-verbs--selected)
      (should (member "elisp.verbs.landing-dropped ws=new-ws id=new reason=workspace-gone"
                      infos)))))

;;;; ---- The arrival reason a verb leaves for the roster (owner ruling #6) ----

(ert-deftest zettel-workspace-verbs-create-claims-its-arrival-as-created ()
  "A create leaves `created' for the tab it is about to be given."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created
                                  (zettel-workspace-test-verbs--ref "made" "/tmp/made"))
      ;; Act.
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
      ;; Assert.
      (should (equal (zettel-workspace--panels-take-arrival-reason "made") "created")))))

(ert-deftest zettel-workspace-verbs-fork-claims-its-arrival-as-forked ()
  "A fork leaves `forked', so its panels open naming the verb that asked."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created
                                  (zettel-workspace-test-verbs--ref "child" "/tmp/child"))
      ;; Act.
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard
                              :owner (zettel-workspace-test-verbs--ref) :fork-of (zettel-workspace-test-verbs--ref))
      ;; Assert.
      (should (equal (zettel-workspace--panels-take-arrival-reason "child") "forked")))))

(ert-deftest zettel-workspace-verbs-one-shot-claims-its-arrival-though-it-never-selects ()
  "A one-shot never stands on its workspace, and still opens its panels."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created
                                  (zettel-workspace-test-verbs--ref "shot" "/tmp/shot"))
      ;; Act.
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :one-shot :prompt "go")
      ;; Assert.
      (should (equal (zettel-workspace--panels-take-arrival-reason "shot") "created")))))

(ert-deftest zettel-workspace-verbs-open-claims-its-arrival-as-reopened ()
  "Re-opening a closed workspace leaves `reopened' for its returning tab."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with nil
      ;; Act.
      (zettel-workspace-verb-open (zettel-workspace-test-verbs--ref "back" "/tmp/back"))
      ;; Assert.
      (should (equal (zettel-workspace--panels-take-arrival-reason "back") "reopened")))))

(ert-deftest zettel-workspace-verbs-a-refused-create-claims-no-arrival ()
  "A create the daemon refused mints nothing, so it claims no arrival."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with
        (list (cons :create (list :failure (list :arm :error :value nil))))
      ;; Act.
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
      ;; Assert.
      (should (equal (zettel-workspace--panels-take-arrival-reason "ws-id-1") "arrived")))))

;;;; ---- RegisterRepository ----
;;
;; `SPC j .': a repository joins the roster on its own, picked as a FILE
;; inside it.  A repository used to enter only as a side effect of
;; registering a workspace, so a checkout nobody had worked in yet could not
;; be named at all.

(defun zettel-workspace-test-verbs--register-repository-answer
    (&optional already-known workspace-already-known)
  "Return the answers alist for a RegisterRepository that SUCCEEDED.
ALREADY-KNOWN non-nil scripts the idempotent answer for the REPOSITORY,
and WORKSPACE-ALREADY-KNOWN the one for the main-worktree WORKSPACE the
same call registers.  The two are independent, which is why they are two
arguments."
  (list (cons :register-repository
              (list :response
                    (list :arm :success
                          :value (list :repository (zettel-workspace-test-verbs--repo-ref)
                                       :already-known already-known
                                       :workspace (list :id "ws-id-1"
                                                        :dir "/tmp/zettel-workspace-test/repo")
                                       :workspace-already-known
                                       workspace-already-known))))))

(defmacro zettel-workspace-test-verbs--picking-file (path &rest body)
  "Run BODY with `read-file-name' answering PATH."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) ,path)))
     ,@body))

(ert-deftest zettel-workspace-verbs-register-repository-sends-the-picked-path ()
  "The request carries the FILE the user picked, verbatim."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/lisp/verbs.el"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (equal (zettel-workspace-test-verbs--request :register-repository)
                     (list :path "/tmp/zettel-workspace-test/repo/lisp/verbs.el"))))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-a-fresh-registration ()
  "A repository the daemon minted is echoed as registered, by its resolved dir."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "registered repository /tmp/zettel-workspace-test/repo")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-the-workspace-it-opened ()
  "The ack names BOTH facts: the repository, and the workspace opened with it.
The main worktree is what `SPC p p\=' can then switch to, so a report that
named only the repository would omit the half the owner asked for."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "registered repository /tmp/zettel-workspace-test/repo; workspace repo opened")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-a-workspace-already-known ()
  "A main worktree already registered is reported as already known, not opened."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer nil t)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "registered repository /tmp/zettel-workspace-test/repo; workspace repo already known")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-the-two-already-knowns-apart ()
  "The repository may be already known while its workspace is freshly opened.
That is the state a repository registered before the workspace half landed
is in, so the two bools are reported independently rather than as one."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer t nil)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "already known repository /tmp/zettel-workspace-test/repo; workspace repo opened")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-one-already-known ()
  "`already_known' is an ANSWER: the command says so rather than claiming a mint."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer t t)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "already known repository /tmp/zettel-workspace-test/repo; workspace repo already known")))))

(ert-deftest zettel-workspace-verbs-register-repository-claims-its-arrival-as-registered ()
  "`SPC j .\' leaves `registered\' so the ROSTER opens the workspace it asked for.
The new workspace is born in this editor when its roster row arrives, and
the roster opens panels only for an arrival a verb claimed by name -- so
claiming it is what makes the tab a real one to switch to."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
      (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
        ;; Act.
        (zettel-workspace-register-repository)
        ;; Assert.
        (should (equal (zettel-workspace--panels-take-arrival-reason "ws-id-1")
                       "registered"))))))

(ert-deftest zettel-workspace-verbs-register-repository-switches-to-the-new-workspace-tab ()
  "Registering a repository STANDS THE USER ON its main worktree's own tab."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      (zettel-workspace-test-verbs--tab-arrives "ws-id-1" "repo-ws")
      ;; Assert.
      (should (equal zettel-workspace-test-verbs--tab-switched '("repo-ws"))))))

(ert-deftest zettel-workspace-verbs-register-repository-leaves-the-origin-workspace-alone ()
  "The workspace the command was RUN FROM is not touched by the switch.
Landing by project DIRECTORY let Doom pick the perspective by the repo
directory's basename, miss the workspace's own tab, and mint one from the
origin's window configuration -- which is how `SPC j .\' run from iterm-2
turned iterm-2 into explanation-engine.  The landing is by identity now,
so no project switch is made at all."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      (zettel-workspace-test-verbs--tab-arrives "ws-id-1" "repo-ws")
      ;; Assert.
      (should-not zettel-workspace-test-verbs--selected))))

(ert-deftest zettel-workspace-verbs-register-repository-switches-to-an-already-known-workspace ()
  "A main worktree already registered still gets switched to, not skipped.
`already_known\' is an answer about MINTING, never a reason to leave the
user where they were."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer t t)
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      (zettel-workspace-test-verbs--tab-arrives "ws-id-1" "repo-ws")
      ;; Assert.
      (should (equal zettel-workspace-test-verbs--tab-switched '("repo-ws"))))))

(ert-deftest zettel-workspace-verbs-a-refused-register-repository-switches-nowhere ()
  "A refusal moves the user NOWHERE: there is no workspace to come up on."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :not-in-a-repository
                                                        :value nil))))))
    (zettel-workspace-test-verbs--picking-file "/tmp/elsewhere/loose.txt"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should-not zettel-workspace-test-verbs--tab-switched))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-a-path-in-no-repository ()
  "The `not_in_a_repository' arm reaches the user as its own sentence."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :not-in-a-repository
                                                        :value nil))))))
    (zettel-workspace-test-verbs--picking-file "/tmp/elsewhere/loose.txt"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "that path is not inside a git repository: /tmp/elsewhere/loose.txt")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-an-unreadable-path ()
  "The `unreadable_path' arm reaches the user as its own sentence."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :unreadable-path
                                                        :value nil))))))
    (zettel-workspace-test-verbs--picking-file "/tmp/absent.txt"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "that path cannot be read: /tmp/absent.txt")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-a-temporary-folder ()
  "The `inside_temporary_directory' arm names the refused folder and why."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :inside-temporary-directory
                                                        :value (list :dir "/private/tmp/scratch"
                                                                     :temporary-root "/private/tmp")))))))
    (zettel-workspace-test-verbs--picking-file "/tmp/scratch/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "/private/tmp/scratch is inside the temporary directory /private/tmp; Zettel does not register temporary folders")))))

(ert-deftest zettel-workspace-verbs-register-repository-refusal-is-recorded-as-an-answer ()
  "The handler records a refusal at INFO: an answer, not a fault (no WARN)."
  (let (records)
    (cl-letf (((symbol-function 'zettel-workspace--emit-log-record)
               (lambda (_ws level _verbosity fmt &rest _)
                 (push (cons level (zettel-workspace-log-site-template fmt)) records))))
      ;; Arrange.
      (zettel-workspace-test-verbs--with
          (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :inside-temporary-directory
                                                        :value (list :dir "/private/tmp/scratch"
                                                                     :temporary-root "/private/tmp")))))))
        (zettel-workspace-test-verbs--picking-file "/tmp/scratch/README.md"
          ;; Act.
          (zettel-workspace-register-repository))))
    ;; Assert.
    (let ((refused (seq-filter (lambda (r) (string-search "register-repository-refused" (cdr r)))
                               records)))
      (should refused)
      (should (seq-every-p (lambda (r) (equal (car r) "info")) refused)))))

(ert-deftest zettel-workspace-verbs-register-repository-falls-through-an-arm-it-has-no-sentence-for ()
  "An arm this command does not know still reports, through the generic path.
A refusal the daemon adds later must reach the user the day it ships."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :some-future-arm
                                                        :value nil))))))
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p "register-repository refused: some-future-arm")))))

(ert-deftest zettel-workspace-verbs-register-repository-reports-a-transport-failure ()
  "Nobody answering is a different fact from the daemon refusing."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository (list :failure (list :detail "no daemon"))))
    (zettel-workspace-test-verbs--picking-file "/tmp/zettel-workspace-test/repo/README.md"
      ;; Act.
      (zettel-workspace-register-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "register-repository failed -- the daemon did not answer")))))

(ert-deftest zettel-workspace-verbs-register-repository-defaults-to-the-buffers-own-file ()
  "The buffer you are looking at is almost always in the repository you mean."
  ;; Arrange.
  (let (prompted-default)
    (cl-letf (((symbol-function 'buffer-file-name) (lambda (&rest _) "/tmp/repo/a/b.el"))
              ((symbol-function 'read-file-name)
               (lambda (_prompt _dir default &rest _) (setq prompted-default default) default)))
      ;; Act.
      (zettel-workspace-verbs--register-repository-read-path))
    ;; Assert.
    (should (equal prompted-default "/tmp/repo/a/b.el"))))

(ert-deftest zettel-workspace-verbs-register-repository-falls-back-to-the-default-directory ()
  "A buffer visiting no file still has a directory, which is a complete answer."
  ;; Arrange.
  (let ((default-directory "/tmp/repo/a/")
        prompted-default)
    (cl-letf (((symbol-function 'buffer-file-name) (lambda (&rest _) nil))
              ((symbol-function 'read-file-name)
               (lambda (_prompt _dir default &rest _) (setq prompted-default default) default)))
      ;; Act.
      (zettel-workspace-verbs--register-repository-read-path))
    ;; Assert.
    (should (equal prompted-default "/tmp/repo/a/"))))

;;;; ---- zettel-workspace-add-existing-repository: the sidebar's "Add existing" ----

(defvar zettel-workspace-test-verbs--directory-read nil
  "The arguments `read-directory-name' was last called with.")

(defmacro zettel-workspace-test-verbs--picking-directory (dir &rest body)
  "Run BODY with `read-directory-name' answering DIR, its arguments kept.
The arguments land in `zettel-workspace-test-verbs--directory-read'."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'read-directory-name)
              (lambda (&rest args) (setq zettel-workspace-test-verbs--directory-read args) ,dir)))
     ,@body))

(ert-deftest zettel-workspace-verbs-add-existing-repository-reads-an-existing-directory ()
  "The picker completes over directories and accepts only one that exists."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-directory "/tmp/zettel-workspace-test/repo/"
      ;; Act.
      (call-interactively #'zettel-workspace-add-existing-repository)
      ;; Assert.
      (should (equal (car zettel-workspace-test-verbs--directory-read) "Add existing repository: "))
      (should (eq (nth 3 zettel-workspace-test-verbs--directory-read) t)))))

(ert-deftest zettel-workspace-verbs-add-existing-repository-sends-the-picked-directory ()
  "The request carries the picked directory, expanded."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-directory "/tmp/zettel-workspace-test/repo/"
      ;; Act.
      (call-interactively #'zettel-workspace-add-existing-repository)
      ;; Assert.
      (should (equal (zettel-workspace-test-verbs--request :register-repository)
                     (list :path "/tmp/zettel-workspace-test/repo/"))))))

(ert-deftest zettel-workspace-verbs-add-existing-repository-switches-to-the-new-workspace-tab ()
  "Adding an existing repository stands the user on its main worktree's tab."
  ;; Arrange.
  (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--register-repository-answer)
    (zettel-workspace-test-verbs--picking-directory "/tmp/zettel-workspace-test/repo/"
      ;; Act.
      (call-interactively #'zettel-workspace-add-existing-repository)
      (zettel-workspace-test-verbs--tab-arrives "ws-id-1" "repo-ws")
      ;; Assert.
      (should (equal zettel-workspace-test-verbs--tab-switched '("repo-ws"))))))

(ert-deftest zettel-workspace-verbs-add-existing-repository-reports-a-refusal ()
  "A refusal of the picked directory is reported as `SPC j .\=''s is."
  ;; Arrange.
  (zettel-workspace-test-verbs--with
      (list (cons :register-repository
                  (list :response
                        (list :arm :error
                              :value (list :cause (list :arm :unreadable-path
                                                        :value nil))))))
    (zettel-workspace-test-verbs--picking-directory "/tmp/absent/"
      ;; Act.
      (call-interactively #'zettel-workspace-add-existing-repository)
      ;; Assert.
      (should (zettel-workspace-test-verbs--messaged-p
               "that path cannot be read: /tmp/absent/")))))

(ert-deftest zettel-workspace-verbs-every-repository-picker-registers-through-one-send ()
  "Both pickers hand their pick to
`zettel-workspace-verbs--register-repository-path'.
A picker sending RegisterRepository by a path of its own would drift from
the landing and the reports the shared send makes."
  ;; Arrange.
  (let (sent)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--register-repository-path)
               (lambda (path) (push path sent)))
              ((symbol-function 'zettel-workspace-verbs--register-repository-read-path)
               (lambda () "/tmp/repo/a.el")))
      (zettel-workspace-test-verbs--picking-directory "/tmp/repo/"
        ;; Act.
        (call-interactively #'zettel-workspace-register-repository)
        (call-interactively #'zettel-workspace-add-existing-repository)))
    ;; Assert.
    (should (equal sent '("/tmp/repo/" "/tmp/repo/a.el")))))

(ert-deftest zettel-workspace-verbs-add-repository-requested-opens-the-picker ()
  "The daemon's relay of the sidebar's button opens the repository picker."
  ;; Arrange.
  (let (asked)
    (cl-letf (((symbol-function 'zettel-workspace--open-requested-prompt)
               (lambda (_scope label key command) (setq asked (list label key command)))))
      ;; Act.
      (zettel-workspace-verbs-add-repository-requested))
    ;; Assert.
    (should (equal asked '("repository picker" add-repository zettel-workspace-add-existing-repository)))))

;;;; ---- zettel-workspace-verbs--send-op: the op dies with the rpc's own end ----

(defmacro zettel-workspace-test-verbs--send-op-with (answer &rest body)
  "Run BODY with `zettel-workspace-verbs--send' answering ANSWER to its caller.
ANSWER is (KEY . VALUE): the callback KEY the fake dispatcher invokes."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'zettel-workspace-verbs--send)
              (lambda (_rpc _conn _request &rest keys)
                (let ((fn (plist-get keys (car ,answer))))
                  (when fn (funcall fn (cdr ,answer)))))))
     ,@body))

(ert-deftest zettel-workspace-verbs-send-op-forgets-the-op-on-every-end-of-the-rpc ()
  "A success, a refusal and no answer each retire the op before the callback."
  (dolist (end '(:on-success :on-error :on-transport-failure))
    (clrhash zettel-workspace-mutation-progress--pending)
    (zettel-workspace-mutation-progress-register "op-e" :on-stage #'ignore)
    (let (seen-registered)
      (zettel-workspace-test-verbs--send-op-with (cons end 'value)
        (apply #'zettel-workspace-verbs--send-op "op-e" #'ignore nil nil
               (list end (lambda (_) (setq seen-registered
                                           (gethash "op-e" zettel-workspace-mutation-progress--pending))))))
      (should-not (gethash "op-e" zettel-workspace-mutation-progress--pending))
      (should-not seen-registered))))

(ert-deftest zettel-workspace-verbs-send-op-keeps-an-accepted-op ()
  "An accepted ack keeps the op: its end is still on the progress channel."
  (clrhash zettel-workspace-mutation-progress--pending)
  (zettel-workspace-mutation-progress-register "op-a" :on-stage #'ignore)
  (zettel-workspace-test-verbs--send-op-with (cons :on-accepted 'value)
    (zettel-workspace-verbs--send-op "op-a" #'ignore nil nil :on-accepted #'ignore))
  (should (gethash "op-a" zettel-workspace-mutation-progress--pending)))

(ert-deftest zettel-workspace-verbs-send-op-lets-on-error-claim-the-arm ()
  "ON-ERROR's answer is what the dispatcher reads as the claim."
  (let (claimed)
    (cl-letf (((symbol-function 'zettel-workspace-verbs--send)
               (lambda (_rpc _conn _request &rest keys)
                 (setq claimed (funcall (plist-get keys :on-error) 'value)))))
      (zettel-workspace-verbs--send-op "op-c" #'ignore nil nil :on-error (lambda (_) 'mine)))
    (should (eq claimed 'mine))))

;;;; ---- One set of row readers ----

(ert-deftest zettel-workspace-verbs-repo-space-of-ws-finds-a-workspace-in-a-subsection ()
  "A workspace whose row sits in a subsection is in its repository's space."
  ;; Arrange
  (let* ((row (list :workspace (list :workspace (list :id "ws-sub" :dir "/w/sub"))))
         (subsection (zettel-workspace-test--subsection-space
                      (list :workspace (list :workspace (list :id "sub-lead" :dir "/w/sub-lead")))
                      "sub" "sub-lead" (zettel-workspace-test--open-rows (list row))))
         (space (zettel-workspace-test--repository-space
                 (list :workspace (list :workspace (list :id "lead" :dir "/r/1")))
                 "repo" (list :id "repo-1" :dir "/r/1") (list subsection)))
         (roster (list :repository (list :spaces (list space)))))
    (cl-letf (((symbol-function 'zettel-workspace-host-ref)
               (lambda (_ws) (list :id "ws-sub" :dir "/w/sub"))))
      ;; Act / Assert
      (should (eq (zettel-workspace-verbs--repo-space-of-ws "ws-sub" roster) space)))))

(ert-deftest zettel-workspace-verbs-repo-space-of-ws-finds-the-repositorys-lead ()
  "The repository's lead is in its own repository's space."
  ;; Arrange
  (let* ((space (zettel-workspace-test--repository-space
                 (list :workspace (list :workspace (list :id "lead" :dir "/r/1")))
                 "repo" (list :id "repo-1" :dir "/r/1") nil))
         (roster (list :repository (list :spaces (list space)))))
    (cl-letf (((symbol-function 'zettel-workspace-host-ref)
               (lambda (_ws) (list :id "lead" :dir "/r/1"))))
      ;; Act / Assert
      (should (eq (zettel-workspace-verbs--repo-space-of-ws "lead" roster) space)))))

(ert-deftest zettel-workspace-verbs-repo-space-ref-is-the-spaces-key ()
  "The echo token a create takes is the repository space's own key."
  ;; Arrange
  (let ((space (zettel-workspace-test-verbs--space (zettel-workspace-test-verbs--repo-ref) "repo-one" nil)))
    ;; Act / Assert
    (should (equal (zettel-workspace-verbs--repo-space-ref space) (zettel-workspace-test-verbs--repo-ref)))))

(ert-deftest zettel-workspace-verbs-repo-space-label-is-the-spaces-name ()
  "A repository is offered under its space's drawn name."
  ;; Arrange
  (let ((space (zettel-workspace-test-verbs--space (zettel-workspace-test-verbs--repo-ref) "repo-one" nil)))
    ;; Act / Assert
    (should (equal (zettel-workspace-verbs--repo-space-label space) "repo-one"))))

;;;; ---- The family refusals (zettel.v1 family.proto) ----

(ert-deftest zettel-workspace-verbs-family-sentence-says-a-repository-lead-stays-open ()
  "The repository_lead refusal says the lead always stays open and how to put it
away."
  (should (equal (zettel-workspace-verbs-family-sentence "finish" :repository-lead nil)
                 "finish refused: this is the repository's lead, which always stays open; fold the repository to put it away")))

(ert-deftest zettel-workspace-verbs-family-sentence-names-the-open-children ()
  "A refusal for open children names each of them, and what to finish."
  (should (equal (zettel-workspace-verbs-family-sentence
                  "finish" :has-open-children
                  '(:parent (:id "p" :dir "/w/parent") :children ((:id "a" :dir "/w/child-a"))))
                 "finish refused: child-a is still open under this workspace; finish it first"))
  (should (equal (zettel-workspace-verbs-family-sentence
                  "hide" :has-open-children
                  '(:parent (:id "p" :dir "/w/parent")
                    :children ((:id "a" :dir "/w/child-a") (:id "b" :dir ""))))
                 "hide refused: child-a, b are still open under this workspace; finish them first")))

(ert-deftest zettel-workspace-verbs-family-sentence-names-the-workspaces-landing-into-it ()
  "A refusal for workspaces landing into the parent names them with its children."
  (should (equal (zettel-workspace-verbs-family-sentence
                  "finish" :has-open-children
                  '(:parent (:id "p" :dir "/w/parent") :children ((:id "a" :dir "/w/child-a"))
                    :landing-into ((:id "l" :dir "/w/lander"))))
                 "finish refused: child-a, lander are still open under or landing into this workspace; finish them first"))
  (should (equal (zettel-workspace-verbs-family-sentence
                  "merge" :has-open-children
                  '(:parent (:id "p" :dir "/w/parent") :landing-into ((:id "l" :dir "/w/lander"))))
                 "parent still has open workspaces under or landing into it (lander); resolve and finish all of them before a one-shot merge")))

(ert-deftest zettel-workspace-verbs-family-sentence-asks-a-merge-to-resolve-the-children-first ()
  "A merge refused for open children asks them resolved and finished before a
one-shot merge."
  (should (equal (zettel-workspace-verbs-family-sentence
                  "merge" :has-open-children
                  '(:parent (:id "p" :dir "/w/parent") :children ((:id "a" :dir "/w/child-a"))))
                 "parent still has open child workspaces (child-a); resolve and finish all of them before a one-shot merge")))

(ert-deftest zettel-workspace-verbs-family-sentence-names-the-parent-and-its-state ()
  "A refusal for a parent that is not open says which parent and what to do."
  (dolist (spec '((:backlogged "open refused: its parent parent is backlogged; show the parent first")
                  (:finished "open refused: its parent parent is finished; reopen the parent first")
                  (:finishing "open refused: its parent parent finishes once its queued merge lands")))
    (should (equal (zettel-workspace-verbs-family-sentence
                    "open" :parent-not-open
                    (list :parent '(:id "p" :dir "/w/parent") :state (list :arm (car spec) :value nil)))
                   (cadr spec)))))

(ert-deftest zettel-workspace-verbs-family-sentence-refuses-a-state-it-cannot-word ()
  "A parent state this build does not know is an error, never a guess."
  (should-error (zettel-workspace-verbs-family-sentence
                 "open" :parent-not-open '(:parent (:id "p" :dir "/w/p") :state (:arm :frozen :value nil)))))

(ert-deftest zettel-workspace-verbs-family-sentence-is-nil-for-any-other-arm ()
  "Only the two family refusals are worded here."
  (should-not (zettel-workspace-verbs-family-sentence "finish" :blocked nil)))

(ert-deftest zettel-workspace-verbs-a-family-refusal-is-said-in-words-at-info ()
  "The refusal reporter records a family refusal at INFO and says it in words."
  ;; Arrange
  (let (infos warns said)
    (cl-letf (((symbol-function 'zettel-workspace-host-route-handover) (lambda (&rest _) nil))
              ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos))
              ((symbol-function 'zettel-workspace--emit-warn) (zettel-workspace-test--record-into warns))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
      ;; Act
      (zettel-workspace-verbs--on-refusal
       "ws" "finish"
       '(:cause (:arm :has-open-children
                 :value (:parent (:id "p" :dir "/w/parent") :children ((:id "a" :dir "/w/child-a")))))))
    ;; Assert
    (should (equal said "zettel: finish refused: child-a is still open under this workspace; finish it first"))
    (should (seq-some (lambda (text) (string-prefix-p "elisp.verbs.finish-family-refused" text)) infos))
    (should (null warns))))

(ert-deftest zettel-workspace-verbs-register-words-a-parent-not-open ()
  "An announcement refused for a finished parent names the parent."
  (should (equal (zettel-workspace-verbs-register-refusal-sentence
                  "/w/child"
                  '(:cause (:arm :parent-not-open
                            :value (:parent (:id "p" :dir "/w/parent") :state (:arm :finished :value nil)))))
                 "register refused: its parent parent is finished; reopen the parent first")))

(ert-deftest zettel-workspace-verbs-register-words-a-transferring-away ()
  "An announcement refused for a workspace handed to the successor names the
successor and when to try again."
  (should (equal (zettel-workspace-verbs-register-refusal-sentence
                  "/w/x" '(:cause (:arm :transferring-away :value (:address "127.0.0.1:7001"))))
                 "/w/x is being handed over to the successor daemon at 127.0.0.1:7001; add it again once the handover ends")))

(ert-deftest zettel-workspace-verbs-a-swap-of-two-workspaces-that-are-not-siblings-is-said-in-words ()
  "A swap refused not_siblings is an answer, said in words."
  (let (said)
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore)
              ((symbol-function 'message) (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
      (should (zettel-workspace-verbs--no-tab-to-take "swap" "kid" "root" '(:cause (:arm :not-siblings :value nil)))))
    (should (equal said "zettel: kid and root are not siblings, so kid cannot take that tab"))))

;;;; ---- A create refused by a daemon handing over ----

(defvar zettel-workspace-test-verbs--create-sends nil
  "Each create sent, as (CONN . REQUEST), oldest first.")

(defun zettel-workspace-test-verbs--handover-refusal (address)
  "The decoded `transferring_away' refusal naming ADDRESS."
  (list :arm :error :value (list :cause (list :arm :transferring-away :value (list :address address)))))

(defmacro zettel-workspace-test-verbs--with-create-answers (answers &rest body)
  "Run BODY with each create answered by the next of ANSWERS, then success.
Every send is recorded in `zettel-workspace-test-verbs--create-sends'."
  (declare (indent 1))
  `(let ((zettel-workspace-test-verbs--create-sends nil)
         (pending ,answers))
     (cl-letf (((symbol-function 'zettel-workspace-rpc-create-workspace)
                (lambda (conn request &rest keys)
                  (setq zettel-workspace-test-verbs--create-sends
                        (append zettel-workspace-test-verbs--create-sends (list (cons conn request))))
                  (funcall (plist-get keys :on-response)
                           (or (pop pending) (list :arm :success :value nil))))))
       ,@body)))

(ert-deftest zettel-workspace-verbs-create-handed-over-is-sent-to-the-accepted-successor ()
  "A daemon handing over refuses the create naming its successor; the same
create is sent there at once when that successor is already accepted."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-create-answers
        (list (zettel-workspace-test-verbs--handover-refusal "127.0.0.1:9100"))
      (cl-letf (((symbol-function 'zettel-workspace-link-successor-at)
                 (lambda (address) (and (equal address "127.0.0.1:9100") 'successor-conn))))
        ;; Act
        (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard :name "chosen")
        ;; Assert
        (let ((sends zettel-workspace-test-verbs--create-sends))
          (should (equal (mapcar #'car sends) '(test-conn successor-conn)))
          (should (equal (plist-get (cdr (nth 0 sends)) :form)
                         (plist-get (cdr (nth 1 sends)) :form))))
        (should-not (zettel-workspace-test-verbs--messaged-p "creation FAILED"))))))

(ert-deftest zettel-workspace-verbs-create-handed-over-waits-for-a-pending-successor ()
  "A successor still pending acceptance is sent nothing until it is accepted,
and the create is sent once then."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-create-answers
        (list (zettel-workspace-test-verbs--handover-refusal "127.0.0.1:9100"))
      (let ((zettel-workspace-link-handover-functions nil))
        (cl-letf (((symbol-function 'zettel-workspace-link-successor-at) (lambda (_address) nil)))
          ;; Act
          (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
          (should (= (length zettel-workspace-test-verbs--create-sends) 1))
          (run-hook-with-args 'zettel-workspace-link-handover-functions 'test-conn 'successor-conn)
          ;; Assert
          (should (equal (mapcar #'car zettel-workspace-test-verbs--create-sends)
                         '(test-conn successor-conn))))))))

(ert-deftest zettel-workspace-verbs-create-handed-over-twice-is-a-failure ()
  "The one resend is never resent: a successor handing over too fails the create."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-create-answers
        (list (zettel-workspace-test-verbs--handover-refusal "127.0.0.1:9100")
              (zettel-workspace-test-verbs--handover-refusal "127.0.0.1:9200"))
      (cl-letf (((symbol-function 'zettel-workspace-link-successor-at) (lambda (_address) 'successor-conn)))
        ;; Act
        (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
        ;; Assert
        (should (= (length zettel-workspace-test-verbs--create-sends) 2))
        (should (zettel-workspace-test-verbs--messaged-p
                 "workspace creation FAILED: the daemon's successor was itself handing over"))))))

(ert-deftest zettel-workspace-verbs-create-handed-over-without-an-address-is-a-failure ()
  "A `transferring_away' naming no successor is a breach, said as the create's
failure."
  (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-create-answers
        (list (zettel-workspace-test-verbs--handover-refusal ""))
      ;; Act
      (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
      ;; Assert
      (should (= (length zettel-workspace-test-verbs--create-sends) 1))
      (should (zettel-workspace-test-verbs--messaged-p
               "workspace creation FAILED: the daemon refused it as handing over but named no successor")))))

(ert-deftest zettel-workspace-verbs-create-standing-down-says-to-create-again ()
  "A daemon standing down with no successor created nothing, and says so."
  (zettel-workspace-test-verbs--with
      '((:create . (:response (:arm :error :value (:cause (:arm :standing-down :value nil))))))
    ;; Act
    (zettel-workspace-verb-create (zettel-workspace-test-verbs--repo-ref) :standard)
    ;; Assert
    (should (zettel-workspace-test-verbs--messaged-p
             "workspace creation FAILED: the daemon is standing down and created nothing; create it again once it is back"))))

;;;; ---- zettel-workspace-verb-merge-queue: the user is who asks ----

(ert-deftest zettel-workspace-verbs-merge-queue-names-the-user-as-its-requester ()
  "Every queue action Emacs sends names the user as who asked."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (let (sent)
      (cl-letf (((symbol-function 'zettel-workspace-verbs--conn) (lambda () 'conn))
                ((symbol-function 'zettel-workspace-verbs--send)
                 (lambda (_rpc _conn request &rest _) (setq sent request))))
        ;; Act.
        (zettel-workspace-verb-merge-queue '(:arm :pause :repository nil))
        ;; Assert.
        (should (equal (plist-get sent :requester) '(:arm :user)))))))

;;;; ---- The one registration of a create's progress ----

(ert-deftest zettel-workspace-verbs-register-create-progress-claims-the-arrival-on-success ()
  "A succeeded create claims its arrival reason and says it completed."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with nil
      (let (progressed)
        (zettel-workspace-verbs-register-create-progress "op-reg" "forked" (lambda () (setq progressed t)))
        ;; Act.
        (zettel-workspace-mutation-progress-handle
         (list :op-id "op-reg"
               :event (list :arm :create
                            :value (list :arm :succeeded
                                         :value (list :workspace (zettel-workspace-test-verbs--ref "q" "/tmp/q")
                                                      :name "q")))))
        ;; Assert.
        (should progressed)
        (should (equal (zettel-workspace--panels-take-arrival-reason "q") "forked"))
        (should-not (gethash "op-reg" zettel-workspace-mutation-progress--pending))))))

(ert-deftest zettel-workspace-verbs-register-create-progress-says-a-failure ()
  "A failed create is worded as every create's failure is, and calls back."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with nil
      (let (progressed failures)
        (cl-letf (((symbol-function 'zettel-workspace-verbs--create-failure)
                   (lambda (arm detail) (push (list arm detail) failures))))
          (zettel-workspace-verbs-register-create-progress "op-fail" "forked" (lambda () (setq progressed t)))
          ;; Act.
          (zettel-workspace-mutation-progress-handle
           '(:op-id "op-fail" :event (:arm :create :value (:arm :failed :value (:arm :internal :value "boom"))))))
        ;; Assert.
        (should progressed)
        (should (equal failures '((:internal "boom"))))))))

(ert-deftest zettel-workspace-verbs-register-create-progress-needs-no-progress-callback ()
  "Without ON-PROGRESS a stage is still said."
  ;; Arrange.
  (zettel-workspace-test--with-clean-state
    (zettel-workspace-test-verbs--with nil
      (let (stages)
        (cl-letf (((symbol-function 'zettel-workspace-verbs--create-stage-message)
                   (lambda (stage) (push stage stages))))
          (zettel-workspace-verbs-register-create-progress "op-stage" "created")
          ;; Act.
          (zettel-workspace-mutation-progress-handle
           '(:op-id "op-stage" :event (:arm :create :value (:arm :entered-stage :value :naming)))))
        ;; Assert.
        (should (equal stages '(:naming)))))))

;;;; ---- Create: images pasted into a creation prompt ----

(defun zettel-workspace-test-verbs--image-marker (path)
  "Return a creation prompt's marker character for the PNG at PATH."
  (zettel-workspace--image-prompt-marker path "image/png"))

(defmacro zettel-workspace-test-verbs--capturing-read-prompt (args reply &rest body)
  "Run BODY with `zettel-workspace-verbs--read-prompt' answering REPLY.
Each call's argument list is pushed onto ARGS."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'zettel-workspace-verbs--read-prompt)
              (lambda (&rest call) (push call ,args) ,reply)))
     ,@body))

(ert-deftest zettel-workspace-verbs-oneshot-prompt-takes-pasted-images ()
  "`SPC TAB o\\=' reads its commission as a prompt that takes pasted images."
  (let (args)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref))))
        (zettel-workspace-test-verbs--capturing-read-prompt args "commission"
          ;; Act.
          (zettel-workspace-create-oneshot nil))))
    ;; Assert.
    (should (eq (nth 2 (car args)) t))))

(ert-deftest zettel-workspace-verbs-standard-prompt-takes-pasted-images ()
  "`SPC TAB n\\=' reads its initial prompt as a prompt that takes pasted images."
  (let (args)
    (zettel-workspace-test-verbs--with nil
      (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
                 (lambda () (zettel-workspace-test-verbs--repo-ref))))
        (zettel-workspace-test-verbs--capturing-read-prompt args "start"
          ;; Act.
          (zettel-workspace-create-workspace))))
    ;; Assert.
    (should (eq (nth 2 (car args)) t))))

(ert-deftest zettel-workspace-verbs-fork-prompt-takes-pasted-images ()
  "A fork\\='s initial prompt takes pasted images."
  (let (args)
    (zettel-workspace-test-verbs--with (zettel-workspace-test-verbs--created)
      (cl-letf (((symbol-function 'zettel-workspace-verbs--repo-space-of-ws)
                 (lambda (&rest _) (zettel-workspace-test-verbs--repo-space))))
        (zettel-workspace-test-verbs--capturing-read-prompt args "fork it"
          ;; Act.
          (zettel-workspace-fork-workspace))))
    ;; Assert.
    (should (eq (nth 2 (car args)) t))))

(ert-deftest zettel-workspace-verbs-oneshot-sends-a-pasted-image-as-an-image-block ()
  "A commission\\='s pasted image travels as an `ImageBlock' after its words."
  (zettel-workspace-test-verbs--with nil
    (cl-letf (((symbol-function 'zettel-workspace-verbs--zettel-repository)
               (lambda () (zettel-workspace-test-verbs--repo-ref)))
              ((symbol-function 'zettel-workspace-verbs--read-prompt)
               (lambda (&rest _) (concat "look " (zettel-workspace-test-verbs--image-marker "/a.png")))))
      ;; Act.
      (zettel-workspace-create-oneshot nil)
      ;; Assert.
      (should (equal (plist-get (plist-get (plist-get (zettel-workspace-test-verbs--request :create) :form)
                                           :value)
                                :prompt)
                     (list :content
                           (list :blocks
                                 (list (list :arm :text :value (list :text "look "))
                                       (list :arm :image
                                             :value (list :location (list :arm :path :value (list :path "/a.png"))
                                                          :media-type "image/png"))))))))))

(ert-deftest zettel-workspace-verbs-read-prompt-without-images-pastes-no-images ()
  "A prompt not asked to take images (a thread\\='s) installs no image paste keys."
  (let ((bindings (zettel-workspace-test-verbs--prompt-bindings '("C-c C-i"))))
    (should-not (eq (alist-get "C-c C-i" bindings nil nil #'equal)
                    #'zettel-workspace-prompt-attach-clipboard-image))))

(defun zettel-workspace-test-verbs--read-image-prompt (answer)
  "Read an image-taking prompt whose minibuffer answers ANSWER.
Return a plist of the `:text' read, the `:allowed' value of
`minibuffer-allow-text-properties' during the read, the `:bindings' of
`C-y' and `C-c C-i' in its minibuffer, and the `:infos' recorded."
  (let (allowed bindings infos)
    (cl-letf (((symbol-function 'zettel-workspace--ws-current-log-name) (lambda () nil))
              ((symbol-function 'zettel-workspace--emit-log) #'ignore)
              ((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos))
              ((symbol-function 'zettel-workspace--input-image-present-p)
               (lambda (path) (not (equal path "/gone.png"))))
              ((symbol-function 'read-string)
               (lambda (&rest _)
                 (setq allowed minibuffer-allow-text-properties)
                 (with-temp-buffer
                   (use-local-map (make-sparse-keymap))
                   (run-hooks 'minibuffer-setup-hook)
                   (setq bindings (list (key-binding (kbd "C-y"))
                                        (lookup-key (current-local-map) (kbd "C-c C-i")))))
                 answer)))
      (let ((text (zettel-workspace-verbs--read-prompt "Commission: " nil t)))
        (list :text text :allowed allowed :bindings bindings :infos infos)))))

(ert-deftest zettel-workspace-verbs-read-image-prompt-answers-its-images ()
  "The answer keeps each pasted image as its marker, in place."
  (let* ((read (zettel-workspace-test-verbs--read-image-prompt
                (concat "look " (zettel-workspace-test-verbs--image-marker "/a.png"))))
         (parts (zettel-workspace--input-string-parts (plist-get read :text))))
    (should (equal parts '("look " (:path "/a.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-verbs-read-image-prompt-keeps-the-minibuffer-s-properties ()
  "The minibuffer is read with its text properties, so the markers survive."
  (should (eq (plist-get (zettel-workspace-test-verbs--read-image-prompt "words") :allowed) t)))

(ert-deftest zettel-workspace-verbs-read-image-prompt-pastes-images-in-its-minibuffer ()
  "The minibuffer\\='s paste keys paste images, and `C-c C-i\\=' attaches one."
  (should (equal (plist-get (zettel-workspace-test-verbs--read-image-prompt "words") :bindings)
                 '(zettel-workspace-prompt-yank zettel-workspace-prompt-attach-clipboard-image))))

(ert-deftest zettel-workspace-verbs-read-image-prompt-records-its-images ()
  "The read is recorded at info with how many images it carries."
  (let ((read (zettel-workspace-test-verbs--read-image-prompt
               (concat "look " (zettel-workspace-test-verbs--image-marker "/a.png")))))
    (should (seq-some (lambda (line) (string-match-p "elisp.verbs.read-prompt images=1" line))
                      (plist-get read :infos)))))

(ert-deftest zettel-workspace-verbs-read-image-prompt-refuses-images-without-words ()
  "An answer of images alone is refused at info before any request is built."
  (let (infos)
    (cl-letf (((symbol-function 'zettel-workspace--emit-info) (zettel-workspace-test--record-into infos))
              ((symbol-function 'read-string)
               (lambda (&rest _) (concat " " (zettel-workspace-test-verbs--image-marker "/a.png")))))
      ;; Act.
      (let ((err (should-error (zettel-workspace-verbs--read-prompt "Commission: " nil t) :type 'user-error)))
        ;; Assert.
        (should (string-match-p "rides the words of the prompt" (cadr err)))))
    (should (seq-some (lambda (line) (string-match-p "cause=images-without-words images=1" line)) infos))))

(ert-deftest zettel-workspace-verbs-read-image-prompt-refuses-a-missing-image ()
  "A recalled draft whose image file is gone is refused naming it."
  (cl-letf (((symbol-function 'zettel-workspace--emit-info) #'ignore)
            ((symbol-function 'zettel-workspace--input-image-present-p) (lambda (_path) nil))
            ((symbol-function 'read-string)
             (lambda (&rest _) (concat "look " (zettel-workspace-test-verbs--image-marker "/gone.png")))))
    (let ((err (should-error (zettel-workspace-verbs--read-prompt "Commission: " nil t) :type 'user-error)))
      (should (string-match-p "gone.png" (cadr err))))))

(ert-deftest zettel-workspace-verbs-prompt-history-text-keeps-markers-and-nothing-else ()
  "The persisted form keeps each image marker and drops every other property."
  (let* ((text (concat (propertize "look " 'face 'bold 'fontified t)
                       (zettel-workspace-test-verbs--image-marker "/a.png")))
         (kept (zettel-workspace-verbs--prompt-history-text text)))
    (should (equal-including-properties kept
                                        (concat "look " (zettel-workspace-test-verbs--image-marker "/a.png"))))))

(ert-deftest zettel-workspace-verbs-read-persisted-keeps-a-pasted-image-in-the-file ()
  "A draft\\='s pasted image is saved with it, so recalling the draft recalls the
image."
  (zettel-workspace-test-verbs--with-history-file file
    ;; Arrange.
    (cl-letf (((symbol-function 'read-string)
               (zettel-workspace-test-verbs--fake-minibuffer
                (list "look " (zettel-workspace-test-verbs--image-marker "/a.png")))))
      ;; Act.
      (zettel-workspace-verbs--read-string-persisted "Q: " nil file))
    ;; Assert.
    (should (equal (zettel-workspace--input-string-parts (car (zettel-workspace--read-sexp-file file)))
                   '("look " (:path "/a.png" :media-type "image/png"))))))

(ert-deftest zettel-workspace-verbs-said-of-words-alone-is-one-text-block ()
  "A creation prompt of words alone is one text block, as before images."
  (should (equal (zettel-workspace-verbs--said "fix it")
                 '(:content (:blocks ((:arm :text :value (:text "fix it"))))))))

;;;; ---- A finish of a workspace with open children asks what to do with them ----

(defconst zettel-workspace-test-verbs--family-fields
  '(:parent (:id "p" :dir "/w/parent")
    :children ((:id "a" :dir "/w/a") (:id "b" :dir "/w/b"))
    :landing-into ((:id "l" :dir "/w/l")))
  "A `WorkspaceHasOpenChildren' refusal's fields: two children and one lander.")

(defun zettel-workspace-test-verbs--offer (key children)
  "Offer the children choice with the user pressing KEY; return (VERBED RESENT
DEPARENTED PROMPTS)."
  (let (verbed (resent 0) (deparented 0) prompts)
    (cl-letf (((symbol-function 'read-char-choice)
               (lambda (prompt chars) (push (list prompt chars) prompts) key))
              ((symbol-function 'zettel-workspace--emit-info) #'ignore)
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-verbs--offer-finish-children-choice
       "ws-one" zettel-workspace-test-verbs--family-fields children
       (lambda (member children done)
         (push (list (plist-get member :id) children) verbed)
         (funcall done))
       (lambda () (cl-incf resent))
       (lambda () (cl-incf deparented))))
    (list (nreverse verbed) resent deparented (nreverse prompts))))

(defconst zettel-workspace-test-verbs--children-prompt
  '(("This workspace has children. Cancel (x), Close all (a), Close and de-parent children (c)" (?x ?a ?c)))
  "The one question the children choice asks, with the keys it reads.")

(ert-deftest zettel-workspace-verbs-finish-children-x-sends-nothing ()
  "On x no member is touched, the parent is not asked again, and nothing is
de-parented."
  (should (equal (zettel-workspace-test-verbs--offer ?x nil)
                 (list nil 0 0 zettel-workspace-test-verbs--children-prompt))))

(ert-deftest zettel-workspace-verbs-finish-children-a-closes-the-last-listed-first-then-resends ()
  "On a every member is finished, the last listed first, then the parent is asked
again."
  (should (equal (zettel-workspace-test-verbs--offer ?a nil)
                 (list '(("l" :all) ("b" :all) ("a" :all)) 1 0 zettel-workspace-test-verbs--children-prompt))))

(ert-deftest zettel-workspace-verbs-finish-children-c-finishes-the-parent-alone-de-parenting ()
  "On c no member is touched and the parent's finish is asked to de-parent its
children."
  (should (equal (zettel-workspace-test-verbs--offer ?c nil)
                 (list nil 0 1 zettel-workspace-test-verbs--children-prompt))))

(ert-deftest zettel-workspace-verbs-finish-children-all-in-advance-asks-nothing ()
  "A member of a family already being closed is closed with its own family,
unasked."
  (should (equal (zettel-workspace-test-verbs--offer ?x :all)
                 '((("l" :all) ("b" :all) ("a" :all)) 1 0 nil))))

(ert-deftest zettel-workspace-verbs-finish-children-records-the-key-and-the-children ()
  "The answer is recorded at INFO with the key pressed and the children it
concerns."
  (let (logged)
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?c))
              ((symbol-function 'zettel-workspace--emit-info)
               (lambda (_ws site &rest values) (push (zettel-workspace-log-site-render site values) logged)))
              ((symbol-function 'message) #'ignore))
      (zettel-workspace-verbs--offer-finish-children-choice
       "ws-one" zettel-workspace-test-verbs--family-fields nil #'ignore #'ignore #'ignore))
    (should (cl-find-if (lambda (line)
                          (string-match-p "\\`elisp\\.verbs\\.finish-children-chosen ws=ws-one key=c choice=:deparent children=l, b, a\\'" line))
                        logged))))

(ert-deftest zettel-workspace-verbs-finish-with-open-children-cancelled-leaves-the-tab ()
  "A finish refused for open children, with x pressed, tears nothing down and says
so."
  (zettel-workspace-test-verbs--with
      `((:finish . (:response (:arm :error :value (:cause (:arm :has-open-children
                                                          :value ,zettel-workspace-test-verbs--family-fields))))))
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?x)))
      (zettel-workspace-verb-finish "ws-one" :delivered)
      (should-not zettel-workspace-test-verbs--torn-down)
      (should (zettel-workspace-test-verbs--messaged-p "finish of parent cancelled")))))

(ert-deftest zettel-workspace-verbs-finish-deparenting-asks-the-daemon-to-de-parent ()
  "A de-parenting finish sends `deparent-children' with its outcome."
  (zettel-workspace-test-verbs--with
      '((:finish . (:response (:arm :success :value (:outcome (:arm :finished :value nil))))))
    (zettel-workspace-verb-finish "ws-one" :abandoned :deparent)
    (should (equal (plist-get (zettel-workspace-test-verbs--request :finish) :outcome)
                   '(:arm :abandoned :value (:stand nil :deparent-children t))))))

;;;; ---- Creations from a learn chat carry its context ----

(defun zettel-workspace-test-verbs--in-thread (name body)
  "Run BODY as if the current workspace were the learn chat thread NAME."
  (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "chat/t1"))
            ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "chat/t1")))
            ((symbol-function 'zettel-workspace-roster-threads)
             (lambda (&optional _) (list (list :name name :thread '(:id "t1")))))
            ((symbol-function 'zettel-workspace-roster-thread-workspace-name)
             (lambda (_row) "chat/t1")))
    (funcall body)))

(defun zettel-workspace-test-verbs--said-text (said)
  "Return the text of the one text block of the `UserSaid\=' plist SAID."
  (plist-get (plist-get (car (plist-get (plist-get said :content) :blocks)) :value) :text))

(ert-deftest zettel-workspace-verbs-learn-chat-preamble-names-the-chat ()
  "From a thread the preamble says the context is learn chats and names it."
  (zettel-workspace-test-verbs--in-thread
   "Why is sorting slow"
   (lambda ()
     (let ((preamble (zettel-workspace-verbs--learn-chat-preamble)))
       (should (string-match-p "learn chats" preamble))
       (should (string-match-p "\"Why is sorting slow\"" preamble))))))

(ert-deftest zettel-workspace-verbs-learn-chat-preamble-is-nil-outside-a-thread ()
  "From an ordinary workspace there is no preamble."
  (cl-letf (((symbol-function 'zettel-workspace--ws-current-name) (lambda () "one"))
            ((symbol-function 'zettel-workspace-roster-selection) (lambda () (list :arm :settled :ws "one")))
            ((symbol-function 'zettel-workspace-roster-threads) (lambda (&optional _) nil)))
    (should-not (zettel-workspace-verbs--learn-chat-preamble))
    (should (equal (zettel-workspace-verbs--with-learn-chat-preamble "x") "x"))))

(ert-deftest zettel-workspace-verbs-learn-chat-preamble-leaves-a-blank-prompt-blank ()
  "A blank prompt gets no preamble, so it still sends none."
  (zettel-workspace-test-verbs--in-thread
   "chat"
   (lambda ()
     (should (equal (zettel-workspace-verbs--with-learn-chat-preamble "  ") "  ")))))

(ert-deftest zettel-workspace-verbs-oneshot-from-a-thread-opens-with-the-preamble ()
  "`SPC TAB o\=' from a learn chat sends the preamble before the commission."
  (let (prompts)
   (zettel-workspace-test-verbs--with nil
    (zettel-workspace-test-verbs--with-oneshot-reads prompts
      (zettel-workspace-test-verbs--in-thread
       "My chat"
       (lambda ()
         (zettel-workspace-create-oneshot nil)
         (let ((sent (plist-get (zettel-workspace-test-verbs--request :create) :form)))
           (should (string-match-p "\\`Context: \\(?:.\\|\n\\)*\"My chat\"\\(?:.\\|\n\\)*fix its feed\\'"
                                   (zettel-workspace-test-verbs--said-text (plist-get (plist-get sent :value) :prompt)))))))))))

(ert-deftest zettel-workspace-verbs-workspace-from-a-thread-opens-with-the-preamble ()
  "`SPC TAB n\=' from a learn chat sends the preamble before the initial prompt."
  (zettel-workspace-test-verbs--with-standard-creates
    (zettel-workspace-test-verbs--in-thread
     "My chat"
     (lambda ()
       (zettel-workspace-create-workspace)
       (should (string-match-p "\\`Context: \\(?:.\\|\n\\)*\"My chat\"\\(?:.\\|\n\\)*do a thing\\'"
                               (zettel-workspace-test-verbs--said-text
                                (plist-get (zettel-workspace-test-verbs--create-form-value)
                                           :initial-prompt))))))))

;;;; ---- Several workspaces are named through one join ----

(ert-deftest zettel-workspace-verbs-ref-labels-joins-each-label-in-order ()
  "Each ref is named by its directory's last part, else its id, comma-separated in
order."
  (should (equal (zettel-workspace-verbs--ref-labels '((:id "a" :dir "/w/alpha") (:id "b") (:id "c" :dir "/w/gamma/")))
                 "alpha, b, gamma")))

(ert-deftest zettel-workspace-verbs-ref-labels-of-none-is-empty ()
  "No refs name nothing."
  (should (equal (zettel-workspace-verbs--ref-labels nil) "")))
