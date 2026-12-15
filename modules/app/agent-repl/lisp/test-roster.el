;;; test-roster.el --- ERT tests for agent-repl roster.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   AGENT_REPL_FORBID_VENDOR_CALLS=1 emacs -batch -Q -l ert \
;;     -l lisp/test-roster.el -f ert-run-tests-batch-and-exit
;;
;; Fixtures are DECODED roster plists built through the same constructors
;; wire-roster.el produces, so a change to the decoded shape breaks these
;; tests rather than letting them pass against a shape nothing emits.
;;
;; W2-A owns host.el and daemon-link.el; every name from them is stubbed
;; here with `cl-letf', which is also how these tests observe what roster.el
;; asks of them.

;;; Code:

(load (expand-file-name "test-helpers.el" (file-name-directory
                                            (or load-file-name buffer-file-name)))
      nil t)

;;;; ---- Fixture builders ----

(defun agent-repl-test-roster--row (id name status &rest overrides)
  "Return a decoded `RosterRow' plist for ID, NAME and STATUS.
OVERRIDES is a plist merged over the defaults: `:finished', `:children' (the
row's family, recorded through `agent-repl-test--with-family'),
`:attention', `:priority', `:viewed', `:idle-async-unread' (a turn-end
arm keyword), `:detached-live', `:one-shot'
\(non-nil for a one-shot), `:current', `:dir', `:availability' (an arm keyword,
default `:available'), `:repository' (the repository's name, default none)."
  (let ((dir (or (plist-get overrides :dir) (concat "/w/" id))))
    (agent-repl-test--with-family
     (append
      (list :workspace (list :workspace (list :id id :dir dir))
          :attention (plist-get overrides :attention)
          :priority (plist-get overrides :priority)
          :viewed (plist-get overrides :viewed)
          :idle-async-unread (plist-get overrides :idle-async-unread)
          :detached-live (plist-get overrides :detached-live)
          :one-shot (and (plist-get overrides :one-shot) t)
          :availability (list :arm (or (plist-get overrides :availability) :available)
                              :value nil)
          :name (list :text name)
          :repository (when-let* ((repository (plist-get overrides :repository)))
                        (list :name repository))
          :status (list :arm status :value nil)
          :current (list :current (or (plist-get overrides :current) :false))
          :when (list :arm nil :value nil)
          :detail (list :branch nil :parent-branch nil :summary nil)
          :finished (list :finished (if (plist-member overrides :finished)
                                    (plist-get overrides :finished)
                                  :false)))
      ;; THE VISIBILITY is the daemon's; the fixtures stamp it as the
      ;; daemon would (`agent-repl-test--stamp-visibility') unless
      ;; `:visibility' is given, when it is taken as given.
      (when (plist-member overrides :visibility)
        (list :visibility (plist-get overrides :visibility))))
     (plist-get overrides :children))))

(defun agent-repl-test-roster--space (label rows &optional collapsed)
  "Return repository LABEL's decoded space, its lead's open row carrying ROWS.
The lead is the repository's main workspace, `lead-LABEL', untabbed as the
daemon answers today; ROWS are its members, in drawn order.  COLLAPSED
non-nil makes the daemon hold the repository's space folded."
  (agent-repl-test--repository-space
   (agent-repl-test-roster--row (concat "lead-" label) (concat "lead-" label) :ready)
   label
   (list :id (concat "repo-" label) :dir (concat "/r/" label))
   (agent-repl-test--open-rows rows)
   collapsed))

(defun agent-repl-test-roster--merged-group (label rows)
  "Return a decoded `RosterMergedRepoGroup' for repository LABEL summarizing ROWS.
A group carries its SUMMARY, never its rows: a merged workspace is in no
stream, so ROWS are only counted."
  (list :key (list :repository (list :id (concat "r-" label) :dir (concat "/r/" label)))
        :header (list :label (list :text label))
        :summary (list :count (list :merges (length rows))
                       :latest (list :merged-at-ms 1)
                       :recent nil)))

(cl-defun agent-repl-test-roster--roster (&key spaces backlog merged finished current threads)
  "Return an assembled roster view from SPACES, BACKLOG, MERGED and CURRENT.
The shape `agent-repl-roster-view' holds: the workspaces stream\='s keys
with `:finished' and `:recently-merged' beside them.  SPACES\=' open rows get
their tabs numbered as the daemon numbers them
\(`agent-repl-test--number-tabs').  BACKLOG is the backlog's rows;
the section itself is always there, expanded, as the daemon always sends
it.  MERGED are merged workspaces\=' rows, which no stream carries: the
Recently Merged summary only counts them, in one group.  FINISHED is the
finished stream's rows.  THREADS are the thread section's rows, each
`(ID . NAME)', the one last interacted with first."
  (list :repository (list :spaces (agent-repl-test--number-tabs spaces))
        :backlog (list :header (list :label (list :text "Backlog"))
                      :backlog-rows (agent-repl-test--backlog-rows backlog)
                      :fold (list :arm :expanded :value nil))
        :finished (agent-repl-test--finished-rows finished)
        :recently-merged (list :header (list :label (list :text "Recently Merged")
                                             :count (list :workspaces (length merged)))
                               :groups (and merged
                                            (list (agent-repl-test-roster--merged-group
                                                   "alpha" merged)))
                               :merged-revision (list :revision 1))
        :current (and current (list :workspace (list :id current :dir (concat "/w/" current))))
        :threads (list :new-thread "New thread"
                       :rows (mapcar (lambda (thread)
                                       (list :thread (list :id (car thread)
                                                           :dir (concat "/zettel/threads/" (cdr thread)))
                                             :name (cdr thread)
                                             :standing (list :arm :open :value nil)
                                             ;; A THREAD IS VISIBLE only while it is
                                             ;; the selection, as the daemon stamps it.
                                             :visibility (if (equal (car thread) current)
                                                             :selected
                                                           :not-visible)))
                                     threads))))

;;;; ---- Harness ----

(defvar agent-repl-test-roster--subscribed nil
  "Workspaces host.el was asked to subscribe, newest last.")

(defvar agent-repl-test-roster--unsubscribed nil
  "Workspaces host.el was asked to unsubscribe, newest last.")

(defvar agent-repl-test-roster--switched nil
  "Workspaces the roster asked the editor to switch to, newest last.")

(defvar agent-repl-test-roster--created nil
  "Perspectives the roster asked workspace.el to create, newest last.")

(defvar agent-repl-test-roster--killed nil
  "Perspectives the roster asked workspace.el to kill, newest last.")

(defvar agent-repl-test-roster--current-name nil
  "What `agent-repl--ws-current-name' answers during a test.")

(defvar agent-repl-test-roster--landed nil
  "Workspaces whose input window the roster asked to land in, newest first.")

(defvar agent-repl-test-roster--following-at-switch :unset
  "`agent-repl-roster-following' as the stubbed switch saw it.")

(defmacro agent-repl-test-roster--with-editor (&rest body)
  "Run BODY with the editor and host boundaries stubbed and recorded.
persp-mode is absent in batch, so workspace creation is reduced to the
registry write the roster actually depends on; every W2-A name is a stub
whose calls are the observation."
  (declare (indent 0))
  `(agent-repl-test--with-clean-state
     (let ((agent-repl-test-roster--subscribed nil)
           (agent-repl-test-roster--unsubscribed nil)
           (agent-repl-test-roster--switched nil)
           (agent-repl-test-roster--created nil)
           (agent-repl-test-roster--killed nil)
           (agent-repl-test-roster--current-name nil)
           (agent-repl-roster-view nil)
           (agent-repl-roster--streams nil)
           (agent-repl-roster--tab-order nil)
           (agent-repl-roster--hidden-tabs nil)
           (agent-repl-roster--placed nil)
           (agent-repl-roster--view-address nil)
           (agent-repl-roster--stream-addresses (make-hash-table :test 'eq :weakness 'key))
           (agent-repl-roster--rows-by-id (make-hash-table :test 'equal))
           (agent-repl-roster--status-by-id (make-hash-table :test 'equal))
           (agent-repl-roster--viewed-by-id (make-hash-table :test 'equal))
           (agent-repl-roster--entries-by-id (make-hash-table :test 'equal))
           (agent-repl-roster--open-index nil)
           (agent-repl-roster-viewed-cleared-functions nil)
           (agent-repl-roster-finish-functions nil)
           (agent-repl-roster-status-change-functions nil)
           (agent-repl-roster-update-functions nil)
           (agent-repl-roster-bringup-functions nil)
           (agent-repl-roster--bringup-carry nil)
           (agent-repl-roster--held-id nil)
           (agent-repl-host-last-selected-id nil)
           (agent-repl-host-reselect-pending nil)
           (agent-repl-host--select-in-flight nil)
           ;; A request seeded directly was made on the standing stream, as
           ;; one sent through `agent-repl-host-select-ref' is.
           (agent-repl-host--pending-stream 'agent-repl-test-roster--standing-stream)
           (agent-repl-host--select-queued nil)
           (agent-repl-host--confirming nil)
           (agent-repl-host-last-request nil)
           (agent-repl-roster--judged-current nil)
           (agent-repl-roster--unshowable nil)
           (agent-repl-roster--pushed-at nil)
           (agent-repl-test-roster--landed nil)
           (agent-repl-test-roster--following-at-switch :unset)
           ;; A STANDING ROSTER STREAM, the ordinary state: a view is only
           ;; followed while the stream that served it stands.
           (agent-repl-roster--stream 'agent-repl-test-roster--standing-stream)
           ;; A view seeded directly is the standing stream's, as one pushed is.
           (agent-repl-roster--view-stream 'agent-repl-test-roster--standing-stream))
       (cl-letf (((symbol-function 'agent-repl--ws-create)
                  (lambda (ws &optional dir)
                    (push ws agent-repl-test-roster--created)
                    (agent-repl--ws-put ws :project-dir (or dir "/w/x"))
                    ws))
                 ((symbol-function 'agent-repl--ws-persp-kill)
                  (lambda (ws) (push ws agent-repl-test-roster--killed) t))
                 ((symbol-function 'agent-repl--ws-persp-exists-p)
                  (lambda (_ws) t))
                 ((symbol-function 'agent-repl--ws-rename-persp)
                  (lambda (_old _new) t))
                 ((symbol-function 'agent-repl--ws-switch)
                  (lambda (ws &rest _)
                    (setq agent-repl-test-roster--following-at-switch
                          agent-repl-roster-following)
                    (push ws agent-repl-test-roster--switched) ws))
                 ((symbol-function 'agent-repl--maybe-autoselect-input)
                  (lambda (ws) (push ws agent-repl-test-roster--landed)))
                 ((symbol-function 'agent-repl--ws-current-name)
                  (lambda () agent-repl-test-roster--current-name))
                 ((symbol-function 'agent-repl--ws-log-routable-p)
                  (lambda (ws)
                    (and (stringp ws) (not (member ws '("main" "none"))))))
                 ((symbol-function 'agent-repl--workspace-log-identity)
                  (lambda (ws)
                    (list :project-dir (format "/tmp/agent-repl-test/%s" ws)
                          :workspace-id (format "id-%s" ws))))
                 ((symbol-function 'agent-repl-host-subscribe)
                  (lambda (_conn ws _ref) (push ws agent-repl-test-roster--subscribed) ws))
                 ((symbol-function 'agent-repl-host-unsubscribe)
                  (lambda (ws) (push ws agent-repl-test-roster--unsubscribed) ws))
                 ((symbol-function 'agent-repl-link-primary)
                  (lambda () 'fake-conn)))
         ;; A tab's arrival opens its composer, and a rename renames it, so
         ;; a buffer left live names a LATER test's rename target taken.
         (let ((agent-repl-test-roster--buffers-before (buffer-list)))
           (unwind-protect
               (progn ,@body)
             (let ((kill-buffer-query-functions nil))
               (dolist (buf (buffer-list))
                 (unless (memq buf agent-repl-test-roster--buffers-before)
                   (kill-buffer buf))))))))))

(defun agent-repl-test-roster--tabs ()
  "Return the live roster-owned workspace names, in tab order."
  (agent-repl-roster-tab-order))

(ert-deftest agent-repl-test-roster-row-name-prefix-reads-the-names-prefix ()
  "The accessor answers the decoded prefix the row's name wears."
  (should (equal (agent-repl-roster-row-name-prefix '(:name (:text "a" :prefix (:priority "p1"))))
                 '(:priority "p1"))))

(ert-deftest agent-repl-test-roster-row-name-prefix-of-a-plain-name-is-nil ()
  "A name that wears no prefix answers nil, as does a row-less entry."
  (should-not (agent-repl-roster-row-name-prefix '(:name (:text "a" :prefix nil))))
  (should-not (agent-repl-roster-row-name-prefix nil)))

(ert-deftest agent-repl-test-roster-push-binds-a-request-correlation-id ()
  "One inbound roster push carries one process-global request identity."
  ;; Arrange
  (let (seen)
    (cl-letf (((symbol-function 'agent-repl--next-log-request-id)
               (lambda () "roster-1"))
              ((symbol-function 'agent-repl-roster-apply-push)
               (lambda (push &optional _stream)
                 (setq seen (list push
                                  agent-repl--log-context-workspace
                                  agent-repl--log-context-request-id)))))
      ;; Act
      (agent-repl-roster-on-push '(:arm :streams :value roster-value))
      ;; Assert
      (should (equal seen
                     (list 'roster-value agent-repl--global-log-scope
                           "roster-1"))))))

;;;; ---- The walk ----

(ert-deftest agent-repl-test-roster-walk-visits-spaces-in-order ()
  "Repositories' spaces are walked in the resolver's order; clients do not re-sort."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "beta" (list (agent-repl-test-roster--row "b" "b-row" :ready)))
                                 (agent-repl-test-roster--space
                                  "alpha" (list (agent-repl-test-roster--row "a" "a-row" :ready)))))))
    ;; Act
    (let ((ids (mapcar (lambda (e) (agent-repl-roster-row-id (plist-get e :row)))
                       (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal ids '("lead-beta" "b" "lead-alpha" "a"))))))

(defun agent-repl-test-roster--with-subsections (space &rest subsection-rows)
  "Return repository SPACE with one subsection per list of SUBSECTION-ROWS.
Each subsection is its lead's row (`sub-lead-I', named `sub I', keyed
`sub-I'), standing after the repository's own members as the lead's
children, its rows that lead's children."
  (let* ((space (copy-sequence space))
         (children (append (plist-get space :children)
                           (seq-map-indexed
                            (lambda (rows i)
                              (agent-repl-test--subsection-space
                               (agent-repl-test-roster--row (format "sub-lead-%d" i) (format "sub-lead-%d" i) :ready)
                               (format "sub %d" i) (format "sub-%d" i)
                               (agent-repl-test--open-rows rows)))
                            subsection-rows))))
    (plist-put space :children children)
    (plist-put space :children-fold (or (plist-get space :children-fold)
                                        (list :fold (list :arm :expanded :value nil))))))

(defun agent-repl-test-roster--walked-ids (roster)
  "Return the ref ids of ROSTER's walk, in order."
  (mapcar (lambda (e) (agent-repl-roster-row-id (plist-get e :row)))
          (agent-repl-roster-walk roster)))

(ert-deftest agent-repl-test-roster-walk-visits-a-repositorys-lead-before-its-members ()
  "A repository's lead is walked first, then its members, each before its own family."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                "alpha" (list (agent-repl-test-roster--row
                                               "p" "p" :ready
                                               :children (list (agent-repl-test-roster--row "c" "c" :ready)))
                                              (agent-repl-test-roster--row "q" "q" :ready)))))))
    ;; Act / Assert
    (should (equal (agent-repl-test-roster--walked-ids roster) '("lead-alpha" "p" "c" "q")))))

(ert-deftest agent-repl-test-roster-walk-visits-a-subsection-lead-before-its-rows ()
  "A subsection is its lead's row, walked after the repository's own members, before its rows."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--with-subsections
                                (agent-repl-test-roster--space
                                 "alpha" (list (agent-repl-test-roster--row "a" "a-row" :ready)))
                                (list (agent-repl-test-roster--row "s" "s-row" :ready)))
                               (agent-repl-test-roster--space
                                "beta" (list (agent-repl-test-roster--row "b" "b-row" :ready)))))))
    ;; Act / Assert
    (should (equal (agent-repl-test-roster--walked-ids roster)
                   '("lead-alpha" "a" "sub-lead-0" "s" "lead-beta" "b")))))

(ert-deftest agent-repl-test-roster-walk-visits-a-block-after-the-own-children-in-a-space ()
  "A member's repository block is walked after its own children, inside its space."
  ;; Arrange
  (let* ((open (lambda (id) (agent-repl-test--open-row (agent-repl-test-roster--row id id :ready))))
         (member (append (agent-repl-test--open-row
                          (agent-repl-test-roster--row
                           "p" "p" :ready :children (list (agent-repl-test-roster--row "o" "o" :ready))))
                         (list :repository-blocks (list (list :rows (list (funcall open "x")))))))
         (space (agent-repl-test--repository-space
                 (agent-repl-test-roster--row "lead-alpha" "lead-alpha" :ready)
                 "alpha" (list :id "repo-alpha" :dir "/r/alpha") (list member)))
         (roster (agent-repl-test-roster--roster :spaces (list space))))
    ;; Act / Assert
    (should (equal (agent-repl-test-roster--walked-ids roster) '("lead-alpha" "p" "o" "x")))))

(ert-deftest agent-repl-test-roster-walk-labels-every-row-with-its-repositorys-space-name ()
  "Every row of a repository's tree carries the repository's space name as its label."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--with-subsections
                                (agent-repl-test-roster--space
                                 "alpha" (list (agent-repl-test-roster--row "a" "a" :ready)))
                                (list (agent-repl-test-roster--row "s" "s" :ready)))))))
    ;; Act / Assert
    (should (equal (delete-dups (mapcar (lambda (e) (plist-get e :label))
                                        (seq-filter (lambda (e) (eq (plist-get e :section) :repository))
                                                    (agent-repl-roster-walk roster))))
                   '("alpha")))))

(ert-deftest agent-repl-test-roster-walk-marks-an-untabbed-header-untabbed-never-collapsed ()
  "A space's header whose lead takes no tab is walked untabbed, and is no folded tab."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                "alpha" (list (agent-repl-test-roster--row "a" "a" :ready)))))))
    ;; Act
    (let ((lead (car (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal (list (agent-repl-roster-row-id (plist-get lead :row))
                           (plist-get lead :collapsed) (plist-get lead :untabbed))
                     '("lead-alpha" nil t))))))

(ert-deftest agent-repl-test-roster-walk-keeps-a-numbered-header-on-the-bar ()
  "A space's header whose lead takes a tab is a tab exactly as any row is."
  ;; Arrange
  (let* ((space (agent-repl-test-roster--space
                 "alpha" (list (agent-repl-test-roster--row "a" "a" :ready))))
         (roster (progn
                   (plist-put space :tab (list :tab (list :arm :folded :value nil)))
                   (agent-repl-test-roster--roster :spaces (list space)))))
    ;; Act
    (let ((walked (mapcar (lambda (e) (list (agent-repl-roster-row-id (plist-get e :row))
                                            (agent-repl-roster-tab-number (plist-get e :tab))
                                            (plist-get e :collapsed)))
                          (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal walked '(("lead-alpha" 1 nil) ("a" 2 nil)))))))

(ert-deftest agent-repl-test-roster-tab-number-of-an-untabbed-tab-is-nil ()
  "An untabbed tab is drawn at no number."
  ;; Act / Assert
  (should (null (agent-repl-roster-tab-number (list :tab (list :arm :untabbed :value nil))))))

(ert-deftest agent-repl-test-roster-untabbed-headers-take-no-number-from-the-misnumbered-check ()
  "Untabbed headers between numbered rows leave the numbering whole."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--with-subsections
                                (agent-repl-test-roster--space
                                 "alpha" (list (agent-repl-test-roster--row "a" "a" :ready)))
                                (list (agent-repl-test-roster--row "s" "s" :ready)))
                               (agent-repl-test-roster--space
                                "beta" (list (agent-repl-test-roster--row "b" "b" :ready)))))))
    ;; Act / Assert
    (should (null (agent-repl-roster--misnumbered (agent-repl-roster-walk roster))))))

(ert-deftest agent-repl-test-roster-desired-tabs-leave-an-unselected-untabbed-header-out ()
  "A header whose lead takes no tab and is not the selection gets no tab."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                "alpha" (list (agent-repl-test-roster--row "a" "a" :ready)))))))
    ;; Act / Assert
    (should (equal (mapcar (lambda (tab) (plist-get tab :id)) (agent-repl-roster-desired-tabs roster))
                   '("a")))))

(ert-deftest agent-repl-test-roster-desired-tabs-hold-a-selected-untabbed-header-off-the-bar ()
  "A selected header whose lead takes no tab is held untabbed, never collapsed, never numbered."
  ;; Arrange
  (let* ((space (agent-repl-test--repository-space
                 (agent-repl-test-roster--row "lead-alpha" "lead-alpha" :ready :current t)
                 "alpha" (list :id "repo-alpha" :dir "/r/alpha")
                 (agent-repl-test--open-rows (list (agent-repl-test-roster--row "a" "a" :ready)))))
         (roster (agent-repl-test-roster--roster :spaces (list space))))
    ;; Act
    (let ((tabs (mapcar (lambda (tab) (list (plist-get tab :id) (plist-get tab :number)
                                            (plist-get tab :collapsed) (plist-get tab :untabbed)))
                        (agent-repl-roster-desired-tabs roster))))
      ;; Assert
      (should (equal tabs '(("lead-alpha" nil nil t) ("a" 1 nil nil)))))))

(ert-deftest agent-repl-test-roster-open-entries-reach-an-untabbed-header ()
  "The recency walk's open entries hold an untabbed header, though it is no tab."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                "alpha" (list (agent-repl-test-roster--row "a" "a" :ready)))))))
    ;; Act / Assert
    (should (equal (mapcar (lambda (entry) (plist-get (plist-get entry :ref) :id))
                           (agent-repl-roster-open-entries roster))
                   '("lead-alpha" "a")))))

(ert-deftest agent-repl-test-roster-flatten-answers-each-row-before-its-family ()
  "Flattening list rows answers the shared rows, each before its children."
  ;; Arrange
  (let ((rows (agent-repl-test--open-rows
               (list (agent-repl-test-roster--row
                      "p" "p" :ready
                      :children (list (agent-repl-test-roster--row "c" "c" :ready)))
                     (agent-repl-test-roster--row "q" "q" :ready)))))
    ;; Act
    (let ((ids (mapcar #'agent-repl-roster-row-id (agent-repl-roster-flatten rows))))
      ;; Assert
      (should (equal ids '("p" "c" "q"))))))

(ert-deftest agent-repl-test-roster-flatten-answers-a-blocks-rows-after-the-own-children ()
  "Flattening walks a row's own children, then each repository block's rows."
  ;; Arrange
  (let* ((own (agent-repl-test-roster--row "o" "o" :ready))
         (open (lambda (id) (agent-repl-test--open-row (agent-repl-test-roster--row id id :ready))))
         (parent (append (agent-repl-test--open-row
                          (agent-repl-test-roster--row "p" "p" :ready :children (list own)))
                         (list :repository-blocks
                               (list (list :rows (list (funcall open "x")))
                                     (list :rows (list (funcall open "y")))))))
         (rows (list parent)))
    ;; Act
    (let ((ids (mapcar #'agent-repl-roster-row-id (agent-repl-roster-flatten rows))))
      ;; Assert
      (should (equal ids '("p" "o" "x" "y"))))))

(ert-deftest agent-repl-test-roster-fixture-numbers-a-blocks-rows-through-the-one-kin-walk ()
  "The fixture's tab numbering visits a block's rows, after the own children."
  ;; Arrange
  (let* ((open (lambda (id) (agent-repl-test--open-row (agent-repl-test-roster--row id id :ready))))
         (parent (append (funcall open "p")
                         (list :repository-blocks (list (list :rows (list (funcall open "x")))))))
         (space (agent-repl-test--repository-space
                 (agent-repl-test-roster--row "lead" "lead" :ready)
                 "alpha" (list :id "repo-alpha" :dir "/r/alpha") (list parent))))
    ;; Act
    (agent-repl-test--number-tabs (list space))
    ;; Assert
    (should (equal (mapcar (lambda (row) (plist-get (plist-get (plist-get row :tab) :tab) :value))
                           (list parent (car (plist-get (car (plist-get parent :repository-blocks)) :rows))))
                   '((:number 1) (:number 2))))))

(ert-deftest agent-repl-test-roster-row-kin-of-a-row-with-no-block-is-its-children ()
  "A row with no repository block's kin is exactly its children."
  ;; Arrange
  (let ((row (list :children (list 'a 'b))))
    ;; Act / Assert
    (should (equal (agent-repl-roster-row-kin row) '(a b)))))

(ert-deftest agent-repl-test-roster-spaces-answer-the-repositories-leads-in-order ()
  "The roster's spaces are the repositories' leads, in the resolver's order."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space "beta" nil)
                               (agent-repl-test-roster--space "alpha" nil)))))
    ;; Act / Assert
    (should (equal (mapcar #'agent-repl-roster-space-name (agent-repl-roster-spaces roster))
                   '("beta" "alpha")))))

(ert-deftest agent-repl-test-roster-space-name-of-an-ordinary-row-is-nil ()
  "A row that leads no space has no space name."
  ;; Act / Assert
  (should (null (agent-repl-roster-space-name
                 (agent-repl-test--open-row (agent-repl-test-roster--row "a" "a" :ready))))))

(ert-deftest agent-repl-test-roster-space-repository-reads-the-spaces-key ()
  "A repository's identity is its space's key."
  ;; Arrange
  (let ((lead (agent-repl-test-roster--space "alpha" nil)))
    ;; Act / Assert
    (should (equal (agent-repl-roster-space-repository lead) '(:id "repo-alpha" :dir "/r/alpha")))))

(ert-deftest agent-repl-test-roster-space-repository-of-a-subsection-lead-signals ()
  "A subsection's lead names no repository: an invariant violation, signalled."
  ;; Arrange
  (let ((lead (agent-repl-test--subsection-space
               (agent-repl-test-roster--row "s" "s" :ready) "sub" "sub-1" nil)))
    (cl-letf (((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act / Assert
      (should-error (agent-repl-roster-space-repository lead)))))

(ert-deftest agent-repl-test-roster-space-repository-of-a-subsection-lead-is-logged ()
  "The violation is recorded at ERROR, naming the row and its kind."
  ;; Arrange
  (let ((lead (agent-repl-test--subsection-space
               (agent-repl-test-roster--row "s" "s" :ready) "sub" "sub-1" nil))
        errors)
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      ;; Act
      (ignore-errors (agent-repl-roster-space-repository lead))
      ;; Assert
      (should (member "elisp.roster.space-not-a-repository: id=s kind=:subsection" errors)))))

(ert-deftest agent-repl-test-roster-repository-of-finds-a-workspace-in-a-subsection ()
  "A workspace in a subsection belongs to its repository's space."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--with-subsections
                                (agent-repl-test-roster--space "alpha" nil)
                                (list (agent-repl-test-roster--row "s" "s-row" :ready)))))))
    ;; Act / Assert
    (should (equal (plist-get (agent-repl-roster-repository-of "s" roster) :id)
                   "repo-alpha"))))

(ert-deftest agent-repl-test-roster-repository-of-finds-the-repositorys-own-lead ()
  "A repository's lead belongs to its own repository."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space "alpha" nil)))))
    ;; Act / Assert
    (should (equal (agent-repl-roster-repository-of "lead-alpha" roster)
                   '(:id "repo-alpha" :dir "/r/alpha")))))

(ert-deftest agent-repl-test-roster-repository-of-answers-the-spaces-key ()
  "A workspace's repository is ITS SPACE'S OWN key, the imported join token."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                "alpha" (list (agent-repl-test-roster--row
                                               "a" "a-row" :ready)))
                               (agent-repl-test-roster--space
                                "beta" (list (agent-repl-test-roster--row
                                              "b" "b-row" :ready)))))))
    ;; Act / Assert
    (should (equal (agent-repl-roster-repository-of "b" roster)
                   '(:id "repo-beta" :dir "/r/beta")))))

(ert-deftest agent-repl-test-roster-repository-of-finds-a-child-row ()
  "A nested row belongs to its space too - the walk is depth-first."
  ;; Arrange
  (let* ((child (agent-repl-test-roster--row "kid" "kid" :ready))
         (parent (agent-repl-test-roster--row "par" "par" :ready :children (list child)))
         (roster (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                 "alpha" (list parent))))))
    ;; Act / Assert
    (should (equal (agent-repl-roster-repository-of "kid" roster)
                   '(:id "repo-alpha" :dir "/r/alpha")))))

(ert-deftest agent-repl-test-roster-repository-of-is-nil-for-an-unknown-id ()
  "No section holds the id: nil, so the caller refuses rather than guessing."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "alpha" (list (agent-repl-test-roster--row
                                                 "a" "a-row" :ready)))))))
    ;; Act / Assert
    (should-not (agent-repl-roster-repository-of "nope" roster))))

(ert-deftest agent-repl-test-roster-repository-of-ignores-the-merged-section ()
  "A merged workspace is in no stream, only counted, so it answers nothing."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :merged (list (agent-repl-test-roster--row "m" "m-row" :ready)))))
    ;; Act / Assert
    (should-not (agent-repl-roster-repository-of "m" roster))))

;;; --- The current workspace's departure landing

(defmacro agent-repl-test-roster--with-departure (current landing live &rest body)
  "Run BODY with the roster selecting CURRENT, naming LANDING its departure landing.
CURRENT and LANDING are ref ids (LANDING nil for none); LIVE is an alist of
each ref id that has a live tab here to its name."
  (declare (indent 3))
  `(let ((agent-repl-roster-view
          (list :current (list :workspace (list :id ,current :dir "/w/current")
                               :departure-landing (and ,landing (list :id ,landing :dir "/w/landing"))))))
     (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id)
                (lambda (id) (cdr (assoc id ,live)))))
       (agent-repl-test-roster--with-refs '(("gone" . (:id "gone-id")) ("other" . (:id "other-id")))
         ,@body))))

(ert-deftest agent-repl-test-roster-departure-landing-names-the-landings-tab ()
  "The selected workspace's departure landing answers the landing's tab name."
  ;; Arrange
  (agent-repl-test-roster--with-departure "gone-id" "parent-id" '(("parent-id" . "parent"))
    ;; Act / Assert
    (should (equal (agent-repl-roster-departure-landing "gone") "parent"))))

(ert-deftest agent-repl-test-roster-departure-landing-is-nil-for-a-workspace-not-selected ()
  "The roster states the landing for its selection only, so another workspace has none."
  ;; Arrange
  (agent-repl-test-roster--with-departure "gone-id" "parent-id" '(("parent-id" . "parent"))
    ;; Act / Assert
    (should-not (agent-repl-roster-departure-landing "other"))))

(ert-deftest agent-repl-test-roster-departure-landing-is-nil-when-the-roster-names-none ()
  "A roster naming no landing (no other tab drawn) answers nil."
  ;; Arrange
  (agent-repl-test-roster--with-departure "gone-id" nil '(("parent-id" . "parent"))
    ;; Act / Assert
    (should-not (agent-repl-roster-departure-landing "gone"))))

(ert-deftest agent-repl-test-roster-departure-landing-is-nil-when-the-landing-has-no-tab ()
  "A landing with no live tab here answers nil."
  ;; Arrange
  (agent-repl-test-roster--with-departure "gone-id" "parent-id" nil
    ;; Act / Assert
    (should-not (agent-repl-roster-departure-landing "gone"))))

;;; --- A workspace's repository, by its name

(defmacro agent-repl-test-roster--with-refs (refs &rest body)
  "Run BODY with `agent-repl--ws-get' answering REFS, an alist of name to ref."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-repl--ws-get)
              (lambda (ws key) (and (eq key :ref) (cdr (assoc ws ,refs))))))
     ,@body))

(ert-deftest agent-repl-test-roster-ws-repository-answers-the-section-key ()
  "A workspace's repository is the key of the section holding its ref's id."
  ;; Arrange
  (let ((agent-repl-roster-view
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "beta" (list (agent-repl-test-roster--row "b" "b-row" :ready)))))))
    (agent-repl-test-roster--with-refs '(("b-ws" . (:id "b")))
      ;; Act / Assert
      (should (equal (agent-repl-roster-ws-repository "b-ws")
                     '(:id "repo-beta" :dir "/r/beta"))))))

(ert-deftest agent-repl-test-roster-ws-repository-is-nil-off-the-roster ()
  "A workspace whose id no section holds has no repository yet."
  ;; Arrange
  (let ((agent-repl-roster-view (agent-repl-test-roster--roster :spaces nil)))
    (agent-repl-test-roster--with-refs '(("x" . (:id "x")))
      ;; Act / Assert
      (should-not (agent-repl-roster-ws-repository "x")))))

(ert-deftest agent-repl-test-roster-ws-repository-is-nil-without-a-ref ()
  "A persp-mode placeholder carries no ref, so it names no repository."
  (agent-repl-test-roster--with-refs nil
    (should-not (agent-repl-roster-ws-repository "main"))))

(ert-deftest agent-repl-test-roster-ws-repository-is-nil-for-no-workspace ()
  "No perspective at all names no repository, and never reads a ref."
  (cl-letf (((symbol-function 'agent-repl--ws-get)
             (lambda (&rest _) (error "nil names no workspace to read"))))
    (should-not (agent-repl-roster-ws-repository nil))))

(ert-deftest agent-repl-test-roster-walk-visits-children-depth-first ()
  "A row precedes its children, which is the contract's render order."
  ;; Arrange
  (let* ((child (agent-repl-test-roster--row "kid" "kid" :ready))
         (parent (agent-repl-test-roster--row "par" "par" :ready :children (list child)))
         (sibling (agent-repl-test-roster--row "sib" "sib" :ready))
         (roster (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list parent sibling))))))
    ;; Act
    (let ((ids (mapcar (lambda (e) (agent-repl-roster-row-id (plist-get e :row)))
                       (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal ids '("lead-repo" "par" "kid" "sib"))))))

(ert-deftest agent-repl-test-roster-walk-holds-no-merged-row ()
  "A merged workspace is in no stream: the walk holds the open rows alone."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "a" :ready))))
                 :merged (list (agent-repl-test-roster--row "m" "m" :merged)))))
    ;; Act
    (let ((ids (mapcar (lambda (e) (agent-repl-roster-row-id (plist-get e :row)))
                       (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal ids '("lead-repo" "a"))))))

(ert-deftest agent-repl-test-roster-walk-puts-the-closed-stream-last ()
  "The closed stream's rows come after every repository's space."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "a" :ready))))
                 :finished (list (agent-repl-test-roster--row "x" "x" :ready :finished t)))))
    ;; Act
    (let ((ids (mapcar (lambda (e) (agent-repl-roster-row-id (plist-get e :row)))
                       (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal ids '("lead-repo" "a" "x"))))))

(ert-deftest agent-repl-test-roster-walk-names-each-rows-section ()
  "Every walked entry names the section its row sits in, children included."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "alpha"
                                  (list (agent-repl-test-roster--row
                                         "p" "p" :ready
                                         :children (list (agent-repl-test-roster--row "c" "c" :ready))))))
                 :backlog (list (agent-repl-test-roster--row "h" "h" :ready))
                 :finished (list (agent-repl-test-roster--row "x" "x" :ready :finished t)))))
    ;; Act
    (let ((sections (mapcar (lambda (e) (cons (agent-repl-roster-row-id (plist-get e :row))
                                              (plist-get e :section)))
                            (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal sections '(("lead-alpha" . :repository) ("p" . :repository) ("c" . :repository)
                                ("h" . :backlog) ("x" . :finished)))))))

;;;; ---- Reconciliation ----

(ert-deftest agent-repl-test-roster-an-open-row-opens-a-tab ()
  "A row with closed=false gets a tab."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "fix-login" :ready)))))))
      ;; Act
      (agent-repl-roster-apply roster)
      ;; Assert
      (should (equal (agent-repl-test-roster--tabs) '("fix-login"))))))

(ert-deftest agent-repl-test-roster-a-new-tab-carries-its-project-dir ()
  "A new tab carries `:project-dir', taken from the row's ref, on its own.
`agent-repl--ws-create' seeds `:project-dir' only when persp-mode hands
back a real perspective object, so the inner stub here creates the entry
WITHOUT one -- the persp-absent reality.  `:project-dir' is the identity
key the durable log sink, history, the composer's attachment root, panels
and magit all read, and a tab born without one is a `(no repo)' stub for
the rest of its life."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (cl-letf (((symbol-function 'agent-repl--ws-create)
               (lambda (ws &optional _dir)
                 (push ws agent-repl-test-roster--created)
                 (agent-repl--ws-put ws :ws-dir-hash ws)
                 ws)))
      (let ((roster (agent-repl-test-roster--roster
                     :spaces (list (agent-repl-test-roster--space
                                      "repo" (list (agent-repl-test-roster--row
                                                    "a" "fix-login" :ready)))))))
        ;; Act
        (agent-repl-roster-apply roster)
        ;; Assert
        (should (equal (agent-repl--ws-get "fix-login" :project-dir) "/w/a"))))))

(ert-deftest agent-repl-test-roster-a-new-tab-subscribes-its-host-stream ()
  "Opening a tab opens that workspace's WatchHostWorkspace subscription."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "fix-login" :ready)))))))
      ;; Act
      (agent-repl-roster-apply roster)
      ;; Assert
      (should (equal agent-repl-test-roster--subscribed '("fix-login"))))))

(ert-deftest agent-repl-test-roster-a-closed-row-gets-no-tab ()
  "A row of the closed list has no tab: the Open section is the tab bar."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :finished (list (agent-repl-test-roster--row "a" "gone" :dead :finished t)))))
      ;; Act
      (agent-repl-roster-apply roster)
      ;; Assert
      (should (equal (agent-repl-test-roster--tabs) nil)))))

(ert-deftest agent-repl-test-roster-a-row-turning-closed-tears-its-tab-down ()
  "A tab whose row goes closed is torn down."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "fix-login" :ready))))))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :finished (list (agent-repl-test-roster--row "a" "fix-login" :ready :finished t))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) nil))))

(ert-deftest agent-repl-test-roster-a-torn-down-tab-unsubscribes-its-host-stream ()
  "Tearing a tab down cancels that workspace's host subscription."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "fix-login" :ready))))))
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil))
    ;; Assert
    (should (equal agent-repl-test-roster--unsubscribed '("fix-login")))))

(ert-deftest agent-repl-test-roster-a-failed-open-leaves-the-later-tabs-open ()
  "A row that cannot open its tab must not cost the rows behind it.
One workspace whose worktree had been deleted aborted a whole cold
start's reconcile on its first row and drew no tabs at all."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (cl-letf (((symbol-function 'agent-repl--ws-create)
               (lambda (ws &optional dir)
                 (when (equal ws "first") (error "no such directory"))
                 (agent-repl--ws-put ws :project-dir (or dir "/w/x"))
                 ws))
              ((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                      (agent-repl-test-roster--row "b" "second" :ready)
                                      (agent-repl-test-roster--row "c" "third" :ready)))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("second" "third")))))

(ert-deftest agent-repl-test-roster-a-failed-open-is-recorded-at-error ()
  "The row that failed is loud: its name, its id, and the error ride a record."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil))
      (cl-letf (((symbol-function 'agent-repl--ws-create)
                 (lambda (_ws &optional _dir) (error "no such directory")))
                ((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "first" :ready)))))))
      ;; Assert
      (should (seq-some
               (lambda (text)
                 (string-search "elisp.roster.row-reconcile-failed: ws=first id=a" text))
               logs)))))

(ert-deftest agent-repl-test-roster-a-failed-open-of-an-unroutable-row-logs-centrally ()
  "A failed row whose workspace owns no sink records against the central scope."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((scopes nil))
      (cl-letf (((symbol-function 'agent-repl--ws-create)
                 (lambda (_ws &optional _dir) (error "no such directory")))
                ((symbol-function 'agent-repl--ws-log-name) (lambda (_ws) nil))
                ((symbol-function 'agent-repl--emit-error)
                 (lambda (ws _fmt &rest _args) (push ws scopes))))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "first" :ready)))))))
      ;; Assert
      (should (equal (car (car scopes)) :agent-repl-central)))))

(ert-deftest agent-repl-test-roster-a-failed-open-still-orders-the-survivors ()
  "The tab ORDER after a failed row is the roster's walk order over the rest."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (cl-letf (((symbol-function 'agent-repl--ws-create)
               (lambda (ws &optional dir)
                 (when (equal ws "second") (error "no such directory"))
                 (agent-repl--ws-put ws :project-dir (or dir "/w/x"))
                 ws))
              ((symbol-function 'agent-repl--emit-error) #'ignore))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                      (agent-repl-test-roster--row "b" "second" :ready)
                                      (agent-repl-test-roster--row "c" "third" :ready)))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("first" "third")))))

(ert-deftest agent-repl-test-roster-a-failed-teardown-does-not-abort-the-walk ()
  "A teardown that signals outside its own guards leaves the rest to run."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (let (tombstoned)
      (cl-letf (((symbol-function 'agent-repl--ws-del)
                 (lambda (ws)
                   (when (equal ws "first") (error "registry write failed"))
                   (push ws tombstoned)
                   (agent-repl--ws-put ws :killed-at (current-time))))
                ((symbol-function 'agent-repl--emit-error) #'ignore))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil)))
      ;; Assert: the walk still reached the second row's tombstone.
      (should (member "second" tombstoned)))))

(ert-deftest agent-repl-test-roster-a-signalling-persp-kill-does-not-abort-the-walk ()
  "A persp kill that signals leaves the REST of the teardown walk to run.
The kill runs against a live frame, so it can signal on something the
roster knows nothing about; escaping here would abort the reconcile
mid-list and leave later tabs describing a roster nobody finished
reading."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--ws-persp-kill)
               (lambda (ws)
                 (push ws agent-repl-test-roster--killed)
                 (when (equal ws "first")
                   (error "Window is dedicated to `*agent-panel-input-first*'")))))
      (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil)))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) nil))))

(ert-deftest agent-repl-test-roster-a-signalling-persp-kill-is-recorded ()
  "The failed kill is loud: the workspace and the error ride the record."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "first" :ready))))))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--ws-persp-kill)
                 (lambda (_ws) (error "Window is dedicated to `*agent-panel-input-first*'")))
                ((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into logs)))
        (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil)))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "elisp.roster.tab-teardown-persp-kill-failed" text))
                        logs)))))

(ert-deftest agent-repl-test-roster-teardown-of-the-current-tab-lands-on-a-survivor ()
  "A roster teardown of the workspace the user STANDS ON lands them on a
survivor -- through the one teardown order every teardown uses, not a
second one of the roster's own.
Without it the frame kept whatever persp-mode dropped it in and the main
area came up on the fallback buffer."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (setq agent-repl-test-roster--current-name "first")
    (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
              ((symbol-function 'agent-repl--ws-all-names) (lambda () '("second")))
              ((symbol-function 'agent-repl--ws-list-names) (lambda () '("second"))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "second" :ready)))))))
    ;; Assert
    (should (equal (car agent-repl-test-roster--switched) "second"))))

(ert-deftest agent-repl-test-roster-merged-current-tab-lands-on-the-departure-landing ()
  "An IMPLICIT close -- the daemon closing a workspace after its merge lands --
of the tab the user stands on lands them on the daemon's departure landing,
not the first tab: one rule for every close (owner request, 2026-11-24)."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready)
                                    (agent-repl-test-roster--row "c" "third" :ready))))))
    (setq agent-repl-test-roster--current-name "third")
    (progn
      (cl-letf (((symbol-function 'agent-repl-roster-departure-landing)
                 (lambda (ws) (and (equal ws "third") "second")))
                ((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                ((symbol-function 'agent-repl--ws-all-names)
                 (lambda () '("first" "second" "third")))
                ((symbol-function 'agent-repl--ws-list-names)
                 (lambda () '("first" "second" "third"))))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                        (agent-repl-test-roster--row "b" "second" :ready))))
          :merged (list (agent-repl-test-roster--row "c" "third" :merged :finished t))))))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("second")))))

;;; --- A workspace opened after startup is not viewed

(ert-deftest agent-repl-test-roster-a-creation-is-not-stamped-viewed ()
  "Opening a tab is not a view, so no `:last-viewed-at' is written."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl--panels-arrivals-armed t))
      ;; Act
      (agent-repl-roster--open-tab (list :id "n" :name "newborn" :ref (list :id "n" :dir "/w/n")))
      ;; Assert
      (should-not (agent-repl--ws-get "newborn" :last-viewed-at)))))

;;; --- The one selection-recency order

(defmacro agent-repl-test-roster--with-instants (instants shown origin &rest body)
  "Run BODY with INSTANTS (alist name -> ms) as the roster\='s durable
interaction instants, SHOWN as the workspace the frame stands in and ORIGIN
as a running recency walk\='s origin (nil for none)."
  (declare (indent 3))
  `(let ((agent-repl--recency-walk-origin ,origin)
         (instants ,instants)
         (shown ,shown))
     (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () shown))
               ((symbol-function 'agent-repl-roster-row-for-ws)
                (lambda (ws)
                  (let ((ms (cdr (assoc ws instants))))
                    (and ms (list :last-interacted (list :at-ms ms)))))))
       ,@body)))

(ert-deftest agent-repl-test-roster-recency-order-leads-with-the-workspace-shown ()
  "The workspace the frame stands in leads, whatever its own instant."
  (agent-repl-test-roster--with-instants '(("a" . 900) ("b" . 100)) "c" nil
    (should (equal (agent-repl-roster-selection-recency-order '("a" "b" "c"))
                   '("c" "a" "b")))))

(ert-deftest agent-repl-test-roster-recency-order-leads-with-the-walk-origin-while-walking ()
  "While a recency walk runs its origin leads, never the landing the frame stands on."
  (agent-repl-test-roster--with-instants '(("a" . 100) ("b" . 900) ("c" . 500)) "c" "a"
    (should (equal (agent-repl-roster-selection-recency-order '("a" "b" "c"))
                   '("a" "b" "c")))))

(ert-deftest agent-repl-test-roster-recency-order-orders-the-rest-by-the-interaction-instant ()
  "Every workspace after the lead orders newest interaction instant first."
  (agent-repl-test-roster--with-instants '(("a" . 100) ("b" . 900) ("c" . 500)) nil nil
    (should (equal (agent-repl-roster-selection-recency-order '("a" "b" "c"))
                   '("b" "c" "a")))))

(ert-deftest agent-repl-test-roster-recency-order-keeps-the-never-interacted-in-given-order ()
  "Workspaces never interacted with come last, in the order the caller gave them."
  (agent-repl-test-roster--with-instants '(("s" . 100)) nil nil
    (should (equal (agent-repl-roster-selection-recency-order '("y" "s" "x"))
                   '("s" "y" "x")))))

(ert-deftest agent-repl-test-roster-recency-order-ignores-a-lead-outside-names ()
  "A lead that is not a candidate (closed, departing) adds nothing."
  (agent-repl-test-roster--with-instants '(("b" . 5)) "gone" nil
    (should (equal (agent-repl-roster-selection-recency-order '("a" "b"))
                   '("b" "a")))))

(ert-deftest agent-repl-test-roster-last-interacted-ms-reads-a-thread-row ()
  "A chat thread, which has no workspace row, reads its thread row\='s instant."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) nil))
            ((symbol-function 'agent-repl--ws-get)
             (lambda (_ws key) (and (eq key :ref) '(:id "t1"))))
            ((symbol-function 'agent-repl-roster-threads)
             (lambda (&rest _) '((:thread (:id "t0") :last-interacted (:at-ms 1))
                                 (:thread (:id "t1") :last-interacted (:at-ms 7))))))
    (should (equal (agent-repl-roster-last-interacted-ms "thread") 7))))

(ert-deftest agent-repl-test-roster-interaction-standing-p ()
  "An interaction is standing only when the row is viewed AND the newest."
  (dolist (case '((:name "viewed and newest" :viewed t :instants (("w" . 9) ("x" . 5)) :want t)
                  (:name "not viewed" :viewed nil :instants (("w" . 9) ("x" . 5)) :want nil)
                  (:name "another is newer" :viewed t :instants (("w" . 5) ("x" . 9)) :want nil)
                  (:name "never interacted" :viewed t :instants (("x" . 9)) :want nil)))
    (let ((instants (plist-get case :instants))
          (viewed (plist-get case :viewed)))
      (cl-letf (((symbol-function 'agent-repl-roster-last-interacted-ms)
                 (lambda (ws) (cdr (assoc ws instants))))
                ((symbol-function 'agent-repl-roster-viewed-for-ws) (lambda (_ws) viewed))
                ((symbol-function 'agent-repl--ws-list-names) (lambda () '("w" "x"))))
        (should (eq (and (agent-repl-roster-interaction-standing-p "w") t)
                    (plist-get case :want)))))))

(ert-deftest agent-repl-test-roster-instant-ms-reads-the-named-field ()
  "The instant reader answers the `:at-ms' of the row field it is named."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws)
             (lambda (_ws) '(:last-selected (:at-ms 7) :other (:at-ms 9)))))
    (should (equal (agent-repl-roster--instant-ms "a" :other) 9))))

(ert-deftest agent-repl-test-roster-instant-ms-is-nil-for-an-absent-field ()
  "A row without the field has no instant to read."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws)
             (lambda (_ws) '(:last-selected nil))))
    (should-not (agent-repl-roster--instant-ms "a" :last-selected))))

(ert-deftest agent-repl-test-roster-instant-ms-is-nil-without-a-row ()
  "A workspace the roster has no row for has no instant."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) nil)))
    (should-not (agent-repl-roster--instant-ms "a" :last-selected))))

(ert-deftest agent-repl-test-roster-instant-accessors-share-the-reader ()
  "Every durable-instant accessor reads through `agent-repl-roster--instant-ms',
naming its own row field, so no accessor hand-rolls a divergent read."
  (let (asked)
    (cl-letf (((symbol-function 'agent-repl-roster--instant-ms)
               (lambda (ws field) (push (cons ws field) asked) 1)))
      (agent-repl-roster-last-selected-ms "a")
      (agent-repl-roster-last-turn-ended-ms "b"))
    (should (equal (reverse asked) '(("a" . :last-selected) ("b" . :last-turn-ended))))))

(ert-deftest agent-repl-test-roster-last-turn-ended-ms-reads-the-row ()
  "The durable turn-end instant is the row's `last_turn_ended'."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (plist-put (agent-repl-test-roster--row "a" "first" :done)
                                               :last-turn-ended '(:at-ms 42)))))))
    (should (equal (agent-repl-roster-last-turn-ended-ms "first") 42))))

(ert-deftest agent-repl-test-roster-last-turn-boundary-ms-reads-the-row ()
  "The newest turn start or end is the row's `last_turn_boundary'."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (plist-put (agent-repl-test-roster--row "a" "first" :thinking)
                                               :last-turn-boundary '(:at-ms 77)))))))
    (should (equal (agent-repl-roster-last-turn-boundary-ms "first") 77))))

(ert-deftest agent-repl-test-roster-last-turn-boundary-ms-nil-without-a-turn ()
  "A row carrying no turn boundary answers nil."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready))))))
    (should-not (agent-repl-roster-last-turn-boundary-ms "first"))))

;;; --- The last-started ranking

(defmacro agent-repl-test-roster--with-starts (rows &rest body)
  "Run BODY with ROWS (list of (NAME STATUS STARTED-MS)) as the roster's rows."
  (declare (indent 1))
  `(let ((rows ,rows))
     (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws)
                (lambda (ws)
                  (let ((row (assoc ws rows)))
                    (and row
                         (list :status (list :arm (nth 1 row) :value nil)
                               :last-turn-started (and (nth 2 row)
                                                       (list :at-ms (nth 2 row)))))))))
       ,@body)))

(ert-deftest agent-repl-test-roster-last-turn-started-ms-reads-the-row ()
  "The accessor reads the row's turn-start instant."
  (agent-repl-test-roster--with-starts '(("a" :done 123))
    (should (equal (agent-repl-roster-last-turn-started-ms "a") 123))))

(ert-deftest agent-repl-test-roster-last-turn-started-ms-nil-without-a-turn ()
  "A row with no turn start answers nil."
  (agent-repl-test-roster--with-starts '(("a" :ready nil))
    (should-not (agent-repl-roster-last-turn-started-ms "a"))))

(ert-deftest agent-repl-test-roster-last-started-picks-the-newest-start ()
  "The workspace whose turn started last wins."
  (agent-repl-test-roster--with-starts '(("a" :done 100) ("b" :done 900) ("c" :done 500))
    (should (equal (agent-repl-roster-last-started-name '("a" "b" "c")) "b"))))

(ert-deftest agent-repl-test-roster-last-started-counts-a-running-turn ()
  "A workspace still working counts by its start, unlike a finish."
  (agent-repl-test-roster--with-starts '(("a" :done 100) ("b" :thinking 900))
    (should (equal (agent-repl-roster-last-started-name '("a" "b")) "b"))))

(ert-deftest agent-repl-test-roster-last-started-skips-a-row-without-a-start ()
  "A row with no recorded start has nothing to rank by."
  (agent-repl-test-roster--with-starts '(("a" :done 100) ("b" :ready nil))
    (should (equal (agent-repl-roster-last-started-name '("b" "a")) "a"))))

(ert-deftest agent-repl-test-roster-last-started-ties-keep-the-given-order ()
  "Equal starts keep the order NAMES gives them."
  (agent-repl-test-roster--with-starts '(("a" :done 100) ("b" :done 100))
    (should (equal (agent-repl-roster-last-started-name '("b" "a")) "b"))))

(ert-deftest agent-repl-test-roster-last-started-is-nil-with-no-start ()
  "No started workspace means no jump target."
  (agent-repl-test-roster--with-starts '(("a" :ready nil))
    (should-not (agent-repl-roster-last-started-name '("a")))))

;;; --- The last-finished ranking

(defmacro agent-repl-test-roster--with-finishes (rows &rest body)
  "Run BODY with ROWS (list of (NAME STATUS ENDED-MS)) as the roster's rows."
  (declare (indent 1))
  `(let ((rows ,rows))
     (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws)
                (lambda (ws)
                  (let ((row (assoc ws rows)))
                    (and row
                         (list :status (list :arm (nth 1 row) :value nil)
                               :last-turn-ended (and (nth 2 row)
                                                     (list :at-ms (nth 2 row)))))))))
       ,@body)))

(ert-deftest agent-repl-test-roster-last-finished-picks-the-newest-done ()
  "Among done workspaces the one whose turn ended last wins."
  (agent-repl-test-roster--with-finishes '(("a" :done 100) ("b" :done 900) ("c" :done 500))
    (should (equal (agent-repl-roster-last-finished-name '("a" "b" "c")) "b"))))

(ert-deftest agent-repl-test-roster-last-finished-skips-a-workspace-working-again ()
  "A workspace whose next turn already runs has not finished, however recent its last end."
  (agent-repl-test-roster--with-finishes '(("a" :done 100) ("b" :thinking 900))
    (should (equal (agent-repl-roster-last-finished-name '("a" "b")) "a"))))

(ert-deftest agent-repl-test-roster-last-finished-skips-an-interrupted-turn ()
  "An interrupted turn is not a finish: the user stopped it."
  (agent-repl-test-roster--with-finishes '(("a" :done 100) ("b" :interrupted 900))
    (should (equal (agent-repl-roster-last-finished-name '("a" "b")) "a"))))

(ert-deftest agent-repl-test-roster-last-finished-skips-a-failed-turn ()
  "A failed turn is turquoise, not green: it is not a finish."
  (agent-repl-test-roster--with-finishes '(("a" :done 100) ("b" :turn-failed 900))
    (should (equal (agent-repl-roster-last-finished-name '("a" "b")) "a"))))

(ert-deftest agent-repl-test-roster-last-finished-skips-a-done-row-without-an-instant ()
  "A done row with no recorded close has nothing to rank by."
  (agent-repl-test-roster--with-finishes '(("a" :done 100) ("b" :done nil))
    (should (equal (agent-repl-roster-last-finished-name '("b" "a")) "a"))))

(ert-deftest agent-repl-test-roster-last-finished-is-nil-with-no-done-row ()
  "No done workspace means no finish to jump to."
  (agent-repl-test-roster--with-finishes '(("a" :thinking 100) ("b" :ready 900))
    (should-not (agent-repl-roster-last-finished-name '("a" "b")))))

(ert-deftest agent-repl-test-roster-last-finished-keeps-the-given-order-on-a-tie ()
  "Two finishes at the same instant resolve to the first NAMES gives."
  (agent-repl-test-roster--with-finishes '(("a" :done 500) ("b" :done 500))
    (should (equal (agent-repl-roster-last-finished-name '("b" "a")) "b"))))

(ert-deftest agent-repl-test-roster-last-selected-ms-reads-the-row ()
  "The durable instant is the row's `last_selected'."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (plist-put (agent-repl-test-roster--row "a" "first" :ready)
                                               :last-selected '(:at-ms 42)))))))
    (should (equal (agent-repl-roster-last-selected-ms "first") 42))))

(ert-deftest agent-repl-test-roster-last-selected-ms-is-nil-for-a-never-selected-row ()
  "A row with no `last_selected' was never selected."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready))))))
    (should-not (agent-repl-roster-last-selected-ms "first"))))

(ert-deftest agent-repl-test-roster-merged-current-tab-lands-on-the-departure-landing-over-interaction-recency ()
  "The daemon's departure landing decides a merged close, not the roster's
interaction instants: a workspace interacted with more recently is passed
over for the landing the daemon names."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (plist-put (agent-repl-test-roster--row "a" "first" :ready)
                                               :last-interacted '(:at-ms 100))
                                    (plist-put (agent-repl-test-roster--row "b" "second" :ready)
                                               :last-interacted '(:at-ms 900))
                                    (plist-put (agent-repl-test-roster--row "c" "third" :ready)
                                               :last-interacted '(:at-ms 1000)))))))
    (setq agent-repl-test-roster--current-name "third")
    (progn
      (cl-letf (((symbol-function 'agent-repl-roster-departure-landing)
                 (lambda (ws) (and (equal ws "third") "first")))
                ((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                ((symbol-function 'agent-repl--ws-all-names)
                 (lambda () '("first" "second" "third")))
                ((symbol-function 'agent-repl--ws-list-names)
                 (lambda () '("first" "second" "third"))))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (plist-put (agent-repl-test-roster--row "a" "first" :ready)
                                                   :last-interacted '(:at-ms 100))
                                        (plist-put (agent-repl-test-roster--row "b" "second" :ready)
                                                   :last-interacted '(:at-ms 900)))))
          :merged (list (plist-put (agent-repl-test-roster--row "c" "third" :merged :finished t)
                                   :last-interacted '(:at-ms 1000)))))))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("first")))))

(ert-deftest agent-repl-test-roster-teardown-goes-through-land-then-kill ()
  "The roster's tab teardown uses the ONE teardown order
\(`agent-repl--ws-land-then-kill'), the same one
`agent-repl--kill-one-workspace' uses -- never an order of its own."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (let (torn-down)
      (cl-letf (((symbol-function 'agent-repl--ws-land-then-kill)
                 (lambda (ws) (push ws torn-down) t)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "b" "second" :ready)))))))
      ;; Assert
      (should (equal torn-down '("first"))))))

;;;; ---- A teardown landing under the roster's selection ----

(defun agent-repl-test-roster--landing-under (roster)
  "Apply ROSTER over tabs one (a) and two (b), tearing one down.
Answers `agent-repl-roster-landing-under-selection' as the teardown of
\"one\" saw it."
  (agent-repl-roster-apply (agent-repl-test-roster--two-tabs nil))
  (let ((seen :unset))
    (cl-letf (((symbol-function 'agent-repl--ws-land-then-kill)
               (lambda (ws)
                 (when (equal ws "one")
                   (setq seen agent-repl-roster-landing-under-selection))
                 t)))
      (agent-repl-roster-apply roster))
    seen))

(ert-deftest agent-repl-test-roster-a-teardown-lands-under-the-rosters-other-selection ()
  "A teardown under a roster selecting another workspace marks its landing
with that selection, so the landing is never told to the daemon."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (let ((seen (agent-repl-test-roster--landing-under
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "b" "two" :ready))))
                  :current "b"))))
      ;; Assert
      (should (equal seen "b")))))

(ert-deftest agent-repl-test-roster-a-teardown-under-a-roster-selecting-nothing-is-unmarked ()
  "A roster naming no selection leaves the landing to be told: the daemon
holds no selection the landing could override."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (let ((seen (agent-repl-test-roster--landing-under
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "b" "two" :ready))))))))
      ;; Assert
      (should (null seen)))))

(ert-deftest agent-repl-test-roster-a-teardown-of-the-selected-tab-itself-is-unmarked ()
  "A roster selecting the very tab torn down names no other selection."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (let ((seen (agent-repl-test-roster--landing-under
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "a" "one" :ready :visibility :not-visible)
                                                (agent-repl-test-roster--row "b" "two" :ready))))
                  :current "a"))))
      ;; Assert
      (should (null seen)))))

(ert-deftest agent-repl-test-roster-a-selection-from-an-ended-stream-marks-no-landing ()
  "Only a view the standing stream served names the daemon's selection."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    (setq agent-repl-roster--view-stream 'agent-repl-test-roster--ended-stream)
    ;; Act
    (let ((selection (agent-repl-roster--selection-beyond "one")))
      ;; Assert
      (should (null selection)))))

(ert-deftest agent-repl-test-roster-a-shown-tab-torn-down-under-another-selection-selects-nothing ()
  "Reproduction, 2026-12-05: the user selected folded sidebar-spaces-stage-2
from the folded sidebar-spaces-roster's tab; the push that opened the new
selection's tab marked the shown one not visible, the teardown landed the
frame on the first tab, and the landing's activation SELECTED that tab, so
the daemon's next push hid the user's selection and tore its tab down.
The landing under the roster's selection now sends no SelectWorkspace."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
    (setq agent-repl-test-roster--current-name "one")
    (let ((selected nil))
      (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                ((symbol-function 'agent-repl--ws-all-names) (lambda () '("one" "two")))
                ((symbol-function 'agent-repl--ws-list-names) (lambda () '("one" "two")))
                ((symbol-function 'agent-repl--ws-switch)
                 (lambda (ws &rest _)
                   (setq agent-repl-test-roster--current-name ws)
                   (agent-repl-host--on-workspace-activated)
                   ws))
                ((symbol-function 'agent-repl-host--entry) (lambda (_ws) t))
                ((symbol-function 'agent-repl-host-select)
                 (lambda (ws &rest _) (push ws selected) t)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready :visibility :not-visible)
                                        (agent-repl-test-roster--row "b" "two" :ready)
                                        (agent-repl-test-roster--row "c" "three" :ready))))
          :current "c")))
      ;; Assert
      (should (null selected)))))

(ert-deftest agent-repl-test-roster-teardown-forgets-the-open-before-the-kill ()
  "The roster's tab teardown forgets the tab's open before the kill drops its page."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (let (events)
      (cl-letf (((symbol-function 'agent-repl-open-tabs-forget)
                 (lambda (ws) (push (list :forget ws) events)))
                ((symbol-function 'agent-repl--ws-land-then-kill)
                 (lambda (ws) (push (list :kill ws) events) t)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "b" "second" :ready)))))))
      ;; Assert
      (should (equal (reverse events) '((:forget "first") (:kill "first")))))))

(ert-deftest agent-repl-test-roster-teardown-of-the-current-tab-lands-before-the-kill ()
  "A roster teardown of the tab the user STANDS ON switches to the survivor
BEFORE the persp is killed, so the kill never runs on the current persp."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (setq agent-repl-test-roster--current-name "first")
    (let ((order nil))
      (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                ((symbol-function 'agent-repl--ws-all-names) (lambda () '("first" "second")))
                ((symbol-function 'agent-repl--ws-list-names) (lambda () '("first" "second")))
                ((symbol-function 'agent-repl--ws-switch)
                 (lambda (ws &rest _) (push (list :switch ws) order)))
                ((symbol-function 'agent-repl--ws-persp-kill)
                 (lambda (ws) (push (list :kill ws) order) t)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "b" "second" :ready)))))))
      ;; Assert
      (should (equal (nreverse order) '((:switch "second") (:kill "first")))))))

(ert-deftest agent-repl-test-roster-teardown-of-another-tab-does-not-move-the-user ()
  "Tearing down a tab the user is NOT standing on leaves them where they are:
the landing is for the workspace that vanished under them, nothing else."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "first" :ready)
                                    (agent-repl-test-roster--row "b" "second" :ready))))))
    (setq agent-repl-test-roster--current-name "second")
    (setq agent-repl-test-roster--switched nil)
    (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
              ((symbol-function 'agent-repl--ws-all-names) (lambda () '("second")))
              ((symbol-function 'agent-repl--ws-list-names) (lambda () '("second"))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "second" :ready)))))))
    ;; Assert
    (should-not agent-repl-test-roster--switched)))

(ert-deftest agent-repl-test-roster-teardown-with-no-survivor-is-reported ()
  "The last tab torn down has nowhere to land: no switch is made, and the
frame left on the fallback buffer is REPORTED rather than silently taken
for a landing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((warnings nil))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "first" :ready))))))
      (setq agent-repl-test-roster--current-name "first")
      (setq agent-repl-test-roster--switched nil)
      (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                ((symbol-function 'agent-repl--ws-all-names) (lambda () nil))
                ((symbol-function 'agent-repl--ws-list-names) (lambda () nil))
                ((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into warnings)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil)))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "NO surviving workspace to land in" text))
                        warnings))
      (should-not agent-repl-test-roster--switched))))

(ert-deftest agent-repl-test-roster-teardown-is-idempotent ()
  "A second push with the row already gone tears nothing down twice.
CloseWorkspace's own success tears the tab down too, so the roster push
that follows must not care which of the two got there first."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "fix-login" :ready))))))
    (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil))
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--roster :spaces nil))
    ;; Assert
    (should (equal (length agent-repl-test-roster--unsubscribed) 1))))

(ert-deftest agent-repl-test-roster-tab-order-follows-the-walk ()
  "Tab order is the walk order strictly; there is no local ordering."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                    (agent-repl-test-roster--row "b" "two" :ready))))))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "two" :ready)
                                    (agent-repl-test-roster--row "a" "one" :ready))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("two" "one")))))

(ert-deftest agent-repl-test-roster-a-renamed-row-renames-its-tab ()
  "The ref id is the identity, so a changed name renames rather than adds."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("new-name")))))

(ert-deftest agent-repl-test-roster-a-moved-row-moves-its-tab ()
  "A row whose directory changed under its id moves its kept tab's directory."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "name" :ready :dir "/w/old"))))))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--path-canonical) #'directory-file-name))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "name" :ready :dir "/w/new")))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("name")))
    (should (equal (agent-repl--ws-get "name" :project-dir) "/w/new"))))

(ert-deftest agent-repl-test-roster-a-renamed-and-moved-row-renames-and-moves-its-tab ()
  "A row whose name and directory both changed renames its tab at the new directory."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready :dir "/w/old-name"))))))
    ;; Act
    (cl-letf (((symbol-function 'agent-repl--path-canonical) #'directory-file-name))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready :dir "/w/new-name")))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("new-name")))
    (should (equal (agent-repl--ws-get "new-name" :project-dir) "/w/new-name"))))

(ert-deftest agent-repl-test-roster-a-moved-row-moves-its-host-ref ()
  "A kept tab's host entry answers the ref at the new directory, the one an adopt echoes."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal)))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "name" :ready :dir "/w/old"))))))
      (agent-repl-host--put "name" :ref (list :id "a" :dir "/w/old"))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--path-canonical) #'directory-file-name))
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "name" :ready :dir "/w/new")))))))
      ;; Assert
      (should (equal (plist-get (agent-repl-host-ref "name") :dir) "/w/new")))))

(ert-deftest agent-repl-test-roster-a-renamed-and-moved-row-moves-its-host-ref ()
  "A renamed and moved row's new name answers the ref at the new directory."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal)))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready :dir "/w/old-name"))))))
      (agent-repl-host--put "old-name" :ref (list :id "a" :dir "/w/old-name"))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--path-canonical) #'directory-file-name))
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready :dir "/w/new-name")))))))
      ;; Assert
      (should (equal (plist-get (agent-repl-host-ref "new-name") :dir) "/w/new-name")))))

(ert-deftest agent-repl-test-roster-a-rename-re-keys-host-state ()
  "Host state is keyed on the name too, so the NEW name answers with the ref."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal)))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
      (agent-repl-host--put "old-name" :ref (list :id "a" :dir "/w/a"))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
      ;; Assert
      (should (equal (agent-repl-host-ref "new-name") (list :id "a" :dir "/w/a"))))))

(ert-deftest agent-repl-test-roster-a-rename-drops-the-old-host-key ()
  "The old name stops answering, so no push updates a dead key's state."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal)))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
      (agent-repl-host--put "old-name" :ref (list :id "a" :dir "/w/a"))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
      ;; Assert
      (should (null (agent-repl-host-ref "old-name"))))))

(ert-deftest agent-repl-test-roster-a-rename-renames-the-webview ()
  "The webview's name is a panel key, so a rename moves it to the new name."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((buf (generate-new-buffer "*agent-frontend-old-name*")))
      (unwind-protect
          (progn
            (agent-repl-roster-apply
             (agent-repl-test-roster--roster
              :spaces (list (agent-repl-test-roster--space
                               "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
            (agent-repl--ws-put "old-name" :frontend-buffer buf)
            ;; Act
            (agent-repl-roster-apply
             (agent-repl-test-roster--roster
              :spaces (list (agent-repl-test-roster--space
                               "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
            ;; Assert
            (should (equal (buffer-name buf) "*agent-frontend-new-name*")))
        (kill-buffer buf)))))

(ert-deftest agent-repl-test-roster-a-rename-renames-the-composer ()
  "The composer's name is a panel key, so a rename moves it to the new name."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal))
          (buf (generate-new-buffer "*agent-panel-input-old-name*")))
      (unwind-protect
          (progn
            (agent-repl-roster-apply
             (agent-repl-test-roster--roster
              :spaces (list (agent-repl-test-roster--space
                               "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
            (agent-repl--ws-put "old-name" :input-buffer buf)
            ;; Act
            (agent-repl-roster-apply
             (agent-repl-test-roster--roster
              :spaces (list (agent-repl-test-roster--space
                               "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
            ;; Assert
            (should (equal (agent-repl--extract-panel-id (buffer-name buf)) "new-name")))
        (kill-buffer buf)))))

;; The daemon frees a name once its workspace is forgotten or nuked, so a
;; tombstone Emacs keeps under a name the roster now gives another workspace
;; is stale, and is purged before the row is reconciled.

(ert-deftest agent-repl-test-roster-a-rename-onto-a-freed-name-renames-the-tab ()
  "A rename onto a name whose workspace left the roster takes the name."
  ;; Arrange -- "gone" leaves the roster, so its name is tombstoned.
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "gone" :ready)
                                    (agent-repl-test-roster--row "b" "stays" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "stays" :ready))))))
    ;; Act -- the daemon gives b the freed name.
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "gone" :ready))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("gone")))
    (should (equal (agent-repl--ws-by-ref-id "b") "gone"))))

(ert-deftest agent-repl-test-roster-an-open-onto-a-freed-name-takes-no-old-identity ()
  "A new row under a freed name is born fresh, never the old workspace revived."
  ;; Arrange -- "gone" leaves the roster, so its name is tombstoned.
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "gone" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space "repo" nil))))
    (should (agent-repl--ws-tombstoned-p "gone"))
    ;; Act -- another workspace is born under the freed name.
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "c" "gone" :ready))))))
    ;; Assert
    (should (equal (agent-repl--ws-by-ref-id "c") "gone"))
    (should-not (agent-repl--ws-get "gone" :last-killed-at))))

(ert-deftest agent-repl-test-roster-a-purged-tombstone-is-recorded ()
  "The purge of a stale tombstone is recorded at INFO, naming both ids."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "gone" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space "repo" nil))))
    (let (logged)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "c" "gone" :ready)))))))
      ;; Assert
      (should (member "elisp.roster.tombstone-purged: ws=gone tombstone-id=a row-id=c" logged)))))

(ert-deftest agent-repl-test-roster-a-reopened-row-gets-a-live-tab-again ()
  "A row that closed and came back is LIVE again, not left tombstoned.
`--ws-del' tombstones, so the reopen must clear the stamp through
`agent-repl--ws-revive' or `closed = false' never ensures a tab."
  ;; Arrange -- open the row, then close it so its name is tombstoned.
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "back" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space "repo" nil))))
    (should (agent-repl--ws-tombstoned-p "back"))
    ;; Act -- the SAME id reopens.
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "back" :ready))))))
    ;; Assert.
    (should (equal (agent-repl--ws-by-ref-id "a") "back"))))

(ert-deftest agent-repl-test-roster-a-reopened-row-keeps-its-previous-close-on-record ()
  "The reopen revives the name without erasing `:last-killed-at'."
  ;; Arrange.
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "back" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space "repo" nil))))
    ;; Act.
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "back" :ready))))))
    ;; Assert.
    (should (agent-repl--ws-get "back" :last-killed-at))))

(ert-deftest agent-repl-test-roster-a-rename-onto-a-foreign-tombstone-does-not-abort-the-walk ()
  "A rename onto a name a foreign tombstone held leaves the rest of the walk."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "gone" :ready)
                                    (agent-repl-test-roster--row "b" "stays" :ready))))))
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "stays" :ready))))))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "gone" :ready)
                                    (agent-repl-test-roster--row "c" "later" :ready))))))
    ;; Assert -- the row AFTER the refused rename was still opened
    (should (member "later" (agent-repl-test-roster--tabs)))))

(ert-deftest agent-repl-test-roster-a-rename-onto-a-foreign-tombstone-moves-the-host-state-whole ()
  "The stale tombstone is purged, and the host state moves to the new name whole.
The daemon frees a name once its workspace is forgotten or nuked, so a
tombstone under the name the roster now gives another id is stale
\(`agent-repl-roster--purge-foreign-tombstone'); the rename is never left
half-applied."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-host--by-name (make-hash-table :test 'equal)))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "gone" :ready)
                                      (agent-repl-test-roster--row "b" "stays" :ready))))))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "stays" :ready))))))
      (agent-repl-host--put "stays" :ref (list :id "b" :dir "/w/b"))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "gone" :ready))))))
      ;; Assert
      (should (equal (agent-repl--ws-by-ref-id "b") "gone"))
      (should (equal (agent-repl-host-ref "gone") (list :id "b" :dir "/w/b")))
      (should (null (agent-repl-host-ref "stays"))))))

(ert-deftest agent-repl-test-roster-a-rename-onto-a-foreign-tombstone-refuses-nothing ()
  "No rename refusal is recorded: the purge clears the name first."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "gone" :ready)
                                      (agent-repl-test-roster--row "b" "stays" :ready))))))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "stays" :ready))))))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into logs)))
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "b" "gone" :ready)))))))
      ;; Assert
      (should-not (seq-some (lambda (text)
                              (string-search "elisp.roster.tab-rename-refused" text))
                            logs)))))

(ert-deftest agent-repl-test-roster-a-rename-opens-no-second-tab ()
  "A rename leaves exactly one tab: the same workspace, whatever its name."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "old-name" :ready))))))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "new-name" :ready))))))
    ;; Assert
    (should (equal (length agent-repl-test-roster--created) 1))))

(ert-deftest agent-repl-test-roster-colliding-names-take-the-repo-suffix ()
  "Names collide across repos and ids do not, so a collision is suffixed."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "alpha" (list (agent-repl-test-roster--row "a" "fix" :ready)))
                      (agent-repl-test-roster--space
                       "beta" (list (agent-repl-test-roster--row "b" "fix" :ready))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("fix·alpha" "fix·beta")))))

(ert-deftest agent-repl-test-roster-an-uncontested-name-takes-no-suffix ()
  "Only a name more than one open row carries is disambiguated."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "alpha" (list (agent-repl-test-roster--row "a" "fix" :ready)))
                      (agent-repl-test-roster--space
                       "beta" (list (agent-repl-test-roster--row "b" "other" :ready))))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) '("fix" "other")))))

(ert-deftest agent-repl-test-roster-a-recently-merged-row-has-no-tab ()
  "A merged workspace is in no stream, only counted, so it has no tab.
OPEN BEATS MERGED: a merged workspace that is reopened is listed in the
Open section instead."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :merged (list (agent-repl-test-roster--row "m" "landed" :merged :finished t))))
    ;; Assert
    (should (equal (agent-repl-test-roster--tabs) nil))))

;;;; ---- The current workspace (R8) ----

(ert-deftest agent-repl-test-roster-a-daemon-originated-current-switches-tabs ()
  "A `current' Emacs did not originate is a tab-switch request (R8)."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                    (agent-repl-test-roster--row "b" "two" :ready))))
      :current "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-current-whose-stream-ended-is-not-followed ()
  "A dead daemon's last `current' must not move the frame off the user's
own choice (2026-10-07): the view decides nothing once its stream ended."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (setq agent-repl-roster--stream nil)
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                    (agent-repl-test-roster--row "b" "two" :ready))))
      :current "b"))
    ;; Assert
    (should (null agent-repl-test-roster--switched))))

(ert-deftest agent-repl-test-roster-a-current-whose-stream-ended-is-recorded-at-info ()
  "The ignored `current' is said, so the frame staying put is visible."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (setq agent-repl-roster--stream nil)
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                        (agent-repl-test-roster--row "b" "two" :ready))))
          :current "b")))
      ;; Assert
      (should (cl-find-if (lambda (line) (string-prefix-p "elisp.roster.current: stream-ended id=b" line))
                          logged)))))

(defun agent-repl-test-roster--two-tabs (current)
  "Return a roster with tabs one (a) and two (b) and CURRENT selected."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space
                    "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                 (agent-repl-test-roster--row "b" "two" :ready))))
   :current current))

(ert-deftest agent-repl-test-roster-a-current-emacs-selected-before-still-moves-the-frame ()
  "A `current' naming a workspace Emacs once selected is still obeyed.
Regression, 2026-10-02: every id Emacs had ever selected was taken for
\"Emacs's own\" and skipped, so a sidebar click to a visited workspace
went nowhere.  Emacs never leads now, so there is nothing to skip."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-host-last-selected-id "b")
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-current-is-deferred-behind-another-pending-request ()
  "While Emacs's request for another workspace is unanswered, a `current'
naming something else moves nothing: rapid presses do not walk the frame
through every stop."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
    (setq agent-repl-host--select-in-flight '(:id "a" :dir "/w/a"))
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched nil))))

(ert-deftest agent-repl-test-roster-a-current-naming-the-pending-request-is-followed ()
  "The push stamping the very workspace Emacs requested moves the frame at
once, without waiting for the request's answer."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
    (setq agent-repl-host--select-in-flight '(:id "b" :dir "/w/b"))
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-deferred-current-is-applied-once-nothing-is-pending ()
  "Re-applying reads the LAST accepted roster, so a deferred `current' is
obeyed once the pending request is answered: the last push wins."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-host--select-in-flight '(:id "a" :dir "/w/a"))
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    (setq agent-repl-host--select-in-flight nil)
    ;; Act
    (agent-repl-roster-apply-current)
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-request-made-on-an-ended-stream-defers-nothing ()
  "A pending request never outlives the daemon stream it was made on: one
made on a stream since ended leaves the standing roster's `current' to move
the frame."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-host--select-in-flight '(:id "a" :dir "/w/a")
          agent-repl-host--pending-stream 'agent-repl-test-roster--ended-stream)
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-request-outliving-its-stream-is-recorded-at-info ()
  "The set-aside request is said, so its loss of authority is on the record."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "one"
            agent-repl-host--select-in-flight '(:id "a" :dir "/w/a")
            agent-repl-host--pending-stream 'agent-repl-test-roster--ended-stream)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (member "elisp.roster.current: request-outlived-stream id=b requested=a" infos)))))

(ert-deftest agent-repl-test-roster-a-followed-switch-is-marked-as-following ()
  "The switch runs with `agent-repl-roster-following' bound, so the
activation hook sends no SelectWorkspace echo."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (eq agent-repl-test-roster--following-at-switch t))))

(ert-deftest agent-repl-test-roster-a-followed-switch-lands-in-the-input-window ()
  "Following `current' lands the destination's input window at once."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--landed '("two")))))

(ert-deftest agent-repl-test-roster-a-current-already-shown-lands-nothing ()
  "No switch means no landing: the user's window is left where it is."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two")
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--landed nil))))

(ert-deftest agent-repl-test-roster-a-current-without-a-tab-is-recorded-at-info ()
  "A `current' whose workspace has no tab yet is a durable decision."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "one")
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))
          :current "zz")))
      ;; Assert
      (should (member "elisp.roster.current: no tab yet id=zz" infos)))))

(ert-deftest agent-repl-test-roster-a-deferred-current-is-recorded-at-info ()
  "A `current' put off behind a pending request is a durable decision."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "one"
            agent-repl-host--select-in-flight '(:id "a" :dir "/w/a"))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (member "elisp.roster.current: deferred id=b ws=two requested=a" infos)))))

(ert-deftest agent-repl-test-roster-a-current-is-held-while-a-minibuffer-is-active ()
  "A `current' arriving while the user types in a minibuffer moves nothing:
following it would select the destination's input window."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (let ((agent-repl--minibuffer-held nil))
      (cl-letf (((symbol-function 'agent-repl--minibuffer-active-p) (lambda () t)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (null agent-repl-test-roster--switched))
      (should (equal (mapcar #'car agent-repl--minibuffer-held) '(roster-follow))))))

(ert-deftest agent-repl-test-roster-a-held-current-follows-the-newest-roster-on-release ()
  "The release re-applies the roster as it stands then, so a selection that
changed while the user typed is followed once, to where it ended."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one")
    (let ((agent-repl--minibuffer-held nil)
          (agent-repl--minibuffer-release-armed nil)
          (active t))
      (cl-letf (((symbol-function 'agent-repl--minibuffer-active-p) (lambda () active)))
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
        (setq active nil)
        ;; Act
        (agent-repl--minibuffer-release))
      ;; Assert
      (should (equal agent-repl-test-roster--switched '("two"))))))

(ert-deftest agent-repl-test-roster-a-followed-current-is-recorded-at-info ()
  "The follow is recorded at INFO with its push arrival."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "one")
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (cl-find-if (lambda (m)
                            (string-match-p
                             "\\`elisp\\.roster\\.current: followed ws=two id=b from=one pushed-at=[0-9:.]+ since-push-ms=[0-9]+ since-request-ms=none\\'"
                             m))
                          infos)))))

(ert-deftest agent-repl-test-roster-a-followed-request-records-its-latency ()
  "A follow of Emacs's own request states the milliseconds since it."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "one"
            agent-repl-host-last-request (cons "two" (float-time)))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (cl-find-if (lambda (m) (string-match-p "since-request-ms=[0-9]+\\'" m))
                          infos)))))

(ert-deftest agent-repl-test-roster-already-shown-is-info-the-first-time ()
  "The first push naming the shown workspace records the judgment at INFO."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "two")
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should (member "elisp.roster.current: already shown ws=two" infos)))))

(ert-deftest agent-repl-test-roster-already-shown-repeats-drop-to-debug ()
  "Every push carries `current'; a repeat judgment is not re-recorded at INFO."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (setq agent-repl-test-roster--current-name "two")
      (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
      ;; Assert
      (should-not (member "elisp.roster.current: already shown ws=two" infos)))))

(ert-deftest agent-repl-test-roster-the-switch-precedes-the-finish-hooks ()
  "The selection is applied before the edge hooks run, so a switch the
user is waiting on never queues behind repaint and notification work."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((seen :unset))
      (setq agent-repl-test-roster--current-name "one")
      (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
      (setq agent-repl-roster-status-change-functions
            (list (lambda (&rest _) (setq seen agent-repl-test-roster--switched))))
      ;; Act: row b changes status in the same push that selects it.
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                      (agent-repl-test-roster--row "b" "two" :done))))
        :current "b"))
      ;; Assert
      (should (equal seen '("two"))))))

(ert-deftest agent-repl-test-roster-a-current-during-a-relink-switches-nothing ()
  "A roster push landing mid re-registration must not move the frame.
The daemon that just relaunched stamped `current' on whichever workspace
re-registered first, which is a walk order and not the user's choice;
host.el is re-asserting the real selection at that moment."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-host-reselect-pending "/w/one")
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                    (agent-repl-test-roster--row "b" "two" :ready))))
      :current "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched nil))))

(ert-deftest agent-repl-test-roster-a-current-after-a-relink-switches-again ()
  "Once the re-select is acknowledged the frame follows `current' again.
A suppression that outlived its re-select would deafen Emacs to the
user's next sidebar click."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-host-reselect-pending nil)
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                    (agent-repl-test-roster--row "b" "two" :ready))))
      :current "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-a-current-already-selected-switches-nothing ()
  "The workspace already on screen is not switched to again."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two")
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "two" :ready))))
      :current "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched nil))))

(ert-deftest agent-repl-test-roster-no-current-switches-nothing ()
  "An unset `current' means there is no selection, not a switch to nowhere."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "b" "two" :ready))))))
    ;; Assert
    (should (equal agent-repl-test-roster--switched nil))))

;;;; ---- The finish edge ----

(defmacro agent-repl-test-roster--recording-finishes (var &rest body)
  "Run BODY with the finish hook recording workspaces onto VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (add-hook 'agent-repl-roster-finish-functions
               (lambda (ws) (push ws ,var)))
     ,@body))

(ert-deftest agent-repl-test-roster-an-unchanged-status-is-not-recorded ()
  "Every push walks every row; a row whose arm did not move records nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((push (lambda ()
                  (agent-repl-roster-apply
                   (agent-repl-test-roster--roster
                    :spaces (list (agent-repl-test-roster--space
                                     "repo" (list (agent-repl-test-roster--row "a" "one" :thinking)))))))))
      (funcall push)
      (let (logged)
        (cl-letf (((symbol-function 'agent-repl--emit-log)
                   (agent-repl-test--record-into logged)))
          ;; Act
          (funcall push))
        ;; Assert
        (should-not (seq-some (lambda (text) (string-prefix-p "elisp.roster.status:" text)) logged))))))

(ert-deftest agent-repl-test-roster-a-changed-status-is-recorded ()
  "A row whose arm moved without a finish edge is recorded."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
    (let (logged)
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :thinking)))))))
      ;; Assert
      (should (seq-some (lambda (text) (string-prefix-p "elisp.roster.status: id=a from=:ready to=:thinking" text))
                        logged)))))

(ert-deftest agent-repl-test-roster-running-to-settled-fires-the-finish-edge ()
  "thinking -> done is the finish edge."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :done))))))
      ;; Assert
      (should (equal fired '("one"))))))

(ert-deftest agent-repl-test-roster-the-finish-edge-fires-once-per-edge ()
  "A settled row pushed again is not a second edge."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :done))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :done))))))
      ;; Assert
      (should (equal (length fired) 1)))))

(ert-deftest agent-repl-test-roster-permission-to-thinking-is-no-finish-edge ()
  "A permission ask returning to thinking is a move WITHIN the running set."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :permission))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Assert
      (should (equal fired nil)))))

(ert-deftest agent-repl-test-roster-question-to-thinking-is-no-finish-edge ()
  "A question gate returning to thinking is a move WITHIN the running set."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :question))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Assert
      (should (equal fired nil)))))

(ert-deftest agent-repl-test-roster-a-first-sighting-is-no-finish-edge ()
  "A row seen for the first time already settled has crossed nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal fired nil)))))



;;;; ---- The viewed marker ----

(ert-deftest agent-repl-test-roster-row-viewed-p-when-marker-present ()
  "A row carrying `RosterRowViewed' reads as viewed."
  (should (agent-repl-roster-row-viewed-p
           (agent-repl-test-roster--row "a" "one" :ready :viewed '(:viewed t)))))

(ert-deftest agent-repl-test-roster-row-viewed-p-when-marker-absent ()
  "A row without the marker reads as not viewed."
  (should-not (agent-repl-roster-row-viewed-p
               (agent-repl-test-roster--row "a" "one" :ready))))

(ert-deftest agent-repl-test-roster-viewed-for-ws-after-a-push ()
  "After a push, a workspace's marker is its current row's `:viewed'."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready :viewed '(:viewed t)))))))
    ;; Assert
    (should (equal (agent-repl-roster-viewed-for-ws "one") '(:viewed t)))))

(ert-deftest agent-repl-test-roster-viewed-for-ws-before-any-push ()
  "Before any push carried its row, a workspace has no marker."
  (agent-repl-test-roster--with-editor
    (should-not (agent-repl-roster-viewed-for-ws "one"))))

(ert-deftest agent-repl-test-roster-row-one-shot-reads-the-mark ()
  "A row carrying `RosterRowOneShot' reads as a one-shot."
  (should (agent-repl-roster-row-one-shot
           (agent-repl-test-roster--row "a" "one" :done :one-shot t))))

(ert-deftest agent-repl-test-roster-row-one-shot-when-no-one-shot ()
  "A row without the mark reads as no one-shot."
  (should-not (agent-repl-roster-row-one-shot
               (agent-repl-test-roster--row "a" "one" :done))))

(ert-deftest agent-repl-test-roster-one-shot-for-ws-after-a-push ()
  "After a push, a workspace's one-shot mark is its current row's."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :done :one-shot t))))))
    ;; Assert
    (should (agent-repl-roster-one-shot-for-ws "one"))))

(ert-deftest agent-repl-test-roster-one-shot-for-ws-before-any-push ()
  "Before any push carried its row, a workspace has no one-shot outcome."
  (agent-repl-test-roster--with-editor
    (should-not (agent-repl-roster-one-shot-for-ws "one"))))

(ert-deftest agent-repl-test-roster-row-idle-async-unread-reads-the-turn-end ()
  "A row carrying `RosterRowIdleAsyncUnread' reads as its turn end."
  (should (eq (agent-repl-roster-row-idle-async-unread
               (agent-repl-test-roster--row "a" "one" :idle-async :idle-async-unread :done))
              :done)))

(ert-deftest agent-repl-test-roster-row-idle-async-unread-when-absent ()
  "A row without the marker reads as no unread turn end."
  (should-not (agent-repl-roster-row-idle-async-unread
               (agent-repl-test-roster--row "a" "one" :idle-async))))

(ert-deftest agent-repl-test-roster-idle-async-unread-for-ws-after-a-push ()
  "After a push, a workspace's unread turn end is its current row's."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row
                                     "a" "one" :idle-async :idle-async-unread :turn-failed))))))
    ;; Assert
    (should (eq (agent-repl-roster-idle-async-unread-for-ws "one") :turn-failed))))

(ert-deftest agent-repl-test-roster-idle-async-unread-for-ws-before-any-push ()
  "Before any push carried its row, a workspace has no unread turn end."
  (agent-repl-test-roster--with-editor
    (should-not (agent-repl-roster-idle-async-unread-for-ws "one"))))

(defmacro agent-repl-test-roster--recording-viewed-clears (var &rest body)
  "Run BODY with the viewed-cleared hook recording each WS onto VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (add-hook 'agent-repl-roster-viewed-cleared-functions
               (lambda (ws) (push ws ,var)))
     ,@body))

(ert-deftest agent-repl-test-roster-a-dropped-viewed-marker-announces-a-clear ()
  "A row whose viewed marker went present->absent announces a clear."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-viewed-clears cleared
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready :viewed '(:viewed t)))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal cleared '("one"))))))

(ert-deftest agent-repl-test-roster-a-restated-viewed-marker-is-no-clear ()
  "A re-push restating the marker cleared nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-viewed-clears cleared
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready :viewed '(:viewed t)))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready :viewed '(:viewed t)))))))
      ;; Assert
      (should (equal cleared nil)))))

(ert-deftest agent-repl-test-roster-an-unviewed-first-sighting-is-no-clear ()
  "A row first seen without the marker had nothing to clear."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-viewed-clears cleared
      
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal cleared nil)))))

;;;; ---- The status change ----

(defmacro agent-repl-test-roster--recording-status-changes (var &rest body)
  "Run BODY with the status-change hook recording (WS PREVIOUS CURRENT) onto VAR."
  (declare (indent 1))
  `(let ((,var nil))
     (add-hook 'agent-repl-roster-status-change-functions
               (lambda (ws previous current) (push (list ws previous current) ,var)))
     ,@body))

(ert-deftest agent-repl-test-roster-a-changed-arm-announces-a-status-change ()
  "A row whose arm moved announces the change, whatever moved it."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-status-changes changed
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Assert
      (should (equal changed '(("one" :ready :thinking)))))))

(ert-deftest agent-repl-test-roster-a-restated-arm-is-no-status-change ()
  "A re-push restating the same arm changed nothing and announces nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-status-changes changed
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal changed nil)))))

(ert-deftest agent-repl-test-roster-a-first-sighting-is-no-status-change ()
  "A row seen for the first time has moved away from nothing.
The daemon applies the same rule to its own copy of this edge, so the two
cannot disagree about what counts as new activity."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-status-changes changed
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal changed nil)))))

(ert-deftest agent-repl-test-roster-a-settling-arm-announces-a-status-change-too ()
  "The announcement is not the finish edge: EVERY changed arm announces.
A finish edge is one KIND of status change, and a reaction that only ran
on finishes would miss a workspace going back to work."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-status-changes changed
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :done))))))
      ;; Assert
      (should (equal changed '(("one" :thinking :done)))))))

(ert-deftest agent-repl-test-roster-status-changes-are-announced-per-workspace ()
  "Two rows changing in one push announce once each, not once for the push."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-status-changes changed
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                      (agent-repl-test-roster--row "b" "two" :ready))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking)
                                      (agent-repl-test-roster--row "b" "two" :done))))))
      ;; Assert
      (should (equal (sort (mapcar #'car changed) #'string<) '("one" "two"))))))

(ert-deftest agent-repl-test-roster-idle-async-settles-the-turn ()
  "idle_async is SETTLED: no foreground turn runs, only detached work."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-finishes fired
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :idle-async))))))
      ;; Assert
      (should (equal fired '("one"))))))

;;;; ---- Invariants ----

(ert-deftest agent-repl-test-roster-a-duplicate-ref-id-drops-the-push ()
  "Two rows sharing one id make the tab identity ambiguous: drop it whole."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                                 (agent-repl-test-roster--row "a" "two" :ready)))))))
      ;; Act
      (should (null (agent-repl-roster-apply roster)))
      ;; Assert
      (should (equal (agent-repl-test-roster--tabs) nil)))))

(ert-deftest agent-repl-test-roster-a-dropped-push-does-not-become-the-view ()
  "A refused push leaves the last good view standing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((good (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      (agent-repl-roster-apply good)
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "b" "x" :ready)
                                      (agent-repl-test-roster--row "b" "y" :ready))))))
      ;; Assert
      (should (eq agent-repl-roster-view good)))))

;;;; ---- The view and its hooks ----

(ert-deftest agent-repl-test-roster-an-accepted-push-becomes-the-view ()
  "The view is whole-replaced by every accepted push."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Act
      (agent-repl-roster-apply roster)
      ;; Assert
      (should (eq agent-repl-roster-view roster)))))

(ert-deftest agent-repl-test-roster-an-accepted-push-runs-the-update-hook ()
  "Handlers see the roster the push carried."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((seen nil)
          (roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      (add-hook 'agent-repl-roster-update-functions (lambda (r) (setq seen r)))
      ;; Act
      (agent-repl-roster-apply roster)
      ;; Assert
      (should (eq seen roster)))))

(ert-deftest agent-repl-test-roster-status-for-ws-answers-the-rows-arm ()
  "A workspace's status is its row's arm, looked up by ref id."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :compacting))))))
    ;; Act / Assert
    (should (eq (agent-repl-roster-status-for-ws "one") :compacting))))

(ert-deftest agent-repl-test-roster-status-for-an-unknown-workspace-is-nil ()
  "A workspace the roster has not spoken about has no status to report."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act / Assert
    (should (null (agent-repl-roster-status-for-ws "never-heard-of")))))

;;;; ---- The subscription ----

(ert-deftest agent-repl-test-roster-link-up-subscribes ()
  "The link coming up is what subscribes the roster stream."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((conns nil)
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (conn _on-push _on-close &optional _on-open) (push conn conns) 'fake-stream)))
        ;; Act
        (agent-repl-roster-on-link-up 'conn-1)
        ;; Assert
        (should (equal conns '(conn-1)))))))

(ert-deftest agent-repl-test-roster-resubscribing-cancels-the-prior-stream ()
  "A second subscribe replaces the standing stream rather than stacking one."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((cancelled nil)
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl-connect-stream-cancel)
                 (lambda (s) (push s cancelled))))
        (agent-repl-roster-subscribe 'conn-1)
        ;; Act
        (agent-repl-roster-subscribe 'conn-2)
        ;; Assert
        (should (equal cancelled '(fake-stream)))))))

(ert-deftest agent-repl-test-roster-promotion-resubscribes-on-the-successor ()
  "A promotion fires no up hooks, so THIS is what keeps the tabs reconciling."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((conns nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (conn _on-push _on-close &optional _on-open)
                   (push conn conns) 'fake-stream)))
        ;; Act
        (agent-repl-roster-on-link-promote old successor)
        ;; Assert
        (should (equal conns (list successor)))))))

(ert-deftest agent-repl-test-roster-promotion-resubscription-is-logged ()
  "The re-subscription is news: it is the repair of a stream a rollout killed."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-on-link-promote old successor)
        ;; Assert
        (should (seq-some (lambda (text)
                            (string-search "elisp.roster.resubscribed-on-promotion" text))
                          logs))))))

(ert-deftest agent-repl-test-roster-promotion-cancels-the-stream-on-the-old-conn ()
  "The prior stream is replaced, never stacked: one roster stream, always."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((cancelled nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream 'old-stream))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl-connect-stream-cancel)
                 (lambda (stream) (push stream cancelled))))
        ;; Act
        (agent-repl-roster-on-link-promote old successor)
        ;; Assert
        (should (equal cancelled '(old-stream)))))))

(ert-deftest agent-repl-test-roster-registers-on-the-promote-hook ()
  "The registration IS the fix: without it a rollout leaves no roster stream."
  ;; Act / Assert
  (should (memq #'agent-repl-roster-on-link-promote
                (default-value 'agent-repl-link-promote-functions))))

(ert-deftest agent-repl-test-roster-handover-subscribes-on-the-successor ()
  "An accepted successor carries the roster: the outgoing daemon may never leave."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((conns nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (conn _on-push _on-close &optional _on-open)
                   (push conn conns) 'fake-stream)))
        ;; Act
        (agent-repl-roster-on-link-handover old successor)
        ;; Assert
        (should (equal conns (list successor)))))))

(ert-deftest agent-repl-test-roster-handover-cancels-the-stream-on-the-old-conn ()
  "The handover replaces the outgoing daemon\='s roster stream, never stacks one."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((cancelled nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream 'old-stream))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl-connect-stream-cancel)
                 (lambda (stream) (push stream cancelled))))
        ;; Act
        (agent-repl-roster-on-link-handover old successor)
        ;; Assert
        (should (equal cancelled '(old-stream)))))))

(ert-deftest agent-repl-test-roster-handover-subscription-is-logged ()
  "The move is news: it names the daemon the roster now rides."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-on-link-handover old successor)
        ;; Assert
        (should (seq-some (lambda (text)
                            (string-search "elisp.roster.resubscribed-on-handover" text))
                          logs))))))

(ert-deftest agent-repl-test-roster-registers-on-the-handover-hook ()
  "The registration IS the fix: without it a stuck handover hides every tab."
  ;; Act / Assert
  (should (memq #'agent-repl-roster-on-link-handover
                (default-value 'agent-repl-link-handover-functions))))

(ert-deftest agent-repl-test-roster-promotion-keeps-a-stream-already-on-the-successor ()
  "A roster moved at the handover is not torn down and re-opened at the promotion."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((conns nil)
          (successor (agent-repl-connect-open "127.0.0.1:9100"))
          (old (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream 'successor-stream)
          (agent-repl-roster--stream-conn nil))
      (setq agent-repl-roster--stream-conn successor)
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (conn _on-push _on-close &optional _on-open)
                   (push conn conns) 'fake-stream)))
        ;; Act
        (agent-repl-roster-on-link-promote old successor)
        ;; Assert
        (should (null conns))
        (should (eq agent-repl-roster--stream 'successor-stream))))))

(ert-deftest agent-repl-test-roster-link-down-keeps-the-last-view ()
  "The last view is the newest thing anyone knows; blanking it would lie."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster--stream 'fake-stream))
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Act
      (agent-repl-roster-on-link-down 'conn-1)
      ;; Assert
      (should agent-repl-roster-view))))

(ert-deftest agent-repl-test-roster-link-down-forgets-the-stream ()
  "The stream is gone with the link; the next link-up subscribes a fresh one."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster--stream 'fake-stream))
      ;; Act
      (agent-repl-roster-on-link-down 'conn-1)
      ;; Assert
      (should (null agent-repl-roster--stream)))))


;;;; ---- Subscription acceptance ----

(ert-deftest agent-repl-test-roster-subscribe-alone-is-not-subscribed ()
  "A spawned roster stream that was never accepted delivers no tabs."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil)
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional _on-open) 'fake-stream))
                ((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-subscribe 'conn-1))
      ;; Assert
      (should-not (seq-some (lambda (text)
                              (string-search "elisp.roster.subscribed" text))
                            logs)))))

(ert-deftest agent-repl-test-roster-acceptance-logs-subscribed ()
  "The daemon accepting the roster watch is what records it as subscribed."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil)
          (accepted nil)
          (conn (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional on-open)
                   (setq accepted on-open) 'fake-stream))
                ((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        (agent-repl-roster-subscribe conn)
        ;; Act
        (funcall accepted))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "elisp.roster.subscribed" text))
                        logs)))))

(ert-deftest agent-repl-test-roster-acceptance-names-the-method ()
  "The accepted record says WHICH subscription stands."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((logs nil)
          (accepted nil)
          (conn (agent-repl-connect-open "127.0.0.1:9001"))
          (agent-repl-roster--stream nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional on-open)
                   (setq accepted on-open) 'fake-stream))
                ((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        (agent-repl-roster-subscribe conn)
        ;; Act
        (funcall accepted))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "method=\"WatchWorkspaceRoster\"" text))
                        logs)))))

;;;; ---- The roster follows the live daemon ----
;;
;; Regression, 2026-09-27: a daemon exited under a standing roster stream
;; (`WatchWorkspaceRoster ... no-end-frame') and nothing re-subscribed it
;; unless the link itself went down or was promoted.

(defmacro agent-repl-test-roster--with-stream (live &rest body)
  "Run BODY with the stubbed link answering LIVE and a roster stream recorder.
Each subscribe answers a fresh stream record `(:conn C :on-push F
:on-close F :on-open F)', newest first in `streams'."
  (declare (indent 1))
  `(let ((streams nil)
         (agent-repl-roster--stream nil)
         (agent-repl-roster--stream-conn nil)
         (agent-repl-roster--accepted nil)
         (agent-repl-roster--ending-stream nil)
         (ending-conn nil))
     (cl-letf (((symbol-function 'agent-repl-link-live) (lambda () ,live))
               ((symbol-function 'agent-repl-link-ending-p)
                (lambda (conn) (and conn (eq conn ending-conn))))
               ((symbol-function 'agent-repl-connect-stream-cancel) #'ignore)
               ((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                (lambda (conn on-push on-close &optional on-open)
                  (let ((record (list :conn conn :on-push on-push
                                      :on-close on-close :on-open on-open)))
                    (push record streams)
                    record))))
       ,@body)))

(ert-deftest agent-repl-test-roster-an-accepted-stream-lost-resubscribes-on-the-live-daemon ()
  "A stream the daemon accepted and then dropped is re-subscribed on the live one."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe dead)
        (funcall (plist-get (car streams) :on-open))
        ;; Act
        (funcall (plist-get (car streams) :on-close)
                 '(:error (:kind :no-end-frame :message "producer closed without an end frame")))
        ;; Assert
        (should (eq (plist-get agent-repl-roster--stream :conn) live))))))

(ert-deftest agent-repl-test-roster-a-resubscription-on-loss-is-recorded-at-info ()
  "The loss is ERROR already; the re-subscription that answers it is INFO."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((dead (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175"))
          (logs nil))
      (agent-repl-test-roster--with-stream live
        (cl-letf (((symbol-function 'agent-repl--emit-info)
                   (agent-repl-test--record-into logs)))
          (agent-repl-roster-subscribe dead)
          (funcall (plist-get (car streams) :on-open))
          ;; Act
          (funcall (plist-get (car streams) :on-close) '(:ended)))
        ;; Assert
        (should (member "elisp.roster.resubscribed-on-loss address=\"127.0.0.1:58175\"" logs))))))

(ert-deftest agent-repl-test-roster-a-stream-lost-with-no-link-waits-for-the-link-up ()
  "With no daemon reachable nothing is dialed; the link-up edge subscribes."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((dead (agent-repl-connect-open "127.0.0.1:61043")))
      (agent-repl-test-roster--with-stream nil
        (agent-repl-roster-subscribe dead)
        (funcall (plist-get (car streams) :on-open))
        ;; Act
        (funcall (plist-get (car streams) :on-close) '(:ended))
        ;; Assert
        (should (and (= (length streams) 1)
                     (null agent-repl-roster--stream)))))))

(ert-deftest agent-repl-test-roster-a-stream-never-accepted-is-not-redialed-from-its-close ()
  "A stream that died before acceptance met a daemon that is not answering."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((live (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe live)
        ;; Act
        (funcall (plist-get (car streams) :on-close) '(:error (:kind :transport)))
        ;; Assert
        (should (= (length streams) 1))))))

(ert-deftest agent-repl-test-roster-a-stale-stream-close-keeps-the-standing-stream ()
  "A close of a stream already replaced does not forget the one standing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old-conn (agent-repl-connect-open "127.0.0.1:61043"))
          (new-conn (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-roster--with-stream new-conn
        (agent-repl-roster-subscribe old-conn)
        (let ((old (car streams)))
          (agent-repl-roster-subscribe new-conn)
          ;; Act
          (funcall (plist-get old :on-close) '(:ended))
          ;; Assert
          (should (eq agent-repl-roster--stream (car streams))))))))

;;;; ---- A planned ending: the daemon's last frame says the end is expected ----

(defmacro agent-repl-test-roster--capturing (level &rest body)
  "Run BODY collecting every LEVEL record's formatted text into `logs'.
LEVEL is the logging rung's symbol, e.g. `agent-repl--info'."
  (declare (indent 1))
  `(cl-letf (((symbol-function ,level)
              (agent-repl-test--record-into logs)))
     ,@body))

(defun agent-repl-test-roster--end-planned (record)
  "Deliver the planned ending on the stubbed stream RECORD, then its clean end."
  (funcall (plist-get record :on-push) '(:arm :ending :value nil))
  (funcall (plist-get record :on-close) '(:ended)))

(ert-deftest agent-repl-test-roster-ending-push-is-recorded-at-info ()
  "The planned-ending frame itself is on the record, at INFO."
  ;; Arrange
  (let ((logs nil)
        (agent-repl-roster--stream 'standing)
        (agent-repl-roster--ending-stream nil))
    (agent-repl-test-roster--capturing 'agent-repl--emit-info
      ;; Act
      (agent-repl-roster-on-push '(:arm :ending :value nil) 'standing))
    ;; Assert
    (should (member "elisp.roster.stream-ending" logs))))

(ert-deftest agent-repl-test-roster-an-unknown-push-arm-is-an-error ()
  "A push arm this consumer does not hold is recorded at ERROR, never applied."
  ;; Arrange
  (let ((logs nil) (applied nil))
    (cl-letf (((symbol-function 'agent-repl-roster-apply) (lambda (&rest _) (setq applied t))))
      (agent-repl-test-roster--capturing 'agent-repl--emit-error
        ;; Act
        (agent-repl-roster-on-push '(:arm :teleport :value nil))))
    ;; Assert
    (should (and (not applied)
                 (seq-some (lambda (l) (string-prefix-p "elisp.roster.unknown-push" l)) logs)))))

(ert-deftest agent-repl-test-roster-planned-end-is-recorded-at-info ()
  "A clean end after the planned ending is INFO, not the dropped-stream ERROR."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175"))
          (logs nil))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe old)
        (funcall (plist-get (car streams) :on-open))
        (agent-repl-test-roster--capturing 'agent-repl--emit-info
          ;; Act
          (agent-repl-test-roster--end-planned (car streams)))
        ;; Assert
        (should (member "elisp.roster.stream-close: reason=planned-ending" logs))))))

(ert-deftest agent-repl-test-roster-planned-end-writes-no-error ()
  "A planned end never writes an ERROR."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175"))
          (logs nil))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe old)
        (funcall (plist-get (car streams) :on-open))
        (agent-repl-test-roster--capturing 'agent-repl--emit-error
          ;; Act
          (agent-repl-test-roster--end-planned (car streams)))
        ;; Assert
        (should (null logs))))))

(ert-deftest agent-repl-test-roster-planned-end-resubscribes-on-the-live-daemon ()
  "A planned end follows the live daemon, exactly as a loss does."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175")))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe old)
        (funcall (plist-get (car streams) :on-open))
        ;; Act
        (agent-repl-test-roster--end-planned (car streams))
        ;; Assert
        (should (eq (plist-get agent-repl-roster--stream :conn) live))))))

;; Regression, 2026-10-03: a bounce's announced stand-down ended the roster
;; stream before the link's own, and the roster re-subscribed on the daemon
;; that had just said it was leaving.

(ert-deftest agent-repl-test-roster-planned-end-on-the-departing-live-daemon-subscribes-nothing ()
  "A planned end while the link still names the departing daemon dials nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
      (agent-repl-test-roster--with-stream leaving
        (agent-repl-roster-subscribe leaving)
        (funcall (plist-get (car streams) :on-open))
        ;; Act
        (agent-repl-test-roster--end-planned (car streams))
        ;; Assert
        (should (and (= (length streams) 1)
                     (null agent-repl-roster--stream)))))))

(ert-deftest agent-repl-test-roster-planned-end-on-the-departing-live-daemon-records-the-wait ()
  "The wait for the link edge is on the record, at INFO."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((leaving (agent-repl-connect-open "127.0.0.1:61043"))
          (logs nil))
      (agent-repl-test-roster--with-stream leaving
        (agent-repl-roster-subscribe leaving)
        (funcall (plist-get (car streams) :on-open))
        (agent-repl-test-roster--capturing 'agent-repl--emit-info
          ;; Act
          (agent-repl-test-roster--end-planned (car streams)))
        ;; Assert
        (should (member "elisp.roster.resubscribe-awaiting-link-edge reason=daemon-departing address=\"127.0.0.1:61043\"" logs))))))

(ert-deftest agent-repl-test-roster-a-loss-on-a-live-daemon-that-announced-its-ending-waits ()
  "A loss on a daemon whose link carried the ending waits for the link edge too."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((leaving (agent-repl-connect-open "127.0.0.1:61043")))
      (agent-repl-test-roster--with-stream leaving
        (agent-repl-roster-subscribe leaving)
        (funcall (plist-get (car streams) :on-open))
        (setq ending-conn leaving)
        ;; Act
        (funcall (plist-get (car streams) :on-close) '(:error (:kind :transport)))
        ;; Assert
        (should (= (length streams) 1))))))

(ert-deftest agent-repl-test-roster-a-loss-on-a-live-daemon-that-said-nothing-resubscribes ()
  "A loss on the live daemon that announced no ending re-subscribes on it at once."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((live (agent-repl-connect-open "127.0.0.1:61043")))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe live)
        (funcall (plist-get (car streams) :on-open))
        ;; Act
        (funcall (plist-get (car streams) :on-close) '(:error (:kind :transport)))
        ;; Assert
        (should (eq (plist-get agent-repl-roster--stream :conn) live))))))

(ert-deftest agent-repl-test-roster-clean-end-without-ending-is-still-an-error ()
  "A clean end the daemon did NOT announce stays the dropped-stream ERROR."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175"))
          (logs nil))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe old)
        (funcall (plist-get (car streams) :on-open))
        (agent-repl-test-roster--capturing 'agent-repl--emit-error
          ;; Act
          (funcall (plist-get (car streams) :on-close) '(:ended)))
        ;; Assert
        (should (seq-some (lambda (l) (string-search "reason=ended-without-cancel" l)) logs))))))

(ert-deftest agent-repl-test-roster-error-after-ending-is-still-an-error ()
  "A transport error after the ending is a loss: only a CLEAN end is planned."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((old (agent-repl-connect-open "127.0.0.1:61043"))
          (live (agent-repl-connect-open "127.0.0.1:58175"))
          (logs nil))
      (agent-repl-test-roster--with-stream live
        (agent-repl-roster-subscribe old)
        (funcall (plist-get (car streams) :on-open))
        (funcall (plist-get (car streams) :on-push) '(:arm :ending :value nil))
        (agent-repl-test-roster--capturing 'agent-repl--emit-error
          ;; Act
          (funcall (plist-get (car streams) :on-close) '(:error (:kind :transport))))
        ;; Assert
        (should logs)))))

(ert-deftest agent-repl-test-roster-running-to-turn-died-is-a-finish-edge ()
  "A turn that died with agent-repl's machinery has ended: thinking -> turn-died
is the finish edge (owner ruling, 2026-10-06)."
  (should (agent-repl-roster--finish-edge-p :thinking :turn-died)))

(ert-deftest agent-repl-test-roster-running-to-vendor-blocked-is-a-finish-edge ()
  "A turn the vendor ended stands as vendor-blocked: thinking -> vendor-blocked
is the finish edge (owner ruling, 2026-10-06)."
  (should (agent-repl-roster--finish-edge-p :thinking :vendor-blocked)))

(ert-deftest agent-repl-test-roster-running-to-turn-failed-is-a-finish-edge ()
  "A turn that FAILED has ended: thinking -> turn-failed is the finish edge."
  ;; Act / Assert
  (should (agent-repl-roster--finish-edge-p :thinking :turn-failed)))

(ert-deftest agent-repl-test-roster-vendor-silent-to-done-is-a-finish-edge ()
  "A turn whose vendor went silent still holds the turn: ending it is the finish edge."
  ;; Act / Assert
  (should (agent-repl-roster--finish-edge-p :vendor-silent :done)))

(ert-deftest agent-repl-test-roster-awaiting-response-to-done-is-a-finish-edge ()
  "A turn that ends while its request awaits the vendor finishes."
  ;; Act / Assert
  (should (agent-repl-roster--finish-edge-p :awaiting-response :done)))

(ert-deftest agent-repl-test-roster-awaiting-response-to-thinking-is-no-finish-edge ()
  "The vendor answering a request is a move within the running set."
  ;; Act / Assert
  (should-not (agent-repl-roster--finish-edge-p :awaiting-response :thinking)))

(ert-deftest agent-repl-test-roster-thinking-to-vendor-silent-is-no-finish-edge ()
  "The vendor going silent moves within the running set: no finish edge."
  ;; Act / Assert
  (should-not (agent-repl-roster--finish-edge-p :thinking :vendor-silent)))

(ert-deftest agent-repl-test-roster-for-ws-applies-the-reader-to-the-row ()
  "`agent-repl-roster--for-ws' answers READER of WS's current row."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :done))))))
    ;; Act / Assert
    (should (equal (agent-repl-roster--for-ws "one" (lambda (row) (plist-get row :name)))
                   '(:text "one")))))

(ert-deftest agent-repl-test-roster-for-ws-before-any-push-never-calls-the-reader ()
  "Before any push carried its row, the reader is never called and nil answers."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((called nil))
      ;; Act
      (should-not (agent-repl-roster--for-ws "one" (lambda (_) (setq called t))))
      ;; Assert
      (should-not called))))

;;; test-roster.el ends here


;;;; ---- The bring-up publication (a startup paints nothing) ----

(ert-deftest agent-repl-test-roster-reconcile-records-the-pass-at-info ()
  "The reconcile record goes out on the INFO rung, which the durable sink keeps.
It is the end of the startup's first-roster phase, and the DEBUG rung it
used to use does not clear the default `info' log-file level, so the
record reached no file at all."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (logs)
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "elisp.roster.reconcile: tabs=1" text))
                        logs)))))

(ert-deftest agent-repl-test-roster-reconcile-is-not-recorded-at-debug ()
  "The reconcile record must not fall back to the rung the durable sink drops."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (logs)
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should-not (seq-some (lambda (text)
                              (string-search "elisp.roster.reconcile:" text))
                            logs)))))

;;;; ---- A push that changes nothing the walk reads walks nothing ----

(defun agent-repl-test-roster--one-row (status &optional name)
  "A roster of one repository holding row a, named NAME (default fix-login), at STATUS."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space
                    "repo" (list (agent-repl-test-roster--row "a" (or name "fix-login") status))))))

(defmacro agent-repl-test-roster--counting-walks (var &rest body)
  "Run BODY with every row the walk reconciles counted into VAR."
  (declare (indent 1))
  `(let ((real (symbol-function 'agent-repl-roster--reconcile-row)))
     (cl-letf (((symbol-function 'agent-repl-roster--reconcile-row)
                (lambda (&rest args)
                  (setq ,var (1+ ,var))
                  (apply real args))))
       ,@body)))

(ert-deftest agent-repl-test-roster-a-push-that-moved-only-a-status-walks-no-row ()
  "A push whose desired tabs are the last walk's reconciles no row."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((walked 0))
      (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready))
      (agent-repl-test-roster--counting-walks walked
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--one-row :thinking)))
      ;; Assert
      (should (equal (list walked (agent-repl-test-roster--tabs)) '(0 ("fix-login")))))))

(ert-deftest agent-repl-test-roster-a-walk-skipped-is-recorded-at-debug ()
  "The skipped walk says so at DEBUG, with the tab count, and writes no INFO pass."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready))
    (let (debug info)
      (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into debug))
                ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into info)))
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--one-row :thinking)))
      ;; Assert
      (should (seq-some (lambda (text) (string-search "elisp.roster.reconcile-unchanged: tabs=1" text)) debug))
      (should-not (seq-some (lambda (text) (string-search "elisp.roster.reconcile:" text)) info)))))

(ert-deftest agent-repl-test-roster-a-skipped-walk-records-where-its-roster-placed-the-rows ()
  "A skipped walk still records its roster as the state the next walk reads as before."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready))
    (let ((next (agent-repl-test-roster--one-row :thinking)))
      (setq next (plist-put next :revision 7))
      ;; Act
      (agent-repl-roster-apply next)
      ;; Assert
      (let ((want (agent-repl-roster--placed-of next)))
        (should (equal (list (plist-get agent-repl-roster--placed :revision)
                             (sort (hash-table-keys (plist-get agent-repl-roster--placed :rows)) #'string<)
                             (gethash "a" (plist-get agent-repl-roster--placed :rows)))
                       (list 7 '("a" "lead-repo") (gethash "a" (plist-get want :rows)))))))))

(ert-deftest agent-repl-test-roster-a-renamed-row-is-walked ()
  "A push that renames a row changes what the walk reads, so the walk runs."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((walked 0))
      (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready))
      (agent-repl-test-roster--counting-walks walked
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready "fix-logout")))
      ;; Assert
      (should (equal (list walked (agent-repl-test-roster--tabs)) '(1 ("fix-logout")))))))

(ert-deftest agent-repl-test-roster-a-tab-gone-under-an-unchanged-push-is-opened-again ()
  "A wanted tab no longer standing makes the walk run though the push is unchanged."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((walked 0))
      (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready))
      (remhash "fix-login" agent-repl--workspaces)
      (agent-repl-test-roster--counting-walks walked
        ;; Act
        (agent-repl-roster-apply (agent-repl-test-roster--one-row :ready)))
      ;; Assert
      (should (equal (list walked (agent-repl-test-roster--tabs)) '(1 ("fix-login")))))))

(defmacro agent-repl-test-roster--recording-bringup (var &rest body)
  "Run BODY with every bring-up publication appended to VAR, oldest first."
  (declare (indent 1))
  `(let ((agent-repl-roster-bringup-functions
          (list (lambda (opened total finished)
                  (setq ,var (append ,var (list (list opened total finished))))))))
     ,@body))

(ert-deftest agent-repl-test-roster-reconcile-publishes-a-step-per-tab-opened ()
  "One publication per tab born, counting up to the number it set out to open.
Panels park until focus, so a cold start paints nothing and the painted
count never moves; the tabs opening is the only bring-up there is."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (seen)
      (agent-repl-test-roster--recording-bringup seen
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                        (agent-repl-test-roster--row "b" "two" :ready)))))))
      ;; Assert
      (should (equal (seq-remove (lambda (step) (nth 2 step)) seen)
                     '((1 2 nil) (2 2 nil)))))))

(ert-deftest agent-repl-test-roster-reconcile-closes-the-pass-when-it-opened-tabs ()
  "The pass ends with one FINISHED publication naming what actually opened."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (seen)
      (agent-repl-test-roster--recording-bringup seen
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (equal (seq-filter (lambda (step) (nth 2 step)) seen)
                     '((1 1 t)))))))

(ert-deftest agent-repl-test-roster-a-steady-state-pass-publishes-nothing ()
  "Every row already tabbed opens nothing, so it announces no bring-up."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row
                                                  "a" "one" :ready))))))
          seen)
      (agent-repl-roster-apply roster)
      (agent-repl-test-roster--recording-bringup seen
        ;; Act
        (agent-repl-roster-apply roster))
      ;; Assert
      (should (null seen)))))

(ert-deftest agent-repl-test-roster-a-failed-row-is-not-counted-as-opened ()
  "A row that could not open its tab is not a workspace that came up."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (seen)
      (cl-letf (((symbol-function 'agent-repl--ws-create)
                 (lambda (ws &optional dir)
                   (when (equal ws "one") (error "no such directory"))
                   (agent-repl--ws-put ws :project-dir (or dir "/w/x"))
                   ws))
                ((symbol-function 'agent-repl--emit-error) #'ignore))
        (agent-repl-test-roster--recording-bringup seen
          ;; Act
          (agent-repl-roster-apply
           (agent-repl-test-roster--roster
            :spaces (list (agent-repl-test-roster--space
                             "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                          (agent-repl-test-roster--row "b" "two" :ready))))))))
      ;; Assert
      (should (equal seen '((1 2 nil) (1 2 t)))))))

(ert-deftest agent-repl-test-roster-a-signalling-bringup-handler-is-contained ()
  "A progress display must never take down the reconciliation it reports on."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster-bringup-functions
           (list (lambda (&rest _) (error "display blew up")))))
      (cl-letf (((symbol-function 'agent-repl--emit-warn) #'ignore))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (equal (agent-repl-test-roster--tabs) '("one"))))))

(ert-deftest agent-repl-test-roster-a-signalling-bringup-handler-is-recorded ()
  "The containment is a WARNING, never a swallow: the handler is named."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster-bringup-functions
           (list (lambda (&rest _) (error "display blew up"))))
          (logs nil))
      (cl-letf (((symbol-function 'agent-repl--emit-warn)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "elisp.roster.bringup-handler-failed" text))
                        logs)))))

(ert-deftest agent-repl-test-roster-records-the-closed-row-it-gives-no-tab ()
  "The roster says which row it declined a tab for, and why.
`agent-repl-roster-desired-tabs' is the whole answer to \"why is there no
tab for that workspace\", and it used to give it silently: a register
whose row came back CLOSED drew no tab and left nothing in any log
saying the roster had been asked for one and declined."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (logs)
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-desired-tabs
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row
                                         "shut" "scratch-repo" :ready :finished t)))))))
      ;; Assert
      (should (seq-some (lambda (text)
                          (string-search "elisp.roster.no-tab: id=shut name=scratch-repo reason=closed"
                                         text))
                        logs)))))

(ert-deftest agent-repl-test-roster-records-nothing-for-a-row-it-does-draw ()
  "The record names the rows REFUSED a tab; an open row is not one of them."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let (logs)
      (cl-letf (((symbol-function 'agent-repl--emit-log)
                 (agent-repl-test--record-into logs)))
        ;; Act
        (agent-repl-roster-desired-tabs
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "open" "one" :ready)))))))
      ;; Assert
      (should-not (seq-some (lambda (text) (string-search "elisp.roster.no-tab:" text))
                            logs)))))

;;;; ---- The Open section is the tab bar ----

(ert-deftest agent-repl-test-roster-desired-tabs-are-the-held-rows-in-the-open-walk ()
  "The tabs are the Open section's held rows in its walk; a backlogged one not looked at has none."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "a" :ready)
                                                 (agent-repl-test-roster--row "b" "b" :ready))))
                   :backlog (list (agent-repl-test-roster--row "h" "h" :ready)))))
      ;; Act
      (let ((tabs (mapcar (lambda (tab) (cons (plist-get tab :id) (plist-get tab :collapsed)))
                          (agent-repl-roster-desired-tabs roster))))
        ;; Assert
        (should (equal tabs '(("a") ("b"))))))))

(ert-deftest agent-repl-test-roster-a-folded-row-not-looked-at-has-no-tab ()
  "An open row the daemon folds, and does not mark visible, gets no tab here."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "shown" (list (agent-repl-test-roster--row "a" "a" :ready)))
                                   (agent-repl-test-roster--with-subsections
                                    (agent-repl-test-roster--space
                                     "folded" (list (agent-repl-test-roster--row "f" "f" :ready)) t))))))
      ;; Act
      (let ((tabs (mapcar (lambda (tab) (plist-get tab :id)) (agent-repl-roster-desired-tabs roster))))
        ;; Assert
        (should (equal tabs '("a")))))))

(ert-deftest agent-repl-test-roster-a-visible-row-gets-a-tab-whatever-its-fold ()
  "The visibility alone decides: a folded row the daemon marks visible gets a tab."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "folded" (list (agent-repl-test-roster--row "f" "f" :ready :visibility :unselected-visible)) t)))))
      ;; Act / Assert
      (should (equal (mapcar (lambda (tab) (plist-get tab :id)) (agent-repl-roster-desired-tabs roster))
                     '("f"))))))

(ert-deftest agent-repl-test-roster-a-row-not-visible-gets-no-tab-whatever-its-fold ()
  "The visibility alone decides: a drawn row the daemon marks not visible gets none."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "shown" (list (agent-repl-test-roster--row "a" "a" :ready :visibility :not-visible)))))))
      ;; Act / Assert
      (should-not (agent-repl-roster-desired-tabs roster)))))

(ert-deftest agent-repl-test-roster-open-entries-hold-every-open-row-a-tabless-one-included ()
  "Every Open section row is an open entry, a not-visible one included; the Backlog's are not."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "a" :ready)
                                                 (agent-repl-test-roster--row "f" "f" :ready :visibility :not-visible))))
                   :backlog (list (agent-repl-test-roster--row "h" "h" :ready)))))
      ;; Act
      (let ((entries (agent-repl-roster-open-entries roster)))
        ;; Assert
        (should (equal (mapcar (lambda (entry) (list (plist-get entry :name) (plist-get (plist-get entry :ref) :id)))
                               entries)
                       '(("lead-repo" "lead-repo") ("a" "a") ("f" "f"))))))))

(ert-deftest agent-repl-test-roster-an-unheld-workspace-reads-its-interaction-off-its-row ()
  "A workspace this editor holds no tab for still answers its interaction instant."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster-view (agent-repl-test-roster--roster
                                   :spaces (list (agent-repl-test-roster--space
                                                    "repo" (list (agent-repl-test-roster--row "f" "f" :ready :visibility :not-visible)))))))
      (cl-letf (((symbol-function 'agent-repl-roster-row-instant-ms)
                 (lambda (row field) (and (eq field :last-interacted)
                                          (equal (agent-repl-roster-row-id row) "f")
                                          4242))))
        ;; Act / Assert
        (should (equal (agent-repl-roster-last-interacted-ms "f") 4242))))))

(ert-deftest agent-repl-test-roster-a-collapsed-subsections-rows-have-no-tabs ()
  "A collapsed subsection's rows carry folded tabs and are not held, so they get no tabs."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let* ((space (agent-repl-test-roster--with-subsections
                   (agent-repl-test-roster--space
                    "repo" (list (agent-repl-test-roster--row "a" "a" :ready)))
                   (list (agent-repl-test-roster--row "s" "s" :ready))))
           (_ (plist-put (car (last (plist-get space :children)))
                         :children-fold (list :fold (list :arm :collapsed :value nil))))
           (roster (agent-repl-test-roster--roster :spaces (list space))))
      ;; Act
      (let ((tabs (mapcar (lambda (tab) (plist-get tab :id)) (agent-repl-roster-desired-tabs roster))))
        ;; Assert
        (should (equal tabs '("a")))))))

(ert-deftest agent-repl-test-roster-the-backlogged-selection-is-a-collapsed-backlogged-tab ()
  "A backlogged workspace the user is looking at is held: its tab is `:collapsed' and `:backlogged'."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "shown" (list (agent-repl-test-roster--row "a" "a" :ready))))
                   :backlog (list (agent-repl-test-roster--row "h" "h" :ready :current t)))))
      ;; Act
      (let ((tabs (mapcar (lambda (tab) (list (plist-get tab :id) (plist-get tab :collapsed)
                                              (plist-get tab :backlogged)))
                          (agent-repl-roster-desired-tabs roster))))
        ;; Assert
        (should (equal tabs '(("a" nil nil) ("h" t t))))))))

(ert-deftest agent-repl-test-roster-a-misnumbered-push-is-dropped-at-error ()
  "A tab numbered out of its place is a broken roster: dropped whole, said loudly."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let* ((roster (agent-repl-test-roster--roster
                    :spaces (list (agent-repl-test-roster--space
                                     "repo" (list (agent-repl-test-roster--row "a" "a" :ready)
                                                  (agent-repl-test-roster--row "b" "b" :ready))))))
           (second (cadr (plist-get (car (agent-repl-roster-spaces roster)) :children)))
           errors)
      (plist-put second :tab (list :tab (list :arm :numbered :value (list :number 5))))
      (cl-letf (((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (let ((applied (agent-repl-roster-apply roster)))
          ;; Assert
          (should (null applied))
          (should (null (agent-repl-test-roster--tabs)))
          (should (member "elisp.roster.push: dropped reason=misnumbered-tab id=b number=5" errors)))))))

(ert-deftest agent-repl-test-roster-misnumbered-answers-nil-for-the-daemons-numbers ()
  "The daemon's own numbering is in place, so nothing is misnumbered."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "one" (list (agent-repl-test-roster--row "a" "a" :ready)))
                                 (agent-repl-test-roster--space
                                  "two" (list (agent-repl-test-roster--row "b" "b" :ready)) t)
                                 (agent-repl-test-roster--space
                                  "three" (list (agent-repl-test-roster--row "c" "c" :ready)))))))
    ;; Act / Assert
    (should (null (agent-repl-roster--misnumbered (agent-repl-roster-walk roster))))))

;;;; ---- Opening a workspace opens its panels (owner ruling 2026-09-13, #6) ----

(defmacro agent-repl-test-roster--recording-arrivals (var &rest body)
  "Run BODY with every panel arrival appended to VAR as (WS ID), oldest first."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-repl--panels-open-on-arrival)
              (lambda (ws id) (setq ,var (append ,var (list (list ws id)))))))
     ,@body))

(ert-deftest agent-repl-test-roster-a-tab-born-after-startup-opens-its-panels ()
  "A row that becomes open with the editor watching opens that workspace's panels."
  ;; Arrange — the startup roster has already been delivered.
  (agent-repl-test-roster--with-editor
    (let ((agent-repl--panels-arrivals-armed t)
          seen)
      (agent-repl-test-roster--recording-arrivals seen
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (equal seen '(("one" "a")))))))

(ert-deftest agent-repl-test-roster-a-steady-state-push-opens-no-panels ()
  "A push whose rows are already tabbed — a plain switch — touches no panels."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl--panels-arrivals-armed t)
          (roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
          seen)
      (agent-repl-roster-apply roster)
      (agent-repl-test-roster--recording-arrivals seen
        ;; Act
        (agent-repl-roster-apply roster))
      ;; Assert
      (should-not seen))))

(ert-deftest agent-repl-test-roster-the-first-reconcile-arms-the-arrival-gate ()
  "The startup roster is what arms later arrivals; it opens no panels itself."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
    ;; Assert
    (should agent-repl--panels-arrivals-armed)))

(ert-deftest agent-repl-test-roster-panels-open-before-the-minted-landing ()
  "A created workspace's panels are open BEFORE the verb stands on it."
  ;; Arrange — a create whose answer beat the roster push, so its landing is
  ;; still pending when the tab arrives.
  (agent-repl-test-roster--with-editor
    (let ((agent-repl--panels-arrivals-armed t)
          (agent-repl-verbs--pending-landing nil)
          (agent-repl-verbs--pending-landing-dispatched-at nil)
          (agent-repl-verbs--pending-landing-lander nil)
          (agent-repl-host--editor-switches 0)
          (agent-repl-roster-update-functions
           (list #'agent-repl-verbs--pending-landing-fire))
          order)
      (agent-repl-verbs--pending-landing-register '(:id "a" :dir "/w/one") 0)
      (cl-letf (((symbol-function 'agent-repl--panels-open-on-arrival)
                 (lambda (_ws _id) (setq order (append order '(panels)))))
                ((symbol-function 'agent-repl-switch-to-project)
                 (lambda (_dir) (setq order (append order '(landing))))))
        ;; Act
        (agent-repl-roster-apply
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "repo" (list (agent-repl-test-roster--row "a" "one" :ready)))))))
      ;; Assert
      (should (equal order '(panels landing))))))

;;;; ---- Availability: a workspace opens only once the daemon has it ----

(defun agent-repl-test-roster--one-section (&rest rows)
  "Return a roster whose one repository section carries ROWS in order."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space "repo" rows))))

(ert-deftest agent-repl-test-roster-an-unavailable-row-opens ()
  "A failed bring-up still opens; its status arm draws the failure."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :start-failed :availability :unavailable)))
    ;; Assert
    (should (agent-repl--ws-by-ref-id "a"))))

(ert-deftest agent-repl-test-roster-a-tabbed-row-reported-pending-is-kept ()
  "A relaunched daemon re-reporting an open workspace pending tears nothing down."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :ready)))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :init :availability :pending)))
    ;; Assert
    (should (equal agent-repl-roster--tab-order '("one")))))

(ert-deftest agent-repl-test-roster-a-tabbed-pending-row-holds-nothing-after-it ()
  "An open workspace does not hold the rows after it, whatever it reports."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :ready)))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :init :availability :pending)
      (agent-repl-test-roster--row "b" "two" :ready)))
    ;; Assert
    (should (equal agent-repl-roster--tab-order '("one" "two")))))

(ert-deftest agent-repl-test-roster-a-resolved-row-opens-with-the-rows-it-held ()
  "The push that resolves the held row opens it and walks on."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :init :availability :pending)
      (agent-repl-test-roster--row "b" "two" :ready)))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :ready)
      (agent-repl-test-roster--row "b" "two" :ready)))
    ;; Assert
    (should (equal agent-repl-roster--tab-order '("one" "two")))))

;;;; ---- A collapsed repository's tabs are off the bar ----

(ert-deftest agent-repl-test-roster-walk-marks-a-collapsed-sections-rows ()
  "Each walked row says whether its repository is collapsed."
  (let ((walked (agent-repl-roster-walk
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "open" (list (agent-repl-test-roster--row "w1" "one" :ready)))
                                  (agent-repl-test-roster--space
                                   "shut" (list (agent-repl-test-roster--row "w2" "two" :ready)) t))))))
    ;; Each repository's untabbed lead is no folded tab, whatever its fold.
    (should (equal (mapcar (lambda (entry) (plist-get entry :collapsed)) walked) '(nil nil nil t)))))

(ert-deftest agent-repl-test-roster-reconcile-opens-no-tab-for-a-collapsed-repository ()
  "A collapsed repository's workspaces the user is not looking at get no tabs."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "open" (list (agent-repl-test-roster--row "w1" "one" :ready)))
                      (agent-repl-test-roster--space
                       "shut" (list (agent-repl-test-roster--row "w2" "two" :ready)) t)
                      (agent-repl-test-roster--space
                       "late" (list (agent-repl-test-roster--row "w3" "three" :ready))))))
    (should (equal (agent-repl-roster-tab-order) '("one" "three")))
    (should (equal (agent-repl-roster-drawn-tab-order) '("one" "three")))))

(ert-deftest agent-repl-test-roster-reconcile-draws-a-repository-again-once-expanded ()
  "The next push that expands the repository draws its tabs again."
  (agent-repl-test-roster--with-editor
    (let ((push (lambda (collapsed)
                  (agent-repl-roster-reconcile
                   (agent-repl-test-roster--roster
                    :spaces (list (agent-repl-test-roster--space
                                     "shut" (list (agent-repl-test-roster--row "w2" "two" :ready))
                                     collapsed)))))))
      (funcall push t)
      (funcall push nil)
      (should (equal (agent-repl-roster-drawn-tab-order) '("two"))))))

;;;; ---- A workspace the roster stops marking visible is closed here ----

(defun agent-repl-test-roster--fold-roster (folded)
  "A roster with w1 drawn and w2 in a repository FOLDED or not."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space
                    "open" (list (agent-repl-test-roster--row "w1" "one" :ready)))
                   (agent-repl-test-roster--space
                    "shut" (list (agent-repl-test-roster--row "w2" "two" :ready)) folded))))

(defmacro agent-repl-test-roster--recording-saves (&rest body)
  "Run BODY with each composer save before a teardown recorded into `saved'."
  `(let ((saved nil))
     (cl-letf (((symbol-function 'agent-repl--input-save-unsent)
                (lambda (ws) (push ws saved) 'saved)))
       ,@body)))

(ert-deftest agent-repl-test-roster-folding-a-held-workspace-closes-it-here ()
  "A fold that stops the daemon marking a workspace held kills its perspective."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     ;; Arrange
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
     ;; Act
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t))
     ;; Assert
     (should (member "two" agent-repl-test-roster--killed))
     (should-not (agent-repl--ws-by-ref-id "w2"))
     (should (equal (agent-repl-roster-tab-order) '("one"))))))

(ert-deftest agent-repl-test-roster-a-workspace-closed-here-saves-its-composer-first ()
  "The composer of a workspace closed here is saved as its history's unsent head."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     ;; Arrange
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
     ;; Act
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t))
     ;; Assert
     (should (equal saved '("two"))))))

(ert-deftest agent-repl-test-roster-a-workspace-folded-away-is-released ()
  "A workspace the roster still lists open is only released, not closed."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     ;; Arrange
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
     ;; Act
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t))
     ;; Assert
     (should (agent-repl--ws-get "two" :released)))))

(ert-deftest agent-repl-test-roster-a-workspace-closed-by-the-roster-is-not-released ()
  "A workspace whose row closed is torn down closed, not released."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     ;; Arrange
     (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
     ;; Act
     (agent-repl-roster-reconcile
      (agent-repl-test-roster--roster
       :spaces (list (agent-repl-test-roster--space
                        "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
       :finished (list (agent-repl-test-roster--row "w2" "two" :ready :finished t))))
     ;; Assert
     (should (member "two" agent-repl-test-roster--killed))
     (should-not (agent-repl--ws-get "two" :released)))))

(ert-deftest agent-repl-test-roster-a-failed-composer-save-still-closes-the-workspace ()
  "A save that signals is recorded at ERROR, and the teardown goes on."
  (agent-repl-test-roster--with-editor
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--input-save-unsent)
                 (lambda (_ws) (error "disk full")))
                ((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Arrange
        (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
        ;; Act
        (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t)))
      ;; Assert
      (should (member "two" agent-repl-test-roster--killed))
      (should (seq-some (lambda (line) (string-prefix-p "elisp.roster.tab-teardown-save-failed: ws=two error=disk full" line))
                        errors)))))

(ert-deftest agent-repl-test-roster-an-unfold-reopens-a-released-workspace-as-a-re-hold ()
  "A released workspace held again is no arrival: it opens no panels."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     (let ((agent-repl--panels-arrivals-armed t)
           (arrived nil))
       (cl-letf (((symbol-function 'agent-repl--panels-open-on-arrival) (lambda (ws _id) (push ws arrived))))
         ;; Arrange
         (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
         (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t))
         (setq arrived nil)
         ;; Act
         (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil)))
       ;; Assert
       (should (equal (agent-repl--ws-by-ref-id "w2") "two"))
       (should-not (member "two" arrived))
       (should-not (agent-repl--ws-get "two" :released))))))

(ert-deftest agent-repl-test-roster-a-reopened-closed-workspace-is-an-arrival ()
  "A workspace whose row closed and came back open is an arrival, as a new one is."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     (let ((agent-repl--panels-arrivals-armed t)
           (arrived nil))
       (cl-letf (((symbol-function 'agent-repl--panels-open-on-arrival) (lambda (ws _id) (push ws arrived))))
         ;; Arrange
         (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
         (agent-repl-roster-reconcile
          (agent-repl-test-roster--roster
           :spaces (list (agent-repl-test-roster--space
                            "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
           :finished (list (agent-repl-test-roster--row "w2" "two" :ready :finished t))))
         (setq arrived nil)
         ;; Act
         (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil)))
       ;; Assert
       (should (member "two" arrived))))))

(ert-deftest agent-repl-test-roster-listed-open-ids-name-every-open-and-backlogged-row-and-thread ()
  "The rows a roster lists open are its Open and backlogged rows and open threads, held or not."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--space
                                  "shut" (list (agent-repl-test-roster--row "w1" "one" :ready)) t))
                 :backlog (list (agent-repl-test-roster--row "w2" "two" :ready))
                 :finished (list (agent-repl-test-roster--row "w3" "three" :ready :finished t))
                 :threads '(("t1" . "why")))))
    ;; Act
    (let ((ids (agent-repl-roster--listed-open-ids roster)))
      ;; Assert
      (should (equal (sort (hash-table-keys ids) #'string<) '("lead-shut" "t1" "w1" "w2"))))))

;;;; ---- The daemon's tab numbers ----

(defun agent-repl-test-roster--three-with-a-fold ()
  "Reconcile tabs one, two and three, two in a collapsed repository."
  (agent-repl-roster-reconcile
   (agent-repl-test-roster--roster
    :spaces (list (agent-repl-test-roster--space
                     "open" (list (agent-repl-test-roster--row "w1" "one" :ready)))
                    (agent-repl-test-roster--space
                     "shut" (list (agent-repl-test-roster--row "w2" "two" :ready)) t)
                    (agent-repl-test-roster--space
                     "late" (list (agent-repl-test-roster--row "w3" "three" :ready)))))))

(ert-deftest agent-repl-test-roster-reconcile-records-the-daemons-tab-numbers ()
  "Every numbered tab carries the number the daemon gives it."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-test-roster--three-with-a-fold)
    ;; Assert
    (should (equal (mapcar #'agent-repl-roster-tab-number-of '("one" "three")) '(1 2)))))

(ert-deftest agent-repl-test-roster-a-folded-tab-has-no-number ()
  "A tab of a collapsed repository has no number."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-test-roster--three-with-a-fold)
    ;; Assert
    (should-not (agent-repl-roster-tab-number-of "two"))))

(ert-deftest agent-repl-test-roster-a-backlogged-workspaces-tab-has-no-number ()
  "A backlogged workspace's undrawn tab has no number."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "w1" "one" :ready))))
      :backlog (list (agent-repl-test-roster--row "w2" "two" :ready))))
    ;; Assert
    (should-not (agent-repl-roster-tab-number-of "two"))))

(ert-deftest agent-repl-test-roster-numbered-tab-names-the-tab-at-a-number ()
  "The tab at a daemon number is found by that number."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-test-roster--three-with-a-fold)
    ;; Assert
    (should (equal (agent-repl-roster-numbered-tab 2) "three"))))

(ert-deftest agent-repl-test-roster-numbered-tab-is-nil-past-the-last-number ()
  "No tab answers a number the daemon gave no tab."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-test-roster--three-with-a-fold)
    ;; Assert
    (should-not (agent-repl-roster-numbered-tab 3))))

(ert-deftest agent-repl-test-roster-the-next-push-replaces-the-tab-numbers ()
  "A tab's number is the latest push's, and a tab gone from it has none."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-test-roster--three-with-a-fold)
    ;; Act
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "w3" "three" :ready)))
    ;; Assert
    (should (equal (list (agent-repl-roster-tab-number-of "three")
                         (agent-repl-roster-tab-number-of "one"))
                   '(1 nil)))))

(ert-deftest agent-repl-test-roster-drawn-tab-numbers-are-the-daemons ()
  "The bar paints each drawn tab the daemon's number, a held tab's gap kept."
  (let ((agent-repl-roster--tab-numbers '(("one" . 1) ("held" . 2) ("three" . 3))))
    (should (equal (agent-repl-roster-drawn-tab-numbers '("one" "three")) '(1 3)))))

(ert-deftest agent-repl-test-roster-drawn-tab-numbers-before-any-number-are-places ()
  "A pre-roster boot paints each tab its 1-based place."
  (let ((agent-repl-roster--tab-numbers nil))
    (should (equal (agent-repl-roster-drawn-tab-numbers '("x" "y")) '(1 2)))))

(ert-deftest agent-repl-test-roster-a-drawn-tab-with-no-number-is-an-error ()
  "A drawn tab the daemon numbered nothing breaks the bar's numbering loudly."
  (let ((agent-repl-roster--tab-numbers '(("one" . 1))))
    (should-error (agent-repl-roster-drawn-tab-numbers '("one" "stray")))))

;;;; ---- Narrowed number keys: an unnumbered tab is drawn with no number ----

(defun agent-repl-test-roster--narrow (roster ids)
  "Narrow ROSTER's number keys to the rows IDS, as the daemon numbers a narrowed space.
Every NUMBERED open row whose id is in IDS is renumbered from 1 in the
walk's order, and every other numbered row turns UNNUMBERED: drawn, with
no number (`frontend.v1.RosterOpenRowTab.unnumbered').  Folded and
untabbed rows keep their arms.  Answers ROSTER."
  (let ((next 0))
    (cl-labels ((visit (open)
                  (when (eq (plist-get (plist-get (plist-get open :tab) :tab) :arm) :numbered)
                    (plist-put open :tab
                               (list :tab (if (member (agent-repl-roster-row-id (plist-get open :row)) ids)
                                              (list :arm :numbered :value (list :number (cl-incf next)))
                                            (list :arm :unnumbered :value nil)))))
                  (mapc #'visit (agent-repl-roster-row-kin open))))
      (mapc #'visit (agent-repl-roster-spaces roster))))
  roster)

(defun agent-repl-test-roster--narrowed-three ()
  "A roster of tabs one, two and three in one repository, the keys narrowed to two and three."
  (agent-repl-test-roster--narrow
   (agent-repl-test-roster--one-section
    (agent-repl-test-roster--row "w1" "one" :ready)
    (agent-repl-test-roster--row "w2" "two" :ready)
    (agent-repl-test-roster--row "w3" "three" :ready))
   '("w2" "w3")))

(ert-deftest agent-repl-test-roster-tab-number-of-an-unnumbered-tab-is-nil ()
  "An unnumbered tab is drawn at no number."
  ;; Act / Assert
  (should (null (agent-repl-roster-tab-number (list :tab (list :arm :unnumbered :value nil))))))

(ert-deftest agent-repl-test-roster-tab-unnumbered-p-answers-only-the-unnumbered-arm ()
  "Only the unnumbered arm reads as drawn without a number."
  ;; Act
  (let ((answers (mapcar (lambda (arm)
                           (and (agent-repl-roster-tab-unnumbered-p
                                 (list :tab (list :arm arm :value (and (eq arm :numbered) '(:number 1)))))
                                t))
                         '(:numbered :unnumbered :folded :untabbed))))
    ;; Assert
    (should (equal answers '(nil t nil nil)))))

(ert-deftest agent-repl-test-roster-walk-keeps-an-unnumbered-row-on-the-bar ()
  "A row outside the narrowed space is walked ON the bar, not collapsed."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--narrowed-three)))
    ;; Act
    (let ((walked (mapcar (lambda (e) (list (agent-repl-roster-row-id (plist-get e :row))
                                            (agent-repl-roster-tab-number (plist-get e :tab))
                                            (plist-get e :collapsed)))
                          (cdr (agent-repl-roster-walk roster)))))
      ;; Assert
      (should (equal walked '(("w1" nil nil) ("w2" 1 nil) ("w3" 2 nil)))))))

(ert-deftest agent-repl-test-roster-walk-refuses-an-unknown-tab-arm ()
  "An open row whose tab arm this editor does not know is signalled, never placed."
  ;; Arrange
  (let* ((roster (agent-repl-test-roster--one-section
                  (agent-repl-test-roster--row "w1" "one" :ready)))
         (row (car (plist-get (car (agent-repl-roster-spaces roster)) :children)))
         (errors nil))
    (plist-put row :tab (list :tab (list :arm :pinned :value nil)))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      ;; Act / Assert
      (should-error (agent-repl-roster-walk roster))
      (should (member "elisp.roster.unknown-tab-arm: id=w1 arm=:pinned" errors)))))

(ert-deftest agent-repl-test-roster-misnumbered-counts-only-numbered-tabs ()
  "A narrowed numbering, 1 and 2 after an unnumbered tab, is in place."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--narrowed-three)))
    ;; Act / Assert
    (should (null (agent-repl-roster--misnumbered (agent-repl-roster-walk roster))))))

(ert-deftest agent-repl-test-roster-misnumbered-catches-a-narrowed-number-counting-the-unnumbered ()
  "A narrowed member numbered as though the unnumbered tab counted is misnumbered."
  ;; Arrange
  (let* ((roster (agent-repl-test-roster--narrowed-three))
         (second (cadr (plist-get (car (agent-repl-roster-spaces roster)) :children))))
    (plist-put second :tab (list :tab (list :arm :numbered :value (list :number 2))))
    ;; Act
    (let ((found (agent-repl-roster--misnumbered (agent-repl-roster-walk roster))))
      ;; Assert
      (should (equal (agent-repl-roster-row-id (plist-get found :row)) "w2")))))

(ert-deftest agent-repl-test-roster-desired-tabs-mark-an-unnumbered-row-drawn-without-a-number ()
  "An unnumbered row's tab is asked for on the bar, numberless and marked unnumbered."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--narrowed-three)))
    ;; Act
    (let ((tabs (mapcar (lambda (tab) (list (plist-get tab :id) (plist-get tab :number)
                                            (plist-get tab :unnumbered) (plist-get tab :collapsed)))
                        (agent-repl-roster-desired-tabs roster))))
      ;; Assert
      (should (equal tabs '(("w1" nil t nil) ("w2" 1 nil nil) ("w3" 2 nil nil)))))))

(ert-deftest agent-repl-test-roster-reconcile-draws-an-unnumbered-tab ()
  "A narrowed push keeps the unnumbered tab on the drawn bar (B24)."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--narrowed-three))
    ;; Assert
    (should (equal (agent-repl-roster-drawn-tab-order) '("one" "two" "three")))))

(ert-deftest agent-repl-test-roster-reconcile-records-the-unnumbered-tabs ()
  "A narrowed push records its unnumbered tabs, and numbers only the narrowed members."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--narrowed-three))
    ;; Assert
    (should (equal (list agent-repl-roster--unnumbered-tabs agent-repl-roster--tab-numbers)
                   '(("one") (("two" . 1) ("three" . 2)))))))

(ert-deftest agent-repl-test-roster-narrowed-numbered-tab-names-the-member-at-one ()
  "With the keys narrowed to two and three, number 1 names two, not the unnumbered one."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--narrowed-three))
    ;; Assert
    (should (equal (agent-repl-roster-numbered-tab 1) "two"))))

(ert-deftest agent-repl-test-roster-narrowed-numbered-tab-is-nil-past-the-narrowed-members ()
  "No number reaches past the narrowed space's members, though more tabs are drawn."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--narrowed-three))
    ;; Assert
    (should-not (agent-repl-roster-numbered-tab 3))))

(ert-deftest agent-repl-test-roster-drawn-tab-numbers-leave-an-unnumbered-tab-nil ()
  "The bar paints a drawn unnumbered tab no number, and every other its own."
  ;; Arrange
  (let ((agent-repl-roster--tab-numbers '(("two" . 1) ("three" . 2)))
        (agent-repl-roster--unnumbered-tabs '("one")))
    ;; Act / Assert
    (should (equal (agent-repl-roster-drawn-tab-numbers '("one" "two" "three")) '(nil 1 2)))))

(ert-deftest agent-repl-test-roster-drawn-tab-numbers-still-refuse-a-stray-beside-unnumbered ()
  "A drawn tab neither numbered nor unnumbered is still an error while the keys are narrowed."
  ;; Arrange
  (let ((agent-repl-roster--tab-numbers '(("two" . 1)))
        (agent-repl-roster--unnumbered-tabs '("one")))
    ;; Act / Assert
    (should-error (agent-repl-roster-drawn-tab-numbers '("one" "two" "stray")))))

;;;; ---- A backlogged workspace's tab is off the bar ----

(ert-deftest agent-repl-test-roster-walk-marks-every-backlogged-row-collapsed ()
  "Every row of the backlog walks as collapsed.
Its own fold is EXPANDED here: that fold is the sidebar's, never the bar's."
  (let ((walked (agent-repl-roster-walk
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
                  :backlog (list (agent-repl-test-roster--row "w2" "two" :ready)
                                 (agent-repl-test-roster--row "w3" "three" :ready))))))
    ;; The repository's untabbed lead is no folded tab.
    (should (equal (mapcar (lambda (entry) (plist-get entry :collapsed)) walked) '(nil nil t t)))))

(ert-deftest agent-repl-test-roster-walk-puts-the-backlog-before-the-closed-stream ()
  "The walk is repositories, then backlogged, then the closed stream."
  (let ((walked (agent-repl-roster-walk
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
                  :backlog (list (agent-repl-test-roster--row "w2" "two" :ready))
                  :finished (list (agent-repl-test-roster--row "w3" "three" :ready :finished t))))))
    (should (equal (mapcar (lambda (entry) (agent-repl-roster-row-id (plist-get entry :row))) walked)
                   '("lead-open" "w1" "w2" "w3")))))

(ert-deftest agent-repl-test-roster-reconcile-opens-no-tab-for-a-backlogged-workspace ()
  "A backlogged workspace the user is not looking at gets no tab, and the numbering closes up."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "repo" (list (agent-repl-test-roster--row "w1" "one" :ready)
                                    (agent-repl-test-roster--row "w3" "three" :ready))))
      :backlog (list (agent-repl-test-roster--row "w2" "two" :ready))))
    (should-not (member "two" (agent-repl-roster-tab-order)))
    (should (equal (agent-repl-roster-drawn-tab-order) '("one" "three")))))

(ert-deftest agent-repl-test-roster-reconcile-draws-a-workspace-again-once-shown ()
  "The next push that moves the workspace back into its repository draws its tab."
  (agent-repl-test-roster--with-editor
    (let ((one (agent-repl-test-roster--row "w1" "one" :ready))
          (two (agent-repl-test-roster--row "w2" "two" :ready)))
      (agent-repl-roster-reconcile
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space "repo" (list one)))
        :backlog (list two)))
      (agent-repl-roster-reconcile
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space "repo" (list one two)))))
      (should (equal (agent-repl-roster-drawn-tab-order) '("one" "two"))))))

;;;; ---- One row, indexed ahead of the next push ----

(ert-deftest agent-repl-test-roster-row-of-id-answers-every-listed-row-held-or-not ()
  "A row is found by its id whether this editor holds it or not."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply (agent-repl-test-roster--fold-roster t))
    ;; Act / Assert
    (should (equal (agent-repl-roster-row-id (agent-repl-roster-row-of-id "w2")) "w2"))
    (should-not (agent-repl-roster-row-of-id "w-unknown"))))

(ert-deftest agent-repl-test-roster-note-row-indexes-a-newer-row ()
  "A row from a revision past the roster held is indexed under its id."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((row (agent-repl-test-roster--row "a" "one" :thinking))
          (agent-repl-roster-view '(:revision 4)))
      ;; Act
      (agent-repl-roster-note-row row 5)
      ;; Assert
      (should (eq (gethash "a" agent-repl-roster--rows-by-id) row)))))

(ert-deftest agent-repl-test-roster-note-row-keeps-a-row-no-newer-than-the-roster ()
  "A row from a revision the held roster already reached is kept out."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((held (agent-repl-test-roster--row "a" "one" :done))
          (stale (agent-repl-test-roster--row "a" "one" :thinking))
          (agent-repl-roster-view '(:revision 5)))
      (puthash "a" held agent-repl-roster--rows-by-id)
      ;; Act
      (agent-repl-roster-note-row stale 5)
      ;; Assert
      (should (eq (gethash "a" agent-repl-roster--rows-by-id) held)))))

;;;; ---- A fresh tab is held until the daemon answers it open ----

(defmacro agent-repl-test-roster--opens-unanswered (&rest body)
  "Run BODY inside `agent-repl-test-roster--with-editor' with opens left unanswered.
Every request is recorded in `asked' as its list of ref ids."
  (declare (indent 0))
  `(agent-repl-test-roster--with-editor
     (let* ((asked nil)
            (agent-repl-open-tabs-sender
             (lambda (workspaces _on-frame _on-close)
               (push (mapcar (lambda (w) (plist-get (plist-get w :workspace) :id)) workspaces)
                     asked)
               #'ignore)))
       (ignore asked)
       ,@body)))

(ert-deftest agent-repl-test-roster-a-fresh-row-is-made-but-its-tab-held ()
  "A fresh row's workspace is created at once, but its tab is not drawn."
  (agent-repl-test-roster--opens-unanswered
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section (agent-repl-test-roster--row "a" "one" :ready)))
    ;; Assert
    (should (equal (list (agent-repl--ws-by-ref-id "a") agent-repl-roster--tab-order)
                   '("one" nil)))))

(ert-deftest agent-repl-test-roster-a-walk-asks-for-every-fresh-row-at-once ()
  "Every fresh row is asked open in one request, a pending one included."
  (agent-repl-test-roster--opens-unanswered
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :init :availability :pending)
      (agent-repl-test-roster--row "b" "two" :ready)))
    ;; Assert
    (should (equal asked '(("a" "b"))))))

(ert-deftest agent-repl-test-roster-a-tab-answered-open-is-drawn ()
  "A tab answered open is drawn once the order is re-derived."
  (agent-repl-test-roster--opens-unanswered
    ;; Arrange
    (agent-repl-roster-apply
     (agent-repl-test-roster--one-section
      (agent-repl-test-roster--row "a" "one" :ready)
      (agent-repl-test-roster--row "b" "two" :ready)))
    ;; Act
    (puthash "a" 'open agent-repl-open-tabs--state)
    (agent-repl-roster-refresh-order)
    ;; Assert
    (should (equal agent-repl-roster--tab-order '("one")))))

(ert-deftest agent-repl-test-roster-a-current-naming-a-held-tab-switches-nowhere ()
  "The selection cannot land on a tab not yet answered open."
  (agent-repl-test-roster--opens-unanswered
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "r" (list (agent-repl-test-roster--row "a" "one" :ready))))
      :current "a"))
    ;; Assert
    (should (null agent-repl-test-roster--switched))))

(ert-deftest agent-repl-test-roster-a-current-naming-an-opened-tab-is-followed ()
  "Once the tab is answered open, the same current is followed."
  (agent-repl-test-roster--opens-unanswered
    ;; Arrange
    (agent-repl-roster-apply
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "r" (list (agent-repl-test-roster--row "a" "one" :ready))))
      :current "a"))
    (puthash "a" 'open agent-repl-open-tabs--state)
    ;; Act
    (agent-repl-roster-apply-current)
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("one")))))

;;; The tab's drawn status, on the record

(defmacro agent-repl-test-roster--recording-drawn-statuses (var &rest body)
  "Run BODY with VAR bound to the elisp.roster.drawn-status INFO records, oldest first.
Each element is (WS LINE)."
  (declare (indent 1))
  `(let ((,var nil))
     (cl-letf (((symbol-function 'agent-repl--emit-info)
                (lambda (ws fmt &rest args)
                  (let ((line (agent-repl-log-site-render fmt args)))
                    (when (string-prefix-p "elisp.roster.drawn-status:" line)
                      (setq ,var (append ,var (list (list ws line)))))))))
       ,@body)))

(defun agent-repl-test-roster--drawn-of (drawn id)
  "Return the DRAWN records (`agent-repl-test-roster--recording-drawn-statuses') of row ID.
The repository's lead is a row too, and records its own."
  (seq-filter (lambda (record) (string-match-p (format " id=%s " (regexp-quote id)) (cadr record)))
              drawn))

(ert-deftest agent-repl-test-roster-a-first-sighting-records-the-drawn-status ()
  "The first arm a row draws is on the record, as moving from nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-drawn-statuses drawn
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal (mapcar #'cadr (agent-repl-test-roster--drawn-of drawn "a"))
                     '("elisp.roster.drawn-status: id=a from=nil to=:ready"))))))

(ert-deftest agent-repl-test-roster-a-changed-arm-records-the-drawn-status ()
  "A row whose arm moved records the new arm beside the one it replaced."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-drawn-statuses drawn
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :thinking))))))
      ;; Assert
      (should (equal (cadr (car (last drawn)))
                     "elisp.roster.drawn-status: id=a from=:ready to=:thinking")))))

(ert-deftest agent-repl-test-roster-a-restated-arm-records-no-drawn-status ()
  "A re-push restating the same arm draws nothing new and records nothing."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-drawn-statuses drawn
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (= (length (agent-repl-test-roster--drawn-of drawn "a")) 1)))))

(ert-deftest agent-repl-test-roster-the-drawn-status-is-recorded-on-the-tabs-workspace ()
  "The record goes to the tab's own workspace sink, not the central one."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-drawn-statuses drawn
      ;; Act
      (agent-repl-roster-apply
       (agent-repl-test-roster--roster
        :spaces (list (agent-repl-test-roster--space
                         "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))))
      ;; Assert
      (should (equal (car (car (agent-repl-test-roster--drawn-of drawn "a"))) "one")))))

;;;; ---- Reading the switcher's facts off a row ----

(ert-deftest agent-repl-test-roster-row-finished-at-reads-every-cause ()
  "A recorded finish states its instant whoever finished it."
  ;; Arrange / Act / Assert
  (dolist (arm '(:user :agent :merge :daemon))
    (should (equal (agent-repl-roster-row-finished-at
                    (list :finish (list :at-ms 42 :by (list :arm arm :value nil))))
                   42))))

(ert-deftest agent-repl-test-roster-row-finished-at-of-an-unrecorded-finish-is-nil ()
  "A finish with no record states no instant."
  ;; Arrange / Act / Assert
  (should-not (agent-repl-roster-row-finished-at '(:finish nil))))

(ert-deftest agent-repl-test-roster-row-finished-by-reads-the-cause ()
  "A recorded finish names who finished it."
  ;; Arrange / Act / Assert
  (should (eq (agent-repl-roster-row-finished-by
               '(:finish (:at-ms 42 :by (:arm :daemon :value nil))))
              :daemon)))

(ert-deftest agent-repl-test-roster-row-finished-by-of-an-unrecorded-finish-is-nil ()
  "A finish with no record names no cause."
  ;; Arrange / Act / Assert
  (should-not (agent-repl-roster-row-finished-by '(:finish nil))))

(ert-deftest agent-repl-test-roster-row-finished-by-user-at-reads-a-users-finish ()
  "A user's finish answers its instant."
  (should (equal (agent-repl-roster-row-finished-by-user-at
                  '(:finish (:at-ms 42 :by (:arm :user :value nil))))
                 42)))

(ert-deftest agent-repl-test-roster-row-finished-by-user-at-ignores-every-other-cause ()
  "A finish the user did not make answers nil."
  (dolist (arm '(:agent :merge :daemon))
    (should-not (agent-repl-roster-row-finished-by-user-at
                 (list :finish (list :at-ms 42 :by (list :arm arm :value nil)))))))

(ert-deftest agent-repl-test-roster-row-finished-by-user-at-of-an-unrecorded-finish-is-nil ()
  "A row with no finish record answers nil."
  (should-not (agent-repl-roster-row-finished-by-user-at '(:finish nil))))

(ert-deftest agent-repl-test-roster-row-merged-at-reads-the-merged-arm ()
  "A merged row's when-column carries when its merge landed."
  (should (equal (agent-repl-roster-row-merged-at
                  '(:when (:arm :merged :value (:at-ms 7))))
                 7)))

(ert-deftest agent-repl-test-roster-row-merged-at-of-an-unmerged-row-is-nil ()
  "Any other when-arm answers nil."
  (should-not (agent-repl-roster-row-merged-at
               '(:when (:arm :backlogged :value (:at-ms 7 :cache nil))))))

(ert-deftest agent-repl-test-roster-row-summary-reads-the-detail ()
  "The summary accessor reads the detail's summary text."
  (should (equal (agent-repl-roster-row-summary '(:detail (:summary (:text "fix it")))) "fix it")))

(ert-deftest agent-repl-test-roster-row-summary-absent-is-nil ()
  "A row whose detail states no summary, or a missing row, has none."
  (should-not (agent-repl-roster-row-summary '(:detail (:summary nil))))
  (should-not (agent-repl-roster-row-summary nil)))

(ert-deftest agent-repl-test-roster-row-repository-name-reads-the-row-field ()
  "A row's repository name is its own `RosterRow.repository' name."
  (should (equal (agent-repl-roster-row-repository-name
                  '(:repository (:name "explanation-engine")))
                 "explanation-engine")))

(ert-deftest agent-repl-test-roster-row-repository-name-nil-when-unstated ()
  "A row stating no repository, or no row at all, has no repository name."
  (should-not (agent-repl-roster-row-repository-name '(:repository nil)))
  (should-not (agent-repl-roster-row-repository-name nil)))

(ert-deftest agent-repl-test-roster-row-commit-count-reads-the-detail ()
  "The detail panel's count is the row's commit count, zero included."
  (should (equal (agent-repl-roster-row-commit-count '(:detail (:commits (:count 0)))) 0))
  (should (equal (agent-repl-roster-row-commit-count '(:detail (:commits (:count 3)))) 3))
  (should-not (agent-repl-roster-row-commit-count '(:detail (:commits nil)))))

(ert-deftest agent-repl-test-roster-row-instant-ms-reads-a-durable-instant ()
  "The one instant reader answers a row's `:at-ms', nil without the field."
  (should (equal (agent-repl-roster-row-instant-ms '(:last-turn-ended (:at-ms 9)) :last-turn-ended) 9))
  (should-not (agent-repl-roster-row-instant-ms '(:last-turn-ended nil) :last-turn-ended))
  (should-not (agent-repl-roster-row-instant-ms nil :last-selected)))

(ert-deftest agent-repl-test-roster-workspace-instants-go-through-the-row-reader ()
  "Every per-workspace instant accessor reads through the one row reader."
  ;; Arrange
  (let ((row '(:last-selected (:at-ms 11) :last-turn-ended (:at-ms 22)))
        (read nil))
    (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) row))
              ((symbol-function 'agent-repl-roster-row-instant-ms)
               (lambda (r field) (push field read) (plist-get (plist-get r field) :at-ms))))
      ;; Act
      (agent-repl-roster-last-selected-ms "w")
      (agent-repl-roster-last-turn-ended-ms "w")
      ;; Assert
      (should (equal read '(:last-turn-ended :last-selected))))))

(ert-deftest agent-repl-test-roster-move-frame-switches-as-a-follow-and-lands-in-the-input ()
  "The frame moves bound as a follow, so the activation is never counted as
a second switch, and lands in the destination's input window."
  ;; Arrange
  (let (switched-following landed)
    (cl-letf (((symbol-function 'agent-repl--ws-switch)
               (lambda (_ws) (setq switched-following agent-repl-roster-following)))
              ((symbol-function 'agent-repl--maybe-autoselect-input)
               (lambda (ws) (setq landed ws))))
      ;; Act
      (agent-repl-roster-move-frame "alpha")
      ;; Assert
      (should (equal (list switched-following landed) '(t "alpha"))))))

;;;; ---- A selection the frame cannot show is rolled back ----

(defmacro agent-repl-test-roster--unshowable (missing &rest body)
  "Run BODY in the editor fixture on \"one\", the roster selecting \"two\".
MISSING non-nil makes \"two\" a tab with no perspective behind it.  Each
rollback is recorded into `rollbacks' as (SHOWN UNSHOWN-ID CAUSE), and each
ERROR record into `errors'."
  (declare (indent 1))
  `(agent-repl-test-roster--with-editor
     (let ((rollbacks nil)
           (errors nil))
       (setq agent-repl-test-roster--current-name "one")
       (cl-letf (((symbol-function 'agent-repl--ws-system-available-p) (lambda () t))
                 ((symbol-function 'agent-repl--ws-persp-exists-p)
                  (lambda (ws) (not (and ,missing (equal ws "two")))))
                 ((symbol-function 'agent-repl-host-ref)
                  (lambda (ws) (agent-repl--ws-get ws :ref)))
                 ((symbol-function 'agent-repl-host-roll-back-selection)
                  (lambda (shown unshown cause)
                    (push (list shown (plist-get unshown :id) cause) rollbacks)))
                 ((symbol-function 'agent-repl--emit-error)
                  (agent-repl-test--record-into errors)))
         ,@body))))

(ert-deftest agent-repl-test-roster-a-selection-with-no-perspective-is-rolled-back ()
  "The roster selects a tab with no perspective: the frame stays, and the
daemon's selection is rolled back onto the workspace the frame shows."
  (agent-repl-test-roster--unshowable t
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should-not agent-repl-test-roster--switched)
    (should (equal rollbacks '(("one" "b" (:arm :no-perspective)))))))

(ert-deftest agent-repl-test-roster-a-selection-whose-switch-signals-is-rolled-back ()
  "A switch that signals rolls the selection back with the error's text."
  (agent-repl-test-roster--unshowable nil
    (cl-letf (((symbol-function 'agent-repl--ws-switch)
               (lambda (&rest _) (error "two is not an available workspace"))))
      ;; Act
      (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b")))
    ;; Assert
    (should (equal rollbacks '(("one" "b" (:arm :switch-failed
                                          :value (:error "two is not an available workspace"))))))))

(ert-deftest agent-repl-test-roster-a-rolled-back-selection-is-recorded-once-with-both-ids ()
  "The failure is one ERROR record naming both workspaces and both ids, and
a later push still naming it adds no second record or rollback."
  (agent-repl-test-roster--unshowable t
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal (seq-filter (lambda (line) (string-prefix-p "elisp.roster.selection-rolled-back" line)) errors)
                   '("elisp.roster.selection-rolled-back: ws=two id=b shown=one shown-id=a cause=(:arm :no-perspective)")))
    (should (= (length rollbacks) 1))))

(ert-deftest agent-repl-test-roster-a-push-selecting-an-unshowable-workspace-still-applies-whole ()
  "One bad row never drops the push: the update hook still sees the roster."
  (agent-repl-test-roster--unshowable t
    (let ((seen nil)
          (roster (agent-repl-test-roster--two-tabs "b")))
      (add-hook 'agent-repl-roster-update-functions (lambda (r) (setq seen r)))
      ;; Act
      (let ((order (agent-repl-roster-apply roster)))
        ;; Assert
        (should (equal order '("one" "two")))
        (should (eq seen roster))))))

(ert-deftest agent-repl-test-roster-move-frame-answers-whether-the-frame-moved ()
  "The move answers t when the frame shows the workspace, nil when it rolled back."
  (agent-repl-test-roster--unshowable t
    ;; Act + Assert
    (should (eq (agent-repl-roster-move-frame "one") t))
    (should-not (agent-repl-roster-move-frame "two"))))

;;;; ---- An answered selection is never moved back by a roster from before it ----

(defun agent-repl-test-roster--at-revision (roster revision)
  "ROSTER with its revision set to REVISION."
  (plist-put (copy-sequence roster) :revision revision))

(ert-deftest agent-repl-test-roster-a-roster-from-before-the-answered-selection-is-not-followed ()
  "The selection answered at revision 7 holds: a roster at 6 naming the
workspace the user left is deferred, so the frame stays where Emacs moved
it (2026-10-16: it went back, then forward, on every switch)."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 7))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--at-revision (agent-repl-test-roster--two-tabs "a") 6))
    ;; Assert
    (should (null agent-repl-test-roster--switched))
    (should (equal agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 7)))))

(ert-deftest agent-repl-test-roster-the-roster-carrying-the-answered-selection-releases-it ()
  "A roster at the answered revision releases the selection and is judged
as any roster is."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 7))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--at-revision (agent-repl-test-roster--two-tabs "b") 7))
    ;; Assert
    (should (null agent-repl-host--confirming))
    (should (null agent-repl-test-roster--switched))))

(ert-deftest agent-repl-test-roster-a-later-roster-naming-another-workspace-is-followed ()
  "Once released, a roster past the answered revision that names another
workspace is the daemon's newer word, and is followed."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 7))
    ;; Act
    (agent-repl-roster-apply
     (agent-repl-test-roster--at-revision (agent-repl-test-roster--two-tabs "a") 8))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("one")))))

(ert-deftest agent-repl-test-roster-a-closed-stream-ends-the-wait-for-an-answered-selection ()
  "The next daemon's revisions start afresh, so the wait ends with the stream."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 7))
    ;; Act
    (agent-repl-roster-on-close '(:cancelled))
    ;; Assert
    (should (null agent-repl-host--confirming))))

;;;; ---- Only the standing stream's view is the daemon's word ----

(ert-deftest agent-repl-test-roster-held-revision-is-nil-before-any-view ()
  "No view held, no revision to judge by."
  (agent-repl-test-roster--with-editor
    (should (null (agent-repl-roster--held-revision)))))

(ert-deftest agent-repl-test-roster-held-revision-is-nil-with-no-stream-standing ()
  "A view whose stream ended carries no revision of the live daemon."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (setq agent-repl-roster-view '(:revision 9)
          agent-repl-roster--stream nil)
    ;; Act + Assert
    (should (null (agent-repl-roster--held-revision)))))

(ert-deftest agent-repl-test-roster-held-revision-is-nil-for-another-streams-view ()
  "A view a replaced stream served is another daemon's count."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (setq agent-repl-roster-view '(:revision 9)
          agent-repl-roster--view-stream 'old-stream)
    ;; Act + Assert
    (should (null (agent-repl-roster--held-revision)))))

(ert-deftest agent-repl-test-roster-held-revision-is-the-standing-streams-view-revision ()
  "The standing stream's view answers its revision."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (setq agent-repl-roster-view '(:revision 9))
    ;; Act + Assert
    (should (equal (agent-repl-roster--held-revision) 9))))

(ert-deftest agent-repl-test-roster-held-revision-is-zero-for-a-view-with-no-revision ()
  "proto3 omits a zero revision, so a served view without one is at 0."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (setq agent-repl-roster-view '(:repository nil))
    ;; Act + Assert
    (should (equal (agent-repl-roster--held-revision) 0))))

(ert-deftest agent-repl-test-roster-apply-records-the-stream-that-served-the-view ()
  "A push applied from a named stream marks the view as that stream's."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a") 'old-stream)
    ;; Assert
    (should (eq agent-repl-roster--view-stream 'old-stream))))

(ert-deftest agent-repl-test-roster-apply-without-a-stream-records-the-standing-one ()
  "A push applied with no stream named is the standing stream's."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (setq agent-repl-roster--view-stream nil)
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
    ;; Assert
    (should (eq agent-repl-roster--view-stream 'agent-repl-test-roster--standing-stream))))

(ert-deftest agent-repl-test-roster-on-push-applies-the-roster-as-its-streams ()
  "The push handler hands its stream to the apply."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-on-push (list :arm :streams
                                     :value (agent-repl-test-roster--push
                                             (agent-repl-test-roster--two-tabs "a") 1))
                               'old-stream)
    ;; Assert
    (should (eq agent-repl-roster--view-stream 'old-stream))))

(ert-deftest agent-repl-test-roster-a-replaced-streams-view-does-not-release-an-answered-selection ()
  "2026-10-20: a rollout's daemon pushed a field Emacs refused, so the old
daemon's view stood, at a revision past the new daemon's.  It released the
selection the new daemon answered at revision 3."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 3)
          agent-repl-roster-view (agent-repl-test-roster--at-revision
                                  (agent-repl-test-roster--two-tabs "a") 50)
          agent-repl-roster--view-stream 'old-stream)
    ;; Act
    (agent-repl-roster-apply-current)
    ;; Assert
    (should (equal agent-repl-host--confirming (cons '(:id "b" :dir "/w/b") 3)))))

(ert-deftest agent-repl-test-roster-a-replaced-streams-current-is-not-followed ()
  "The old daemon's `current' does not move the frame back to the
workspace the user left."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-roster-view (agent-repl-test-roster--at-revision
                                  (agent-repl-test-roster--two-tabs "a") 50)
          agent-repl-roster--view-stream 'old-stream)
    ;; Act
    (agent-repl-roster-apply-current)
    ;; Assert
    (should (null agent-repl-test-roster--switched))))

(ert-deftest agent-repl-test-roster-a-replaced-streams-current-is-recorded-at-info ()
  "The ignored `current' is said, so the frame staying put is visible."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "two"
          agent-repl-roster-view (agent-repl-test-roster--two-tabs "a")
          agent-repl-roster--view-stream 'old-stream)
    (let ((logged nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info)
                 (agent-repl-test--record-into logged)))
        ;; Act
        (agent-repl-roster-apply-current))
      ;; Assert
      (should (cl-find-if (lambda (line) (string-prefix-p "elisp.roster.current: unserved id=a" line))
                          logged)))))

(ert-deftest agent-repl-test-roster-the-standing-streams-first-push-is-followed ()
  "The new stream's first accepted push replaces the kept view and is
judged as any roster is."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (setq agent-repl-test-roster--current-name "one"
          agent-repl-roster-view (agent-repl-test-roster--two-tabs "a")
          agent-repl-roster--view-stream 'old-stream)
    ;; Act
    (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "b"))
    ;; Assert
    (should (equal agent-repl-test-roster--switched '("two")))))

(ert-deftest agent-repl-test-roster-note-row-indexes-a-row-over-a-replaced-streams-view ()
  "An answer row is not kept out by another daemon's higher revision."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((row (agent-repl-test-roster--row "a" "one" :thinking)))
      (setq agent-repl-roster-view '(:revision 50)
            agent-repl-roster--view-stream 'old-stream)
      ;; Act
      (agent-repl-roster-note-row row 3)
      ;; Assert
      (should (eq (gethash "a" agent-repl-roster--rows-by-id) row)))))

;;;; ---- The streams: one push, four streams ----

(defun agent-repl-test-roster--split (workspaces)
  "Return `(TREE . ROWS)' for the joined WORKSPACES tree, as the wire carries it.
TREE is a copy of WORKSPACES whose open and backlogged rows carry their
identity alone, and ROWS are the whole rows, in the tree\='s order."
  (let* ((tree (copy-tree workspaces))
         (rows (mapcar (lambda (node) (plist-get node :row))
                       (agent-repl-roster--tree-nodes workspaces))))
    (dolist (node (agent-repl-roster--tree-nodes tree))
      (plist-put node :row (list :workspace (plist-get (plist-get node :row) :workspace))))
    (cons tree rows)))

(defun agent-repl-test-roster--push (roster revision &rest absent)
  "Return the decoded `RosterPush' at REVISION carrying ROSTER\='s streams.
ROSTER is an assembled view (`agent-repl-test-roster--roster'); its
workspaces stream is every key but the two other streams\=' and the
revision.  ABSENT are stream keys the push leaves out (unchanged).  The
push is the whole roster when nothing is held yet or ABSENT holds
`:whole', and otherwise a change to the revision held, its tree and every
row carried as the wire carries them (`agent-repl-test-roster--split')."
  (let ((workspaces (copy-sequence roster))
        (whole (or (memq :whole absent) (null agent-repl-roster--streams))))
    (dolist (key '(:finished :recently-merged :revision))
      (cl-remf workspaces key))
    (let* ((split (agent-repl-test-roster--split workspaces))
           (push (list :revision revision
                       :workspaces (car split)
                       :rows (cdr split)
                       :basis (if whole
                                  (list :arm :whole :value nil)
                                (list :arm :change
                                      :value (list :base-revision
                                                   (plist-get agent-repl-roster--streams :revision))))
                       :recently-merged (plist-get roster :recently-merged)
                       :finished (plist-get roster :finished))))
      (dolist (key (remq :whole absent))
        (setq push (plist-put push key nil)))
      (when (memq :workspaces absent)
        (setq push (plist-put push :rows nil)))
      push)))

(defun agent-repl-test-roster--ids ()
  "Return the ref ids of the held view\='s walk, in order."
  (mapcar (lambda (entry) (agent-repl-roster-row-id (plist-get entry :row)))
          (agent-repl-roster-walk agent-repl-roster-view)))

(ert-deftest agent-repl-test-roster-a-complete-first-push-is-assembled-into-the-view ()
  "The first push's streams become one view: the workspaces stream's keys,
the closed and merged streams beside them, and the push revision."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((push (agent-repl-test-roster--push
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))
                  :finished (list (agent-repl-test-roster--row "x" "gone" :ready :finished t)))
                 4)))
      ;; Act
      (agent-repl-roster-apply-push push)
      ;; Assert
      (should (equal (list (plist-get agent-repl-roster-view :revision)
                           (plist-get agent-repl-roster-view :recently-merged)
                           (plist-get agent-repl-roster-view :finished)
                           (plist-get agent-repl-roster-view :repository))
                     (list 4
                           (plist-get push :recently-merged)
                           (plist-get push :finished)
                           (plist-get (plist-get push :workspaces) :repository)))))))

(ert-deftest agent-repl-test-roster-an-incomplete-first-push-is-refused-at-error ()
  "A first push missing a stream breaks the contract: ERROR, naming what is missing."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4 :finished)))
      ;; Assert
      (should (equal errors
                     '("elisp.roster.push: refused reason=first-push-incomplete missing=(:finished) revision=4"))))))

(ert-deftest agent-repl-test-roster-an-incomplete-first-push-leaves-the-view-and-streams ()
  "A refused first push is never half-applied: no view, no snapshots, no tab."
  (agent-repl-test-roster--with-editor
    ;; Act
    (let ((answer (agent-repl-roster-apply-push
                   (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4
                                                 :finished))))
      ;; Assert
      (should (equal (list answer agent-repl-roster-view agent-repl-roster--streams
                           (agent-repl-test-roster--tabs))
                     '(nil nil nil nil))))))

(ert-deftest agent-repl-test-roster-a-new-subscriptions-incomplete-first-push-is-refused ()
  "Snapshots held from another subscription do not complete a new one's first push."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4) 'old-stream)
    (let ((held agent-repl-roster-view))
      ;; Act
      (agent-repl-roster-apply-push
       (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "b") 1 :finished :whole)
       'new-stream)
      ;; Assert
      (should (eq agent-repl-roster-view held)))))

(ert-deftest agent-repl-test-roster-a-later-push-replaces-only-the-streams-it-carries ()
  "A stream a later push leaves out is unchanged: the closed rows stay while
the workspaces stream is replaced."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push
      (agent-repl-test-roster--roster
       :spaces (list (agent-repl-test-roster--space
                        "repo" (list (agent-repl-test-roster--row "a" "one" :ready))))
       :finished (list (agent-repl-test-roster--row "x" "gone" :ready :finished t)))
      4))
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push
      (agent-repl-test-roster--roster
       :spaces (list (agent-repl-test-roster--space
                        "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                     (agent-repl-test-roster--row "b" "two" :ready)))))
      5 :finished :recently-merged))
    ;; Assert
    (should (equal (agent-repl-test-roster--ids) '("lead-repo" "a" "b" "x")))))

(ert-deftest agent-repl-test-roster-a-later-push-of-one-stream-keeps-the-workspaces ()
  "A push carrying only the closed stream replaces it and keeps the workspaces."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4))
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push
      (agent-repl-test-roster--roster
       :finished (list (agent-repl-test-roster--row "x" "gone" :ready :finished t)))
      5 :workspaces :recently-merged))
    ;; Assert
    (should (equal (agent-repl-test-roster--ids) '("lead-repo" "a" "b" "x")))))

(ert-deftest agent-repl-test-roster-a-partial-push-raises-the-held-revision ()
  "The revision is the push's: a push leaving the workspaces stream out still
raises what every revision reader compares against."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4))
    ;; Act
    (agent-repl-roster-apply-push
     (list :revision 9 :finished '(:rows nil)
           :basis '(:arm :change :value (:base-revision 4))))
    ;; Assert
    (should (equal (agent-repl-roster--held-revision) 9))))

(ert-deftest agent-repl-test-roster-a-partial-pushs-revision-keeps-an-older-answer-row-out ()
  "An answer row from before the push revision is older than the held roster."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4))
    (agent-repl-roster-apply-push (list :revision 9 :finished '(:rows nil)
                                        :basis '(:arm :change :value (:base-revision 4))))
    (let ((held (gethash "a" agent-repl-roster--rows-by-id)))
      ;; Act
      (agent-repl-roster-note-row (agent-repl-test-roster--row "a" "one" :thinking) 8)
      ;; Assert
      (should (eq (gethash "a" agent-repl-roster--rows-by-id) held)))))

(ert-deftest agent-repl-test-roster-a-dropped-pushs-streams-are-still-held ()
  "A complete push an invariant drops keeps its snapshots, the daemon's word of
what it sent, while the view stays the last accepted one."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4))
    (let ((held agent-repl-roster-view)
          (duplicate (agent-repl-test-roster--roster
                      :spaces (list (agent-repl-test-roster--space
                                       "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                                    (agent-repl-test-roster--row "a" "dup" :ready)))))))
      (cl-letf (((symbol-function 'agent-repl--emit-error) #'ignore))
        ;; Act
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--push duplicate 5 :finished :recently-merged)))
      ;; Assert
      (should (equal (list (eq agent-repl-roster-view held)
                           (plist-get agent-repl-roster--streams :revision)
                           (mapcar (lambda (node) (agent-repl-roster-row-id (plist-get node :row)))
                                   (agent-repl-roster--tree-nodes
                                    (plist-get agent-repl-roster--streams :workspaces))))
                     (list t 5 '("lead-repo" "a" "a")))))))

;;;; ---- The rows: a change carries only the rows that changed ----

(defun agent-repl-test-roster--two-tabs-with (a-status &rest overrides)
  "Return the two-tabs roster with row a at A-STATUS and OVERRIDES on its row."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space
                    "repo" (list (apply #'agent-repl-test-roster--row "a" "one" a-status overrides)
                                 (agent-repl-test-roster--row "b" "two" :ready))))
   :current "a"))

(defun agent-repl-test-roster--change (revision base &rest rows)
  "Return a decoded row-only change at REVISION to the push at BASE carrying ROWS.
Each row is stamped with the visibility the daemon states of a drawn, unselected
row (`agent-repl-test--stamp-visibility'), as a row on the wire always carries one."
  (list :revision revision
        :basis (list :arm :change :value (list :base-revision base))
        :rows (mapcar (lambda (row) (agent-repl-test--stamp-visibility row t)) rows)))

(defmacro agent-repl-test-roster--counting-calls (symbols &rest body)
  "Run BODY counting each call to SYMBOLS' functions, then answer the counts.
The answer is an alist of (SYMBOL . CALLS), the functions still running."
  (declare (indent 1))
  `(let ((counts (mapcar (lambda (symbol) (cons symbol 0)) ',symbols)))
     (cl-letf* ,(mapcar (lambda (symbol)
                          `((symbol-function ',symbol)
                            (let ((original (symbol-function ',symbol)))
                              (lambda (&rest args)
                                (cl-incf (alist-get ',symbol counts))
                                (apply original args)))))
                        symbols)
       ,@body)
     counts))

(defun agent-repl-test-roster--row-status-in-view (id)
  "Return the status arm the held view\='s tree carries for workspace ID."
  (agent-repl-roster-row-status
   (plist-get (gethash id (plist-get agent-repl-roster--streams :nodes)) :row)))

(ert-deftest agent-repl-test-roster-a-whole-push-joins-each-trees-row-to-its-content ()
  "The whole push\='s tree carries identities; the view holds every row whole."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :thinking) 4))
    ;; Assert
    (should (equal (mapcar (lambda (node)
                             (list (agent-repl-roster-row-id (plist-get node :row))
                                   (agent-repl-roster-row-name (plist-get node :row))
                                   (agent-repl-roster-row-status (plist-get node :row))))
                           (agent-repl-roster--tree-nodes agent-repl-roster-view))
                   '(("lead-repo" "lead-repo" :ready) ("a" "one" :thinking) ("b" "two" :ready))))))

(ert-deftest agent-repl-test-roster-a-whole-push-missing-a-rows-content-is-refused ()
  "A tree node no row of the push has content for refuses the push whole."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((push (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs "a") 4))
          (errors nil))
      (setq push (plist-put push :rows (cdr (plist-get push :rows))))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        (agent-repl-roster-apply-push push))
      ;; Assert
      (should (equal (list errors agent-repl-roster-view agent-repl-roster--streams)
                     '(("elisp.roster.push: refused reason=row-content-missing id=lead-repo revision=4") nil nil))))))

(ert-deftest agent-repl-test-roster-a-push-without-a-basis-is-refused-at-error ()
  "Whole or change is stated by every push: neither is a breach, nothing applied."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((errors nil))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        (agent-repl-roster-apply-push (list :revision 4)))
      ;; Assert
      (should (equal (list errors agent-repl-roster-view)
                     '(("elisp.roster.push: refused reason=no-basis arm=nil revision=4") nil))))))

(ert-deftest agent-repl-test-roster-a-row-change-replaces-that-rows-content-in-the-view ()
  "A change carrying one row and no tree replaces that row\='s content in place."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "one" :thinking)))
    ;; Assert
    (should (equal (list (plist-get agent-repl-roster-view :revision)
                         (plist-get agent-repl-roster--streams :revision)
                         (mapcar (lambda (entry) (agent-repl-roster-row-status (plist-get entry :row)))
                                 (agent-repl-roster-walk agent-repl-roster-view))
                         (agent-repl-roster-row-status (gethash "a" agent-repl-roster--rows-by-id)))
                   '(5 5 (:ready :thinking :ready) :thinking)))))

(ert-deftest agent-repl-test-roster-a-row-change-walks-and-reconciles-nothing ()
  "THE APPLY IS PROPORTIONAL TO THE ROWS CHANGED: no walk of the roster, no reconcile."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    ;; Act
    (let ((counts (agent-repl-test-roster--counting-calls
                      (agent-repl-roster-walk agent-repl-roster-reconcile agent-repl-roster--index)
                    (agent-repl-roster-apply-push
                     (agent-repl-test-roster--change
                      5 4 (agent-repl-test-roster--row "a" "one" :ready :attention '(:unseen t)))))))
      ;; Assert
      (should (equal counts '((agent-repl-roster-walk . 0)
                              (agent-repl-roster-reconcile . 0)
                              (agent-repl-roster--index . 1)))))))

(ert-deftest agent-repl-test-roster-a-row-change-runs-the-status-edge-for-that-row-alone ()
  "The status-change hook fires for the changed row, from the arm the push before it carried."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((changes nil))
      (agent-repl-roster-apply-push
       (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
      (add-hook 'agent-repl-roster-status-change-functions
                (lambda (ws previous current) (push (list ws previous current) changes)))
      ;; Act
      (agent-repl-roster-apply-push
       (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "one" :thinking)))
      ;; Assert
      (should (equal (mapcar #'cdr changes) '((:ready :thinking))))
      (should (equal (gethash "a" agent-repl-roster--status-by-id) :thinking))
      (should (equal (gethash "b" agent-repl-roster--status-by-id) :ready)))))

(ert-deftest agent-repl-test-roster-a-row-change-runs-the-update-hook-once-with-the-view ()
  "The update hook runs once, with the view holding the changed row."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((seen nil))
      (agent-repl-roster-apply-push
       (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
      (add-hook 'agent-repl-roster-update-functions (lambda (roster) (push roster seen)))
      ;; Act
      (agent-repl-roster-apply-push
       (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "one" :thinking)))
      ;; Assert
      (should (equal (list (length seen) (eq (car seen) agent-repl-roster-view))
                     '(1 t))))))

(ert-deftest agent-repl-test-roster-a-row-change-of-a-tab-fact-reconciles ()
  "A row whose name changes may rename its tab, so the full apply runs."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    ;; Act
    (let ((counts (agent-repl-test-roster--counting-calls
                      (agent-repl-roster-reconcile)
                    (agent-repl-roster-apply-push
                     (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "renamed" :ready))))))
      ;; Assert
      (should (equal counts '((agent-repl-roster-reconcile . 1))))
      (should (equal (agent-repl-roster-row-name (gethash "a" agent-repl-roster--rows-by-id)) "renamed")))))

(ert-deftest agent-repl-test-roster-a-row-change-naming-a-row-the-tree-lacks-is-refused ()
  "A row no node of the held tree carries is a breach: ERROR, nothing applied."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (let ((errors nil)
          (view agent-repl-roster-view))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "ghost" "g" :ready))))
      ;; Assert
      (should (equal errors
                     '("elisp.roster.push: refused reason=row-not-in-tree id=ghost revision=5")))
      (should (eq agent-repl-roster-view view))
      (should (equal (plist-get agent-repl-roster--streams :revision) 4)))))

(ert-deftest agent-repl-test-roster-a-change-based-on-another-revision-is-a-gap-that-reopens-the-stream ()
  "A change whose base is not the held revision applies nothing and opens the stream again."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (let ((errors nil)
          (reopened nil)
          (view agent-repl-roster-view)
          (agent-repl-roster--stream-conn 'conn))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors))
                ((symbol-function 'agent-repl-roster-subscribe) (lambda (conn) (push conn reopened))))
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--change 7 6 (agent-repl-test-roster--row "a" "one" :thinking))))
      ;; Assert
      (should (equal errors
                     '("elisp.roster.push: gap reason=base-not-held base=6 held=4 revision=7")))
      (should (equal reopened '(conn)))
      (should (eq agent-repl-roster-view view))
      (should (equal (agent-repl-roster-row-status (gethash "a" agent-repl-roster--rows-by-id)) :ready)))))

(ert-deftest agent-repl-test-roster-a-change-on-a-subscription-holding-nothing-is-a-gap ()
  "A subscription\='s first push is whole: a change first is a gap, and reopens."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((errors nil)
          (reopened nil)
          (agent-repl-roster--stream-conn 'conn))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors))
                ((symbol-function 'agent-repl-roster-subscribe) (lambda (conn) (push conn reopened))))
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "one" :thinking))))
      ;; Assert
      (should (equal (list errors reopened agent-repl-roster-view)
                     '(("elisp.roster.push: gap reason=base-not-held base=4 held=nothing revision=5")
                       (conn) nil))))))

(ert-deftest agent-repl-test-roster-a-gap-on-a-replaced-stream-does-not-reopen ()
  "A gap on a stream a re-subscription already replaced reopens nothing."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let ((reopened nil)
          (agent-repl-roster--stream-conn 'conn))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) #'ignore)
                ((symbol-function 'agent-repl-roster-subscribe) (lambda (conn) (push conn reopened))))
        (agent-repl-roster-apply-push
         (agent-repl-test-roster--change 5 4 (agent-repl-test-roster--row "a" "one" :thinking))
         'replaced-stream))
      ;; Assert
      (should (null reopened)))))

(ert-deftest agent-repl-test-roster-a-structure-change-keeps-the-rows-it-does-not-carry ()
  "A change with a tree and one new row joins the held rows to the nodes it keeps."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :thinking) 4))
    (let* ((grown (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                    "repo" (list (agent-repl-test-roster--row "a" "one" :thinking)
                                                 (agent-repl-test-roster--row "b" "two" :ready)
                                                 (agent-repl-test-roster--row "c" "three" :ready)))))))
      ;; Act
      (agent-repl-roster-apply-push
       (let ((push (agent-repl-test-roster--push grown 5 :recently-merged :finished)))
         (plist-put push :rows (list (agent-repl-test-roster--row "c" "three" :ready)))))
      ;; Assert
      (should (equal (mapcar (lambda (node)
                               (list (agent-repl-roster-row-id (plist-get node :row))
                                     (agent-repl-roster-row-status (plist-get node :row))))
                             (agent-repl-roster--tree-nodes agent-repl-roster-view))
                     '(("lead-repo" :ready) ("a" :thinking) ("b" :ready) ("c" :ready)))))))

(ert-deftest agent-repl-test-roster-a-structure-change-with-a-node-no-row-covers-is-refused ()
  "A tree node neither the push nor the held tree has content for refuses the push."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (let ((errors nil)
          (grown (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "a" "one" :ready)
                                                (agent-repl-test-roster--row "c" "three" :ready)))))))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        (agent-repl-roster-apply-push
         (plist-put (agent-repl-test-roster--push grown 5 :recently-merged :finished)
                    :rows nil)))
      ;; Assert
      (should (equal errors '("elisp.roster.push: refused reason=row-content-missing id=c revision=5")))
      (should (equal (plist-get agent-repl-roster-view :revision) 4)))))

(ert-deftest agent-repl-test-roster-a-structure-change-naming-a-row-outside-its-tree-is-refused ()
  "A row the change\='s own tree does not list is a breach."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (let ((errors nil))
      ;; Act
      (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
        (agent-repl-roster-apply-push
         (plist-put (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 5
                                                  :recently-merged :finished)
                    :rows (list (agent-repl-test-roster--row "a" "one" :ready)
                                (agent-repl-test-roster--row "ghost" "g" :ready)))))
      ;; Assert
      (should (equal errors '("elisp.roster.push: refused reason=row-not-in-tree id=ghost revision=5"))))))

(ert-deftest agent-repl-test-roster-a-row-change-after-a-structure-change-patches-the-new-tree ()
  "The node index follows the tree: a row change after a structure change finds its node."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (agent-repl-roster-apply-push
     (plist-put (agent-repl-test-roster--push
                 (agent-repl-test-roster--roster
                  :spaces (list (agent-repl-test-roster--space
                                   "repo" (list (agent-repl-test-roster--row "b" "two" :ready)
                                                (agent-repl-test-roster--row "a" "one" :ready)))))
                 5 :recently-merged :finished)
                :rows nil))
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--change 6 5 (agent-repl-test-roster--row "a" "one" :thinking)))
    ;; Assert
    (should (equal (mapcar (lambda (entry) (agent-repl-roster-row-status (plist-get entry :row)))
                           (agent-repl-roster-walk agent-repl-roster-view))
                   '(:ready :ready :thinking)))))

;;;; ---- The merged pages ----

(defun agent-repl-test-roster--merged-answer (token ids &optional more)
  "Return a decoded ListMergedWorkspaces success at TOKEN holding IDS' rows.
MORE non-nil makes it a `more' page, else the last."
  (let ((rows (list :rows (mapcar (lambda (id)
                                    (list :row (agent-repl-test-roster--row
                                                id (concat "m-" id) :merged :finished t)))
                                  ids))))
    (list :arm :success
          :value (list :revision (list :revision token)
                       :extent (if more
                                   (list :arm :more :value (list :rows rows :omitted 10))
                                 (list :arm :last :value (list :rows rows)))))))

(defmacro agent-repl-test-roster--with-pages (answers &rest body)
  "Run BODY with the sync merged-page verb answering ANSWERS, page by call.
ANSWERS is a list; each element is a response, or a function called with
the request that answers one (or signals).  The requests are recorded
in `requests', oldest first."
  (declare (indent 1))
  `(let ((answers ,answers) (requests nil))
     (cl-letf (((symbol-function 'agent-repl-rpc-list-merged-workspaces-sync)
                (lambda (_conn request &optional _timeout)
                  (setq requests (append requests (list request)))
                  (let ((answer (pop answers)))
                    (if (functionp answer) (funcall answer request) answer)))))
       ,@body)))

(defun agent-repl-test-roster--entry-ids (entries)
  "Return the ref ids of walk ENTRIES."
  (mapcar (lambda (entry) (agent-repl-roster-row-id (plist-get entry :row))) entries))

(ert-deftest agent-repl-test-roster-merged-pages-are-read-until-the-last ()
  "With no page limit every page is read, in order, until the last."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1" "m2") t)
              (agent-repl-test-roster--merged-answer 3 '("m3")))
      ;; Act
      (let ((entries (agent-repl-roster-merged-entries-sync 'conn)))
        ;; Assert
        (should (equal (list (agent-repl-test-roster--entry-ids entries)
                             (mapcar (lambda (r) (plist-get r :page)) requests))
                       '(("m1" "m2" "m3") (0 1))))))))

(defun agent-repl-test-roster--selectable (roster answers)
  "Return the (NAME SECTION) pairs `agent-repl-roster-selectable-entries' answers over ROSTER.
ANSWERS are the merged pages the daemon gives."
  (let ((agent-repl-roster-view roster))
    (agent-repl-test-roster--with-pages answers
      (mapcar (lambda (entry) (list (plist-get entry :name) (plist-get entry :section)))
              (agent-repl-roster-selectable-entries 'conn nil)))))

(ert-deftest agent-repl-test-roster-selectable-entries-span-open-backlog-and-merged ()
  "Every section's workspace is selectable: Open, then Backlog, then merged."
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "a" :ready)
                                               (agent-repl-test-roster--row "f" "f" :ready :visibility :not-visible))))
                   :backlog (list (agent-repl-test-roster--row "h" "h" :ready)))))
      (should (equal (agent-repl-test-roster--selectable
                      roster (list (agent-repl-test-roster--merged-answer 1 '("m1"))))
                     '(("lead-repo" :repository) ("a" :repository) ("f" :repository)
                       ("h" :backlog) ("m-m1" :merged)))))))

(ert-deftest agent-repl-test-roster-selectable-entries-leave-out-a-finished-workspace ()
  "A finished row the daemon lists closed is not selectable by the walk."
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "a" :ready))))
                   :finished (list (agent-repl-test-roster--row "x" "gone" :ready :finished t)))))
      (should (equal (agent-repl-test-roster--selectable
                      roster (list (agent-repl-test-roster--merged-answer 1 nil)))
                     '(("lead-repo" :repository) ("a" :repository)))))))

(ert-deftest agent-repl-test-roster-selectable-entries-disambiguate-a-colliding-name ()
  "A name two sections carry gets the later one's section label, as a tab bar collision does."
  (agent-repl-test-roster--with-editor
    (let ((roster (agent-repl-test-roster--roster
                   :spaces (list (agent-repl-test-roster--space
                                  "repo" (list (agent-repl-test-roster--row "a" "m-m1" :ready))))
                   :backlog nil)))
      (should (equal (agent-repl-test-roster--selectable
                      roster (list (agent-repl-test-roster--merged-answer 1 '("m1"))))
                     '(("lead-repo" :repository) ("m-m1" :repository)
                       ("m-m1·Recently Merged" :merged)))))))

(ert-deftest agent-repl-test-roster-selectable-entries-signal-an-unreadable-merged-list ()
  "A merged page nobody could read is signalled, never read as no merged workspaces."
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster-view (agent-repl-test-roster--roster :spaces nil)))
      (agent-repl-test-roster--with-pages
          (list (lambda (_request) (signal 'agent-repl-wire-error '(boom))))
        (should-error (agent-repl-roster-selectable-entries 'conn nil)
                      :type 'agent-repl-roster-merged-error)))))

(ert-deftest agent-repl-test-roster-selection-recency-order-reads-the-given-instants ()
  "INSTANT-FN, when given, replaces the roster's interaction reader."
  (cl-letf (((symbol-function 'agent-repl--ws-current-name) (lambda () nil)))
    (let ((agent-repl--recency-walk-origin nil))
      (should (equal (agent-repl-roster-selection-recency-order
                      '("a" "b" "c") (lambda (name) (pcase name ("c" 30) ("a" 10))))
                     '("c" "a" "b"))))))

(ert-deftest agent-repl-test-roster-merged-pages-ask-every-repository-most-recently-merged ()
  "Every page asks for every repository, most recently merged first."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 nil))
      ;; Act
      (agent-repl-roster-merged-entries-sync 'conn)
      ;; Assert
      (should (equal requests
                     '((:repository nil :order (:arm :most-recently-merged :value nil) :page 0)))))))

(ert-deftest agent-repl-test-roster-merged-pages-stop-at-the-page-limit ()
  "A page limit stops the read though the daemon says more follow."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              (agent-repl-test-roster--merged-answer 3 '("m2") t)
              (agent-repl-test-roster--merged-answer 3 '("m3") t))
      ;; Act
      (let ((entries (agent-repl-roster-merged-entries-sync 'conn 2)))
        ;; Assert
        (should (equal (list (agent-repl-test-roster--entry-ids entries) (length requests))
                       '(("m1" "m2") 2)))))))

(ert-deftest agent-repl-test-roster-merged-entries-are-walk-entries-of-the-merged-section ()
  "A paged row is a walk entry of `:merged', under the band's label, with no tab."
  (agent-repl-test-roster--with-editor
    (setq agent-repl-roster-view (agent-repl-test-roster--roster))
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1")))
      ;; Act
      (let ((entry (car (agent-repl-roster-merged-entries-sync 'conn))))
        ;; Assert
        (should (equal (list (plist-get entry :section) (plist-get entry :label)
                             (plist-get entry :collapsed) (plist-get entry :tab))
                       '(:merged "Recently Merged" nil nil)))))))

(ert-deftest agent-repl-test-roster-merged-entries-leave-out-a-workspace-the-streams-hold ()
  "A workspace both paged and on a stream (a push in flight) is the stream's."
  (agent-repl-test-roster--with-editor
    (setq agent-repl-roster-view (agent-repl-test-roster--two-tabs "a"))
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 '("a" "m1")))
      ;; Act / Assert
      (should (equal (agent-repl-test-roster--entry-ids
                      (agent-repl-roster-merged-entries-sync 'conn))
                     '("m1"))))))

(ert-deftest agent-repl-test-roster-merged-pages-of-a-moved-set-are-read-again ()
  "Pages naming two sets were read across a change: the walk reads again."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              (agent-repl-test-roster--merged-answer 4 '("m0"))
              (agent-repl-test-roster--merged-answer 4 '("m0") t)
              (agent-repl-test-roster--merged-answer 4 '("m1")))
      ;; Act
      (let ((entries (agent-repl-roster-merged-entries-sync 'conn)))
        ;; Assert
        (should (equal (list (agent-repl-test-roster--entry-ids entries)
                             (mapcar (lambda (r) (plist-get r :page)) requests))
                       '(("m0" "m1") (0 1 0 1))))))))

(defun agent-repl-test-roster--merged-failure (answers)
  "Read the merged pages over ANSWERS; return (SIGNAL-DATA ERRORS).
SIGNAL-DATA is `agent-repl-roster-merged-error''s, and ERRORS the ERROR
records written, newest first."
  (let ((errors nil) (data nil))
    (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
      (agent-repl-test-roster--with-pages answers
        (condition-case err
            (agent-repl-roster-merged-entries-sync 'conn)
          (agent-repl-roster-merged-error (setq data (cdr err))))))
    (list data errors)))

(ert-deftest agent-repl-test-roster-merged-pages-not-ready-is-a-surfaced-failure ()
  "The daemon's `not_ready' is no empty list: it is recorded and signalled."
  (agent-repl-test-roster--with-editor
    (should (equal (agent-repl-test-roster--merged-failure
                    (list '(:arm :error :value (:cause (:arm :not-ready :value nil)))))
                   '((0 "error-arm :not-ready")
                     ("elisp.roster.merged-page-failed: page=0 cause=error-arm :not-ready"))))))

(ert-deftest agent-repl-test-roster-merged-pages-unknown-repository-is-a-surfaced-failure ()
  "The daemon's `unknown_repository' is recorded and signalled, naming its page."
  (agent-repl-test-roster--with-editor
    (should (equal (agent-repl-test-roster--merged-failure
                    (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
                          '(:arm :error :value (:cause (:arm :unknown-repository
                                                        :value (:repository (:id "r" :dir "/r")))))))
                   '((1 "error-arm :unknown-repository")
                     ("elisp.roster.merged-page-failed: page=1 cause=error-arm :unknown-repository"))))))

(ert-deftest agent-repl-test-roster-merged-pages-transport-failure-is-a-surfaced-failure ()
  "A transport failure is recorded and signalled as the merged error."
  (agent-repl-test-roster--with-editor
    (should (equal (agent-repl-test-roster--merged-failure
                    (list (lambda (_request)
                            (signal 'agent-repl-connect-error '(:kind :refused)))))
                   '((0 "agent-repl-connect-error (:kind :refused)")
                     ("elisp.roster.merged-page-failed: page=0 cause=agent-repl-connect-error (:kind :refused)"))))))

(ert-deftest agent-repl-test-roster-merged-pages-of-a-set-moving-under-every-read-fail ()
  "A set that changes under every read is a failure, never a mixed list."
  (agent-repl-test-roster--with-editor
    (should (equal (car (agent-repl-test-roster--merged-failure
                         (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
                               (agent-repl-test-roster--merged-answer 4 '("m2"))
                               (agent-repl-test-roster--merged-answer 4 '("m1") t)
                               (agent-repl-test-roster--merged-answer 5 '("m2")))))
                   '(0 "the merged set changed under 2 reads")))))

(defmacro agent-repl-test-roster--with-async-pages (answers &rest body)
  "Run BODY with the async merged-page verb answering ANSWERS, page by call.
Each element is a response handed to `:on-response', or `(:failure D)'
handed to `:on-failure'."
  (declare (indent 1))
  `(let ((answers ,answers))
     (cl-letf (((symbol-function 'agent-repl-rpc-list-merged-workspaces)
                (cl-function
                 (lambda (_conn _request &key on-response on-failure _timeout)
                   (let ((answer (pop answers)))
                     (if (eq (car answer) :failure)
                         (funcall on-failure (cadr answer))
                       (funcall on-response answer)))))))
       ,@body)))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-hand-every-entry-over ()
  "The async read walks every page and hands the entries over once."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              (agent-repl-test-roster--merged-answer 3 '("m2")))
      (let ((got nil) (failed nil))
        ;; Act
        (agent-repl-roster-merged-entries 'conn
                                          (lambda (entries) (push entries got))
                                          (lambda (data) (push data failed)))
        ;; Assert
        (should (equal (list (mapcar #'agent-repl-test-roster--entry-ids got) failed)
                       '((("m1" "m2")) nil)))))))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-surface-an-error-arm ()
  "An error arm on an async read is recorded and handed to the failure alone."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list '(:arm :error :value (:cause (:arm :not-ready :value nil))))
      (let ((got nil) (failed nil) (errors nil))
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl-roster-merged-entries 'conn
                                            (lambda (entries) (push entries got))
                                            (lambda (data) (push data failed))))
        ;; Assert
        (should (equal (list got failed errors)
                       '(nil ((0 "error-arm :not-ready"))
                         ("elisp.roster.merged-page-failed: page=0 cause=error-arm :not-ready"))))))))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-surface-a-transport-failure ()
  "A transport failure on an async read is recorded and handed to the failure."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              '(:failure (:kind :refused)))
      (let ((got nil) (failed nil) (errors nil))
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl-roster-merged-entries 'conn
                                            (lambda (entries) (push entries got))
                                            (lambda (data) (push data failed))))
        ;; Assert
        (should (equal (list got failed errors)
                       '(nil ((1 "transport (:kind :refused)"))
                         ("elisp.roster.merged-page-failed: page=1 cause=transport (:kind :refused)"))))))))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-mixed-read-on-across-a-moved-set ()
  "A mixed read keeps every page whatever set named it, and fails nothing."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              (agent-repl-test-roster--merged-answer 4 '("m2") t)
              (agent-repl-test-roster--merged-answer 5 '("m3")))
      (let ((got nil) (failed nil) (errors nil) (infos nil))
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors))
                  ((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
          ;; Act
          (agent-repl-roster-merged-entries 'conn
                                            (lambda (entries) (push entries got))
                                            (lambda (data) (push data failed))
                                            t))
        ;; Assert: three pages, one answer, no failure, each move recorded at info.
        (should (equal (list (mapcar #'agent-repl-test-roster--entry-ids got) failed errors
                             (seq-filter (lambda (line) (string-prefix-p "elisp.roster.merged-set-moved-read-on" line))
                                         (reverse infos)))
                       '((("m1" "m2" "m3")) nil nil
                         ("elisp.roster.merged-set-moved-read-on: page=1 from=3 to=4"
                          "elisp.roster.merged-set-moved-read-on: page=2 from=4 to=5"))))))))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-mixed-hand-the-last-pages-token-on ()
  "A mixed read records the walk under the token of the last page it read."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              (agent-repl-test-roster--merged-answer 4 '("m2")))
      (let ((logs nil))
        (cl-letf (((symbol-function 'agent-repl--emit-log) (agent-repl-test--record-into logs)))
          ;; Act
          (agent-repl-roster-merged-entries 'conn #'ignore #'ignore t))
        ;; Assert
        (should (equal (seq-filter (lambda (line) (string-prefix-p "elisp.roster.merged-listed" line)) logs)
                       '("elisp.roster.merged-listed: rows=2 entries=2 max-pages=nil revision=4")))))))

(ert-deftest agent-repl-test-roster-merged-pages-read-async-mixed-still-surface-an-error-arm ()
  "A mixed read tolerates a moved set, never a page the daemon could not answer."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--with-async-pages
        (list (agent-repl-test-roster--merged-answer 3 '("m1") t)
              '(:arm :error :value (:cause (:arm :not-ready :value nil))))
      (let ((got nil) (failed nil) (errors nil))
        (cl-letf (((symbol-function 'agent-repl--emit-error) (agent-repl-test--record-into errors)))
          ;; Act
          (agent-repl-roster-merged-entries 'conn
                                            (lambda (entries) (push entries got))
                                            (lambda (data) (push data failed))
                                            t))
        ;; Assert
        (should (equal (list got failed errors)
                       '(nil ((1 "error-arm :not-ready"))
                         ("elisp.roster.merged-page-failed: page=1 cause=error-arm :not-ready"))))))))

;;;; ---- Threads are workspaces off the bar ----

(ert-deftest agent-repl-test-roster-reconcile-opens-a-thread-off-the-drawing ()
  "The selected thread opens a workspace of its own, which the bar never draws."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
      :current "t1" :threads '(("t1" . "why-blue"))))
    (should (equal (agent-repl--ws-by-ref-id "t1") "chat/t1"))
    (should (member "chat/t1" agent-repl-test-roster--created))
    (should (equal (agent-repl-roster-drawn-tab-order) '("one")))))

(ert-deftest agent-repl-test-roster-a-renamed-thread-keeps-its-workspace ()
  "A thread's name arriving renames nothing in Emacs: its workspace is named by its id."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster :current "t1" :threads '(("t1" . "Loading…"))))
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster :current "t1" :threads '(("t1" . "Why fusion stops at iron"))))
    (should (equal (list (agent-repl--ws-by-ref-id "t1") agent-repl-test-roster--created)
                   '("chat/t1" ("chat/t1"))))))

(ert-deftest agent-repl-test-roster-reconcile-marks-which-workspaces-are-threads ()
  "Every reconcile states whether each workspace it settled is a thread."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster
      :spaces (list (agent-repl-test-roster--space
                       "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
      :current "t1" :threads '(("t1" . "why-blue"))))
    (should (agent-repl-roster-thread-p "chat/t1"))
    (should-not (agent-repl-roster-thread-p "one"))
    (should-not (agent-repl-roster-thread-p nil))))

(ert-deftest agent-repl-test-roster-a-thread-is-marked-before-its-panels-open ()
  "A thread's tab is a thread when its panels open, so the tab bar reads it."
  ;; Arrange
  (agent-repl-test-roster--with-editor
    (let ((agent-repl--panels-arrivals-armed t)
          marked)
      (cl-letf (((symbol-function 'agent-repl--panels-open-on-arrival)
                 (lambda (ws _id) (push (cons ws (agent-repl-roster-thread-p ws)) marked))))
        ;; Act
        (agent-repl-roster-reconcile
         (agent-repl-test-roster--roster
          :spaces (list (agent-repl-test-roster--space
                           "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
          :current "t1" :threads '(("t1" . "why-blue")))))
      ;; Assert
      (should (equal (alist-get "chat/t1" marked nil nil #'equal) t))
      (should (assoc "one" marked))
      (should-not (cdr (assoc "one" marked))))))

(ert-deftest agent-repl-test-roster-a-thread-gone-from-the-roster-is-torn-down ()
  "A thread the next roster no longer carries loses its workspace."
  (agent-repl-test-roster--with-editor
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster :current "t1" :threads '(("t1" . "why"))))
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster))
    (should (member "chat/t1" agent-repl-test-roster--killed))
    (should-not (agent-repl--ws-by-ref-id "t1"))))

(ert-deftest agent-repl-test-roster-a-thread-the-user-is-not-on-opens-no-workspace ()
  "A thread is held only while it is the selection: another thread opens nothing here."
  (agent-repl-test-roster--with-editor
    ;; Act
    (agent-repl-roster-reconcile
     (agent-repl-test-roster--roster :current "t1" :threads '(("t2" . "other") ("t1" . "this"))))
    ;; Assert
    (should (equal (agent-repl--ws-by-ref-id "t1") "chat/t1"))
    (should-not (agent-repl--ws-by-ref-id "t2"))))

(ert-deftest agent-repl-test-roster-a-thread-the-user-leaves-is-closed-here-and-released ()
  "Leaving a thread closes its workspace here, marked released: the thread stays open."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster :current "t1" :threads '(("t1" . "why"))))
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--roster :threads '(("t1" . "why"))))
    ;; Assert
    (should (member "chat/t1" agent-repl-test-roster--killed))
    (should (agent-repl--ws-get "chat/t1" :released))))

(ert-deftest agent-repl-test-roster-thread-row-ws-names-the-opened-workspace ()
  "A thread row resolves, by its ref id, to the workspace Emacs opened for it."
  (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id)
             (lambda (id) (and (equal id "t1") "chat/why"))))
    (should (equal (agent-repl-roster-thread-row-ws '(:thread (:id "t1"))) "chat/why"))))

(ert-deftest agent-repl-test-roster-thread-row-ws-is-nil-before-the-workspace-opens ()
  "A thread whose workspace is not open yet resolves to nil."
  (cl-letf (((symbol-function 'agent-repl--ws-by-ref-id) #'ignore))
    (should-not (agent-repl-roster-thread-row-ws '(:thread (:id "t1"))))))

(ert-deftest agent-repl-test-roster-thread-row-ws-is-every-row-lookup ()
  "Every thread-row-to-workspace lookup goes through `agent-repl-roster-thread-row-ws'.
Opening a thread looks nothing up: it switches by the thread's ref, since
a thread not selected has no workspace here (`agent-repl-threads--open')."
  (let ((rows nil))
    (cl-letf (((symbol-function 'agent-repl-roster-thread-row-ws)
               (lambda (row) (push row rows) "chat/t"))
              ((symbol-function 'agent-repl-roster-threads) (lambda (&optional _) '((:name "t"))))
              ((symbol-function 'agent-repl-host-request-switch) #'ignore))
      (agent-repl--open-thread-names)
      (agent-repl-threads--open '(:name "t" :thread (:id "t1")) 'thread-picker)
      (should (equal rows '((:name "t")))))))

(ert-deftest agent-repl-test-roster-shown-app-reads-the-switcher ()
  "The shown app is the accepted roster's switcher's `:shown'."
  (let ((agent-repl-roster-view '(:app-switcher (:shown :chat))))
    (should (eq (agent-repl-roster-shown-app) :chat))))

(ert-deftest agent-repl-test-roster-shown-app-reads-a-given-roster ()
  "A roster passed in is read instead of the accepted one."
  (let ((agent-repl-roster-view '(:app-switcher (:shown :chat))))
    (should (eq (agent-repl-roster-shown-app '(:app-switcher (:shown :workspaces))) :workspaces))))

(ert-deftest agent-repl-test-roster-shown-section-reads-the-menu ()
  "The shown section is the accepted roster's section menu's `:shown'."
  (let ((agent-repl-roster-view '(:section-menu (:shown :backlog :options nil))))
    (should (eq (agent-repl-roster-shown-section) :backlog))))

(ert-deftest agent-repl-test-roster-shown-section-reads-a-given-roster ()
  "A roster passed in is read instead of the accepted one."
  (let ((agent-repl-roster-view '(:section-menu (:shown :backlog))))
    (should (eq (agent-repl-roster-shown-section '(:section-menu (:shown :recently-merged)))
                :recently-merged))))

(ert-deftest agent-repl-test-roster-shown-section-is-nil-before-a-roster ()
  "Before any roster has arrived no section is shown."
  (let ((agent-repl-roster-view nil))
    (should-not (agent-repl-roster-shown-section))))

(defun agent-repl-test-roster--backlog-wrapped (id number click)
  "Return a `RosterBacklogRow' plist for workspace ID, numbered NUMBER, clicked CLICK."
  (list :row (list :workspace (list :workspace (list :id id :dir (concat "/w/" id)))
                   :click (list :arm click :value nil))
        :key-number number))

(defconst agent-repl-test-roster--section-roster
  (list :backlog (list :backlog-rows
                       (list :rows (list (agent-repl-test-roster--backlog-wrapped "b1" 1 :show)
                                         (agent-repl-test-roster--backlog-wrapped "b2" 2 :show))))
        :recently-merged (list :key-targets
                               (list (list :number 1 :workspace (list :id "m1" :dir "/m/1"))
                                     (list :number 2 :workspace (list :id "m2" :dir "/m/2"))
                                     (list :number 3 :workspace (list :id "m3" :dir "/m/3")))))
  "A roster whose Backlog numbers two rows and whose Recently Merged names three targets.")

(ert-deftest agent-repl-test-roster-section-key-target-finds-the-backlog-row ()
  "A backlog number reaches the row carrying it, with its ref and click arm."
  (should (equal (agent-repl-roster-section-key-target
                  :backlog 2 agent-repl-test-roster--section-roster)
                 '(:number 2 :ref (:id "b2" :dir "/w/b2") :click :show))))

(ert-deftest agent-repl-test-roster-section-key-target-skips-an-unnumbered-backlog-row ()
  "A backlogged row with no number is no target."
  (let ((roster (list :backlog (list :backlog-rows
                                     (list :rows (list (agent-repl-test-roster--backlog-wrapped "b1" nil :show)))))))
    (should-not (agent-repl-roster-section-key-target :backlog 1 roster))))

(ert-deftest agent-repl-test-roster-section-key-target-finds-the-merged-target ()
  "A merged number reaches the section's stated target, whose click reopens."
  (should (equal (agent-repl-roster-section-key-target
                  :recently-merged 3 agent-repl-test-roster--section-roster)
                 '(:number 3 :ref (:id "m3" :dir "/m/3") :click :reopen))))

(ert-deftest agent-repl-test-roster-section-key-target-misses-an-unnumbered-number ()
  "A number no row carries answers nil."
  (should-not (agent-repl-roster-section-key-target
               :backlog 7 agent-repl-test-roster--section-roster)))

(ert-deftest agent-repl-test-roster-section-key-target-refuses-the-open-section ()
  "The Open section numbers its tabs, not targets: asking it is an error."
  (should-error (agent-repl-roster-section-key-target
                 :open 1 agent-repl-test-roster--section-roster)))

(ert-deftest agent-repl-test-roster-section-last-key-number-is-the-highest ()
  "The section's last number is the highest any target carries."
  (should (eql (agent-repl-roster-section-last-key-number
                :recently-merged agent-repl-test-roster--section-roster)
               3)))

(ert-deftest agent-repl-test-roster-section-last-key-number-of-an-empty-section-is-nil ()
  "A section with no numbered row has no last number."
  (should-not (agent-repl-roster-section-last-key-number :recently-merged '(:recently-merged (:key-targets nil)))))

(ert-deftest agent-repl-test-roster-shown-app-is-nil-before-a-roster ()
  "Before any roster has arrived no app is shown."
  (let ((agent-repl-roster-view nil))
    (should-not (agent-repl-roster-shown-app))))

(ert-deftest agent-repl-test-roster-threads-read-the-last-roster ()
  "The thread rows are the accepted roster's, newest first."
  (let ((agent-repl-roster-view (agent-repl-test-roster--roster :threads '(("t2" . "b") ("t1" . "a")))))
    (should (equal (mapcar (lambda (row) (plist-get row :name)) (agent-repl-roster-threads)) '("b" "a")))
    (should (equal (agent-repl-roster-thread-workspace-name (car (agent-repl-roster-threads))) "chat/t2"))))


(ert-deftest agent-repl-test-roster-row-name-prefix-carries-the-emoji-ack-glyph ()
  "A row whose name wears the emoji-ack glyph answers it in the prefix."
  (should (equal (plist-get (agent-repl-roster-row-name-prefix
                             '(:name (:text "acked" :prefix (:priority nil :emoji-ack "👍"))))
                            :emoji-ack)
                 "👍")))

;;;; ---- Families ----

(defun agent-repl-test-roster--family-roster ()
  "Return a roster: repository repo's members p, q and r; p holds c1, c2; c1 holds g.
Each row's tab name is its id, upcased, so a reader that confused the two fails.
The repository's lead, `lead-repo', takes no tab."
  (let ((row (lambda (id &rest children)
               (agent-repl-test-roster--row id (upcase id) :ready :children children))))
    (agent-repl-test-roster--roster
     :spaces (list (agent-repl-test-roster--space
                    "repo" (list (funcall row "p" (funcall row "c1" (funcall row "g"))
                                          (funcall row "c2"))
                                 (funcall row "q") (funcall row "r")))))))

(defmacro agent-repl-test-roster--with-family-tabs (&rest body)
  "Run BODY with the family roster's tabs walked, each named by its upcased id."
  (declare (indent 0))
  `(let ((agent-repl-roster--walked
          (mapcar (lambda (id) (cons (upcase id) id)) '("p" "c1" "g" "c2" "q" "r"))))
     ,@body))

(ert-deftest agent-repl-test-roster-sibling-groups-nest-each-family-under-its-parent ()
  "The leads are the top group, a repository's members its lead's group; each family is one more."
  ;; Act
  (let ((groups (agent-repl-roster--sibling-groups (agent-repl-test-roster--family-roster))))
    ;; Assert
    (should (equal groups '((nil "lead-repo") ("lead-repo" "p" "q" "r") ("p" "c1" "c2") ("c1" "g"))))))

(ert-deftest agent-repl-test-roster-sibling-groups-put-a-subsections-rows-under-its-lead ()
  "A subsection's rows are its lead's group, and the lead is one of its repository's members."
  ;; Arrange
  (let ((roster (agent-repl-test-roster--roster
                 :spaces (list (agent-repl-test-roster--with-subsections
                                (agent-repl-test-roster--space
                                 "repo" (list (agent-repl-test-roster--row "p" "p" :ready)))
                                (list (agent-repl-test-roster--row "q" "q" :ready)))))))
    ;; Act
    (let ((groups (agent-repl-roster--sibling-groups roster)))
      ;; Assert
      (should (equal groups '((nil "lead-repo") ("lead-repo" "p" "sub-lead-0") ("sub-lead-0" "q")))))))

(ert-deftest agent-repl-test-roster-family-of-a-child-names-its-parent-siblings-and-aunts ()
  "A child's family is its parent, its sibling group and its parent's, as tab names."
  (agent-repl-test-roster--with-family-tabs
    ;; Act
    (let ((family (agent-repl-roster-family-of "G" (agent-repl-test-roster--family-roster))))
      ;; Assert
      (should (equal family '(:parent "C1" :siblings ("G") :aunts ("C1" "C2")))))))

(ert-deftest agent-repl-test-roster-family-of-a-top-level-row-has-no-parent-or-aunts ()
  "A repository member's siblings are its repository's members; its untabbed lead names no parent."
  (agent-repl-test-roster--with-family-tabs
    ;; Act
    (let ((family (agent-repl-roster-family-of "Q" (agent-repl-test-roster--family-roster))))
      ;; Assert
      (should (equal family '(:parent nil :siblings ("P" "Q" "R") :aunts nil))))))

(ert-deftest agent-repl-test-roster-family-of-a-name-with-no-tab-is-nil ()
  "A name the walk gave no tab has no family."
  (agent-repl-test-roster--with-family-tabs
    ;; Act / Assert
    (should-not (agent-repl-roster-family-of "elsewhere" (agent-repl-test-roster--family-roster)))))

(ert-deftest agent-repl-test-roster-family-of-leaves-out-rows-with-no-tab ()
  "A sibling the walk gave no tab is left out of the group."
  (let ((agent-repl-roster--walked '(("P" . "p") ("C1" . "c1") ("Q" . "q"))))
    ;; Act
    (let ((family (agent-repl-roster-family-of "C1" (agent-repl-test-roster--family-roster))))
      ;; Assert
      (should (equal family '(:parent "P" :siblings ("C1") :aunts ("P" "Q")))))))

(ert-deftest agent-repl-test-roster-family-of-reads-the-accepted-roster-by-default ()
  "With no roster given, the family is read off `agent-repl-roster-view'."
  (agent-repl-test-roster--with-family-tabs
    (let ((agent-repl-roster-view (agent-repl-test-roster--family-roster)))
      ;; Act / Assert
      (should (equal (plist-get (agent-repl-roster-family-of "C2") :parent) "P")))))

;;;; ---- The page verdict ----

(ert-deftest agent-repl-test-roster-page-loaded-p-reads-the-rows-verdict ()
  "A workspace whose row's verdict is `loaded' holds its page."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) '(:page :loaded))))
    (should (agent-repl-roster-page-loaded-p "a"))))

(ert-deftest agent-repl-test-roster-page-loaded-p-is-nil-for-an-unloaded-verdict ()
  "A row whose verdict is `unloaded' holds no page."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) '(:page :unloaded))))
    (should-not (agent-repl-roster-page-loaded-p "a"))))

(ert-deftest agent-repl-test-roster-page-loaded-p-is-nil-without-a-row ()
  "A workspace the roster has no row for has no verdict, so holds no page."
  (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws) (lambda (_ws) nil)))
    (should-not (agent-repl-roster-page-loaded-p "a"))))

;;;; ---- A tab's open and teardown record the roster facts that decided them

(defun agent-repl-test-roster--record-text (records prefix)
  "Return the one record of RECORDS starting with PREFIX, failing otherwise."
  (let ((hits (seq-filter (lambda (text) (string-prefix-p prefix text)) records)))
    (should (= (length hits) 1))
    (car hits)))

(defun agent-repl-test-roster--fixed-cost (fn &rest args)
  "Run FN on ARGS as `agent-repl-stall-culprit-cost' does, at a fixed cost."
  (cons (apply fn args)
        '(:elapsed-ms 6.5 :allocated-kb 42)))

(ert-deftest agent-repl-test-roster-a-tab-open-records-the-row-it-was-opened-for ()
  "The open names the row's section and visibility before and after, and each roster."
  (agent-repl-test-roster--with-editor
    (let ((infos nil)
          (stream (make-symbol "successor-stream")))
      (puthash stream "\"127.0.0.1:7801\"" agent-repl-roster--stream-addresses)
      ;; Arrange: the row is held backlogged, not visible, in the first roster.
      (agent-repl-roster-apply
       (plist-put (agent-repl-test-roster--fold-roster nil) :revision 4))
      (agent-repl-roster-apply
       (plist-put (agent-repl-test-roster--fold-roster t) :revision 5))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act: the successor's roster unfolds it.
        (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 1)
                                 stream))
      ;; Assert
      (should (equal (agent-repl-test-roster--record-text infos "elisp.roster.tab-open: ws=two")
                     (concat "elisp.roster.tab-open: ws=two id=w2 dir=/w/w2 rehold=t"
                             " section=:repository visibility=:unselected-visible"
                             " was-section=:repository was-visibility=:not-visible"
                             " daemon=\"127.0.0.1:7801\" revision=1 was-daemon=nil was-revision=5"))))))

(ert-deftest agent-repl-test-roster-a-tab-teardown-records-the-row-it-was-torn-down-for ()
  "The teardown names the row's section and visibility before and after, and each roster."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     (let ((infos nil))
       ;; Arrange
       (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 7))
       (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos))
                 ((symbol-function 'agent-repl-stall-culprit-cost) #'agent-repl-test-roster--fixed-cost))
         ;; Act
         (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster t) :revision 8)))
       ;; Assert
       (should (equal (agent-repl-test-roster--record-text infos "elisp.roster.tab-teardown: ws=two")
                      (concat "elisp.roster.tab-teardown: ws=two released=t"
                              " section=:repository visibility=:not-visible"
                              " was-section=:repository was-visibility=:unselected-visible"
                              " daemon=nil revision=8 was-daemon=nil was-revision=7"
                              " elapsed-ms=6.5 allocated-kb=42")))))))

(ert-deftest agent-repl-test-roster-a-tab-open-records-its-cost-once-done ()
  "The open's closing record names what the whole birth took, its panels and stream included."
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos))
                ((symbol-function 'agent-repl-stall-culprit-cost) #'agent-repl-test-roster--fixed-cost))
        ;; Act
        (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 1)))
      ;; Assert
      (should (equal (agent-repl-test-roster--record-text infos "elisp.roster.tab-birth-cost: ws=one")
                     "elisp.roster.tab-birth-cost: ws=one elapsed-ms=6.5 allocated-kb=42")))))

(ert-deftest agent-repl-test-roster-a-tab-open-records-its-start-before-its-birth ()
  "The open's start record is made inside the measured birth, ahead of its closing record."
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 1)))
      ;; Assert: newest first, so the closing record sits ahead of the start.
      (let ((order (seq-filter (lambda (text) (string-match-p "\\`elisp\\.roster\\.tab-\\(open\\|birth-cost\\):" text)) infos)))
        (should (string-prefix-p "elisp.roster.tab-birth-cost: ws=" (car order)))
        (should (string-prefix-p "elisp.roster.tab-open: ws=" (car (last order))))))))

(ert-deftest agent-repl-test-roster-tab-open-and-teardown-measure-through-the-one-cost-helper ()
  "The open's birth and the teardown's dismantling are each measured by `agent-repl-stall-culprit-cost'."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     (let ((measured nil))
       (cl-letf (((symbol-function 'agent-repl-stall-culprit-cost)
                  (lambda (fn &rest args)
                    (push fn measured)
                    (apply #'agent-repl-test-roster--fixed-cost fn args))))
         ;; Act
         (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 1))
         (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster t) :revision 2)))
       ;; Assert
       (should (memq #'agent-repl-roster--birth-tab measured))
       (should (memq #'agent-repl-roster--dismantle-tab measured))))))

(ert-deftest agent-repl-test-roster-a-tab-closed-by-its-row-records-the-closed-section ()
  "A row that closed is recorded in the closed section, the tab torn down unreleased."
  (agent-repl-test-roster--with-editor
    (agent-repl-test-roster--recording-saves
     (let ((infos nil))
       ;; Arrange
       (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 2))
       (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
         ;; Act
         (agent-repl-roster-apply
          (plist-put (agent-repl-test-roster--roster
                      :spaces (list (agent-repl-test-roster--space
                                       "open" (list (agent-repl-test-roster--row "w1" "one" :ready))))
                      :finished (list (agent-repl-test-roster--row "w2" "two" :ready :finished t)))
                     :revision 3)))
       ;; Assert
       (should (string-match-p " released=nil section=:finished .* was-section=:repository "
                               (agent-repl-test-roster--record-text infos "elisp.roster.tab-teardown: ws=two")))))))

(ert-deftest agent-repl-test-roster-a-first-roster-records-no-prior-row ()
  "The first roster's opens name no section, visibility or roster before them."
  (agent-repl-test-roster--with-editor
    (let ((infos nil))
      (cl-letf (((symbol-function 'agent-repl--emit-info) (agent-repl-test--record-into infos)))
        ;; Act
        (agent-repl-roster-apply (plist-put (agent-repl-test-roster--fold-roster nil) :revision 1)))
      ;; Assert
      (should (string-match-p " was-section=nil was-visibility=nil daemon=nil revision=1 was-daemon=nil was-revision=nil$"
                              (agent-repl-test-roster--record-text infos "elisp.roster.tab-open: ws=one"))))))

(ert-deftest agent-repl-test-roster-a-subscription-names-its-daemon-for-the-records ()
  "An accepted roster stream is keyed to the address of the daemon it rides."
  (agent-repl-test-roster--with-editor
    (let ((agent-repl-roster--stream nil)
          (agent-repl-roster--stream-conn nil)
          (agent-repl-roster--accepted nil)
          (accept nil))
      (cl-letf (((symbol-function 'agent-repl-rpc-watch-workspace-roster)
                 (lambda (_conn _on-push _on-close &optional on-open)
                   (setq accept on-open)
                   'the-stream)))
        (agent-repl-roster-subscribe (agent-repl-connect-connection-create :address "127.0.0.1:7801"))
        ;; Act: the daemon accepts the subscription.
        (funcall accept)
        ;; Assert
        (should (equal (gethash 'the-stream agent-repl-roster--stream-addresses) "\"127.0.0.1:7801\""))))))

;;;; ---- The open entries: indexed once per push, read once per name ----

(defun agent-repl-test-roster--interacted (row ms)
  "Return ROW carrying the durable interaction instant MS."
  (plist-put row :last-interacted (list :at-ms ms)))

(defun agent-repl-test-roster--interacted-roster (instants)
  "Return a roster of one repository whose rows are INSTANTS' names.
INSTANTS is an alist name -> interaction ms; each row's id is its name."
  (agent-repl-test-roster--roster
   :spaces (list (agent-repl-test-roster--space
                    "repo" (mapcar (lambda (instant)
                                     (agent-repl-test-roster--interacted
                                      (agent-repl-test-roster--row (car instant) (car instant) :ready)
                                      (cdr instant)))
                                   instants)))))

(ert-deftest agent-repl-test-roster-recency-order-reads-each-instant-once ()
  "The order reads every name\='s interaction instant exactly once, the lead\='s never."
  (agent-repl-test-roster--with-instants
      (mapcar (lambda (i) (cons (format "w%d" i) (* 7 (% (* i 37) 101)))) (number-sequence 1 40))
      "w1" nil
    ;; Arrange
    (let ((names (mapcar (lambda (i) (format "w%d" i)) (number-sequence 1 40))))
      ;; Act
      (let ((counts (agent-repl-test-roster--counting-calls (agent-repl-roster-last-interacted-ms)
                      (agent-repl-roster-selection-recency-order names))))
        ;; Assert
        (should (equal counts '((agent-repl-roster-last-interacted-ms . 39))))))))

(ert-deftest agent-repl-test-roster-recency-order-is-the-same-for-held-and-unheld-names ()
  "A name this editor holds a tab for and one it does not order by the same instant."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let* ((agent-repl--recency-walk-origin nil)
           (instants '(("a" . 300) ("b" . 900) ("c" . 100) ("d" . 600)))
           (agent-repl-roster-view (agent-repl-test-roster--interacted-roster instants))
           (rows (mapcar (lambda (entry) (cons (plist-get entry :name) (plist-get entry :row)))
                         (agent-repl-roster-open-entries)))
           (held nil))
      (cl-letf (((symbol-function 'agent-repl-roster-row-for-ws)
                 (lambda (ws) (and held (cdr (assoc ws rows))))))
        ;; Act
        (let ((unheld-order (agent-repl-roster-selection-recency-order '("a" "b" "c" "d")))
              (held-order (progn (setq held t)
                                 (agent-repl-roster-selection-recency-order '("a" "b" "c" "d")))))
          ;; Assert
          (should (equal (list unheld-order held-order)
                         '(("b" "d" "a" "c") ("b" "d" "a" "c")))))))))

(ert-deftest agent-repl-test-roster-open-entries-are-derived-once-per-push ()
  "Every lookup after a push reads one index: the roster is walked for it once."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    ;; Act
    (let ((counts (agent-repl-test-roster--counting-calls (agent-repl-roster--derive-open-entries)
                    (agent-repl-roster-open-entry-named "one")
                    (agent-repl-roster-open-entry-named "two")
                    (agent-repl-roster-open-entry-named "absent")
                    (agent-repl-roster-open-entries))))
      ;; Assert
      (should (equal counts '((agent-repl-roster--derive-open-entries . 1)))))))

(ert-deftest agent-repl-test-roster-open-index-is-rebuilt-by-a-push ()
  "A push that adds a workspace makes it an open entry at the next lookup."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--one-row :ready "one") 4))
    (agent-repl-roster-open-entry-named "one")
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 5))
    ;; Assert
    (should (equal (plist-get (plist-get (agent-repl-roster-open-entry-named "two") :ref) :id) "b"))))

(ert-deftest agent-repl-test-roster-open-index-holds-no-workspace-that-left ()
  "A workspace a push no longer lists open is no open entry, though the last index held it."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (agent-repl-roster-open-entry-named "two")
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--one-row :ready "one") 5))
    ;; Assert
    (should (equal (list (agent-repl-roster-open-entry-named "two")
                         (mapcar (lambda (entry) (plist-get entry :name)) (agent-repl-roster-open-entries)))
                   '(nil ("lead-repo" "one"))))))

(ert-deftest agent-repl-test-roster-open-index-carries-a-row-a-row-change-replaced ()
  "A row-only change replaces the row in place, and the open entry carries the new row."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--push (agent-repl-test-roster--two-tabs-with :ready) 4))
    (agent-repl-roster-open-entry-named "two")
    ;; Act
    (agent-repl-roster-apply-push
     (agent-repl-test-roster--change
      5 4 (agent-repl-test-roster--interacted (agent-repl-test-roster--row "b" "two" :ready) 4242)))
    ;; Assert
    (should (equal (agent-repl-roster-row-instant-ms
                    (plist-get (agent-repl-roster-open-entry-named "two") :row) :last-interacted)
                   4242))))

;;;; ---- Tables built from a list ----

(ert-deftest agent-repl-test-roster-table-by-keys-every-item ()
  "Every item is found under the key its KEY function answers."
  (let ((table (agent-repl-roster--table-by #'car '(("a" . 1) ("b" . 2)))))
    (should (equal (list (gethash "a" table) (gethash "b" table) (hash-table-count table))
                   '(("a" . 1) ("b" . 2) 2)))))

(ert-deftest agent-repl-test-roster-table-by-keeps-the-later-of-a-shared-key ()
  "Two items under one key leave the later one."
  (should (equal (gethash "a" (agent-repl-roster--table-by #'car '(("a" . 1) ("a" . 2))))
                 '("a" . 2))))

(ert-deftest agent-repl-test-roster-table-by-compares-keys-by-equal ()
  "A key read back as a fresh but `equal' string finds its item."
  (should (equal (gethash (concat "a" "b") (agent-repl-roster--table-by #'car '(("ab" . 1))))
                 '("ab" . 1))))

(ert-deftest agent-repl-test-roster-tables-from-lists-share-table-by ()
  "The rows table, the nodes table and the open-entries index are each built by `agent-repl-roster--table-by'."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (let* ((roster (agent-repl-test-roster--two-tabs-with :ready))
           (agent-repl-roster-view roster))
      ;; Act
      (let ((counts (agent-repl-test-roster--counting-calls (agent-repl-roster--table-by)
                      (agent-repl-roster--rows-table (list (agent-repl-test-roster--row "a" "one" :ready)))
                      (agent-repl-roster--nodes-table roster)
                      (agent-repl-roster-open-entry-named "one"))))
        ;; Assert
        (should (equal counts '((agent-repl-roster--table-by . 3))))))))

(ert-deftest agent-repl-test-roster-open-index-keeps-the-first-entry-of-a-shared-name ()
  "Two open entries carrying one name: the lookup answers the first in walk order."
  (agent-repl-test-roster--with-editor
    ;; Arrange
    (cl-letf (((symbol-function 'agent-repl-roster--derive-open-entries)
               (lambda (_roster) (list '(:name "n" :ref (:id "first")) '(:name "n" :ref (:id "second"))))))
      ;; Act / Assert
      (should (equal (plist-get (plist-get (agent-repl-roster-open-entry-named "n") :ref) :id) "first")))))

(ert-deftest agent-repl-test-roster-the-grace-color-is-the-working-arms ()
  "The vocabulary's grace color is the color `:thinking' is painted."
  (let* ((json (json-read-file agent-repl-test--render-colors-path))
         (grace (alist-get 'color (alist-get 'vendor_wait_grace json))))
    (should (equal grace (alist-get :thinking agent-repl-status-color-table)))))

;;;; ---- A perspective killed outside agent-repl's teardown ends its tab ----

(defmacro agent-repl-test-roster--with-unasked-kill (asked &rest body)
  "Run BODY with the fold roster's tabs open and the persp boundary stubbed.
A perspective is its name here (`agent-repl--ws-persp-name' answers its
argument), and ASKED is the workspace whose kill is agent-repl's own."
  (declare (indent 1))
  `(agent-repl-test-roster--with-editor
     (agent-repl-test-roster--recording-saves
      (cl-letf (((symbol-function 'agent-repl--ws-persp-name) #'identity)
                ((symbol-function 'agent-repl--ws-persp-kill-asked-p)
                 (lambda (ws) (equal ws ,asked))))
        (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
        ,@body))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-tombstones-the-tab ()
  "A perspective killed outside agent-repl's teardown leaves no live tab behind."
  (agent-repl-test-roster--with-unasked-kill nil
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Assert
    (should-not (agent-repl--ws-by-ref-id "w2"))
    (should-not (agent-repl--ws-live-p "two"))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-marks-the-tombstone-released ()
  "The daemon still lists a workspace whose tab was killed here, so its next open is a re-hold."
  (agent-repl-test-roster--with-unasked-kill nil
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Assert
    (should (agent-repl--ws-get "two" :released))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-saves-the-composer ()
  "The composer is saved while the killed perspective's buffers still stand."
  (agent-repl-test-roster--with-unasked-kill nil
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Assert
    (should (equal saved '("two")))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-is-recorded-with-its-command ()
  "The end of a tab nobody in agent-repl asked for is recorded at INFO with the command."
  (agent-repl-test-roster--with-unasked-kill nil
    (let ((logs nil)
          (this-command '+workspace/kill))
      (agent-repl-test-roster--capturing 'agent-repl--emit-info
        ;; Act
        (agent-repl-roster--forget-unasked-persp-kill "two"))
      ;; Assert
      (should (member "elisp.roster.tab-unasked-kill: ws=two id=w2 command=+workspace/kill"
                      logs)))))

(ert-deftest agent-repl-test-roster-an-asked-kill-is-left-to-its-teardown ()
  "agent-repl's own kill leaves the tab to the teardown that asked for it."
  (agent-repl-test-roster--with-unasked-kill "two"
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Assert
    (should (equal (agent-repl--ws-by-ref-id "w2") "two"))
    (should (null saved))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-of-a-foreign-perspective-is-ignored ()
  "A perspective with no roster-owned tab is not the roster's to end."
  (agent-repl-test-roster--with-unasked-kill nil
    (agent-repl--ws-put "scratch" :project-dir "/w/scratch")
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "scratch")
    ;; Assert
    (should (agent-repl--ws-live-p "scratch"))
    (should (null saved))))

(ert-deftest agent-repl-test-roster-an-unasked-kill-of-a-tombstone-is-ignored ()
  "A perspective whose tab already ended is not ended twice."
  (agent-repl-test-roster--with-unasked-kill nil
    (agent-repl-roster--forget-unasked-persp-kill "two")
    (setq saved nil)
    ;; Act
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Assert
    (should (null saved))))

(ert-deftest agent-repl-test-roster-the-next-walk-reopens-a-tab-killed-unasked ()
  "The roster still lists the workspace, so its next walk opens the tab again."
  (agent-repl-test-roster--with-unasked-kill nil
    (agent-repl-roster--forget-unasked-persp-kill "two")
    ;; Act
    (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster nil))
    ;; Assert
    (should (equal (agent-repl--ws-by-ref-id "w2") "two"))
    (should-not (agent-repl--ws-get "two" :released))))

(ert-deftest agent-repl-test-roster-a-selection-of-a-tab-killed-unasked-switches-nowhere ()
  "A roster selecting a tab killed unasked has no tab to land on, so it switches nowhere."
  (agent-repl-test-roster--with-editor
    (cl-letf (((symbol-function 'agent-repl--ws-persp-name) #'identity)
              ((symbol-function 'agent-repl--ws-persp-kill-asked-p) #'ignore))
      ;; Arrange
      (setq agent-repl-test-roster--current-name "one")
      (agent-repl-roster-apply (agent-repl-test-roster--two-tabs "a"))
      (agent-repl-roster--forget-unasked-persp-kill "two")
      (setq agent-repl-roster-view
            (plist-put (copy-sequence agent-repl-roster-view) :current
                       (plist-get (agent-repl-test-roster--two-tabs "b") :current)))
      (let ((infos nil))
        (cl-letf (((symbol-function 'agent-repl--emit-info)
                   (agent-repl-test--record-into infos)))
          ;; Act
          (agent-repl-roster-apply-current))
        ;; Assert
        (should (null agent-repl-test-roster--switched))
        (should (member "elisp.roster.current: no tab yet id=b" infos))))))

;;;; ---- The steps every end of a tab shares ----

(ert-deftest agent-repl-test-roster-release-tab-forgets-the-open-before-the-save ()
  "Releasing a tab forgets its open, then saves its composer."
  (agent-repl-test-roster--with-editor
    (let (events)
      (cl-letf (((symbol-function 'agent-repl-open-tabs-forget)
                 (lambda (ws) (push (list :forget ws) events)))
                ((symbol-function 'agent-repl--input-save-unsent)
                 (lambda (ws) (push (list :save ws) events))))
        ;; Act
        (agent-repl-roster--release-tab "one"))
      ;; Assert
      (should (equal (reverse events) '((:forget "one") (:save "one")))))))

(ert-deftest agent-repl-test-roster-release-tab-records-a-failed-save-and-returns ()
  "A save that signals is recorded at ERROR and does not escape the release."
  (agent-repl-test-roster--with-editor
    (let ((errors nil))
      (cl-letf (((symbol-function 'agent-repl--input-save-unsent)
                 (lambda (_ws) (error "disk full")))
                ((symbol-function 'agent-repl--emit-error)
                 (agent-repl-test--record-into errors)))
        ;; Act
        (agent-repl-roster--release-tab "one"))
      ;; Assert
      (should (member "elisp.roster.tab-teardown-save-failed: ws=one error=disk full" errors)))))

(ert-deftest agent-repl-test-roster-tombstone-tab-marks-a-release ()
  "A released tombstone says the daemon still lists the workspace."
  (agent-repl-test-roster--with-editor
    (agent-repl--ws-put "one" :project-dir "/w/one")
    ;; Act
    (agent-repl-roster--tombstone-tab "one" 'released)
    ;; Assert
    (should-not (agent-repl--ws-live-p "one"))
    (should (eq (agent-repl--ws-get "one" :released) t))))

(ert-deftest agent-repl-test-roster-tombstone-tab-marks-no-release ()
  "A tombstone that is no release says so."
  (agent-repl-test-roster--with-editor
    (agent-repl--ws-put "one" :project-dir "/w/one")
    ;; Act
    (agent-repl-roster--tombstone-tab "one" nil)
    ;; Assert
    (should-not (agent-repl--ws-live-p "one"))
    (should-not (agent-repl--ws-get "one" :released))))

(ert-deftest agent-repl-test-roster-every-end-of-a-tab-shares-its-steps ()
  "The roster's teardown and an unasked kill both end a tab through the shared steps."
  (agent-repl-test-roster--with-unasked-kill nil
    (let (steps)
      (cl-letf (((symbol-function 'agent-repl-roster--release-tab)
                 (lambda (ws) (push (list :release ws) steps)))
                ((symbol-function 'agent-repl-roster--tombstone-tab)
                 (lambda (ws released) (push (list :tombstone ws (and released t)) steps))))
        ;; Act
        (agent-repl-roster--forget-unasked-persp-kill "two")
        (agent-repl-roster-reconcile (agent-repl-test-roster--fold-roster t)))
      ;; Assert
      (should (equal (reverse steps)
                     '((:release "two") (:tombstone "two" t)
                       (:release "two") (:tombstone "two" t)))))))

;;;; ---- The drawn rows ----

(ert-deftest agent-repl-test-roster-drawn-rows-open-drops-folded-and-untabbed-entries ()
  "The Open section's drawn rows are its entries but the folded and the untabbed."
  (cl-letf (((symbol-function 'agent-repl-roster-shown-section) (lambda (&rest _) :open))
            ((symbol-function 'agent-repl-roster-open-entries)
             (lambda (&rest _)
               (list (list :name "a") (list :name "folded" :folded t)
                     (list :name "lead" :untabbed t) (list :name "b")))))
    (should (equal (mapcar (lambda (row) (plist-get row :name))
                           (agent-repl-roster-drawn-rows '(:fake t)))
                   '("a" "b")))))

(ert-deftest agent-repl-test-roster-drawn-rows-merged-section-draws-none-by-name ()
  "A merged row is a bare ref with no name, so the merged section has none."
  (cl-letf (((symbol-function 'agent-repl-roster-shown-section) (lambda (&rest _) :recently-merged)))
    (should-not (agent-repl-roster-drawn-rows '(:fake t)))))

(ert-deftest agent-repl-test-roster-drawn-rows-with-folded-keeps-every-open-entry ()
  "WITH-FOLDED answers the whole walk, the places a walk standing on a fold steps from."
  (cl-letf (((symbol-function 'agent-repl-roster-shown-section) (lambda (&rest _) :open))
            ((symbol-function 'agent-repl-roster-open-entries)
             (lambda (&rest _) (list (list :name "a") (list :name "folded" :folded t)))))
    (should (equal (mapcar (lambda (row) (plist-get row :name))
                           (agent-repl-roster-drawn-rows '(:fake t) t))
                   '("a" "folded")))))
