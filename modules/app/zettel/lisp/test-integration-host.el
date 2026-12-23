;;; test-integration-host.el --- Integration: host.el against the fake daemon -*- lexical-binding: t; -*-

;;; Commentary:

;; Scenarios 3, 4, 5 (host half), 7 and 15 of elisp-fanout.md §14.
;;
;; 3.  The host stream: snapshot then whole-replace pushes; every composer arm
;;     resolving to its gate value; naming resolving to the display title;
;;     faults reaching the health surface; shim_attached false having NO
;;     treatment at all (a parked workspace is invisible by design).
;; 4.  The notification policy, which is EMACS'S — the daemon publishes the
;;     fact and never asks whether Emacs is focused.
;; 5.  The host half of a handover: `transferred' → AdoptHostWorkspace on the
;;     NEW connection, then the old stream cancelled, then re-subscribe.
;; 7.  `reload_webapp' reloading exactly one workspace's webview.
;; 15. A push missing a non-optional field: ERROR, dropped, stream standing.

;;; Code:

(require 'ert)
(require 'cl-lib)

(load (expand-file-name "test-integration-helpers.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

;; Production names this suite depends on (host.el, §7; status.el, §8;
;; frontend.el, §12; popup.el, §12; daemon-link.el, §6).
(declare-function zettel-workspace-host-register "host")
(declare-function zettel-workspace-host-select "host")
(declare-function zettel-workspace-host-subscribe "host")
(declare-function zettel-workspace-host-unsubscribe "host")
(declare-function zettel-workspace-host-forget "host")
(declare-function zettel-workspace-host-ref "host")
(declare-function zettel-workspace-host-conn "host")
(declare-function zettel-workspace-host-state "host")
(declare-function zettel-workspace-host-backfill "host")
(declare-function zettel-workspace-host-faults "host")
(declare-function zettel-workspace-host-composer-gate "host")
(declare-function zettel-workspace-host-display-title "host")
(declare-function zettel-workspace-connect-open "connect")
(declare-function zettel-workspace-connect-close "connect")
(declare-function zettel-workspace-frontend-reload-webview "frontend")
(declare-function zettel-workspace-frontend-reload-webapp "frontend")

(defmacro zettel-workspace-itest-host--with-page-views (page-urls &rest body)
  "Run BODY with every web view stubbed, pushing each page view's URL on PAGE-URLS.
Each workspace page is a web view of its own (webhost.el), so creating a
page is the observable: the URL its xwidget is made at.  The chrome view's
URL has no workspace and is not recorded.  The xwidget and its window are
external boundaries, so each view is a live temp buffer standing for it."
  (declare (indent 1))
  `(let ((views nil))
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace--frontend-xwidget-available-p) (lambda () t))
                   ((symbol-function 'zettel-workspace--frontend-page-views-available-p) (lambda () t))
                   ((symbol-function 'zettel-workspace--frontend-getenv) (lambda (_name) nil))
                   ((symbol-function 'zettel-workspace--frontend-make-webview-buffer)
                    (lambda (url)
                      (when (string-match-p "[?&]workspace=" url) (push url ,page-urls))
                      (let ((buf (generate-new-buffer "itest-page-view")))
                        (push buf views)
                        buf)))
                   ((symbol-function 'zettel-workspace--frontend-webview-live-widget)
                    (lambda (buf) (and (buffer-live-p buf) (intern (buffer-name buf)))))
                   ((symbol-function 'zettel-workspace--frontend-owned-widget)
                    (lambda (buf) (and (buffer-live-p buf) (intern (buffer-name buf)))))
                   ((symbol-function 'zettel-workspace--webview-watch-load) #'ignore)
                   ((symbol-function 'zettel-workspace--frontend-attach-hidden) #'ignore)
                   ((symbol-function 'zettel-workspace--frontend-resize-widget) #'ignore)
                   ((symbol-function 'zettel-workspace--frontend-widget-view-window) (lambda (_xw) nil))
                   ((symbol-function 'zettel-workspace--frontend-delete-dead-views) (lambda (_xw) 0))
                   ((symbol-function 'zettel-workspace--frontend-webview-process-id) (lambda (_xw) nil))
                   ((symbol-function 'zettel-workspace--frontend-kill-webview) #'kill-buffer)
                   ((symbol-function 'zettel-workspace-dividers-fix-fringes) #'ignore)
                   ;; A slot is made with its page only where the page is wanted
                   ;; (page-unload.el); this one is, as a working workspace's is.
                   ((symbol-function 'zettel-workspace-page-unload-wanted-p) (lambda (_ws) t)))
           ,@body)
       ;; THE SCENARIO'S PAGES END WITH IT: the tables are the editor's own,
       ;; and a page left in them is the next scenario's.
       (let ((zettel-workspace--webhost-killing t))
         (dolist (buf views) (when (buffer-live-p buf) (kill-buffer buf))))
       (dolist (table (list zettel-workspace--webhost-views zettel-workspace--webhost-incoming
                            zettel-workspace--webhost-pages zettel-workspace--webhost-held-back))
         (clrhash table)))))

(declare-function zettel-workspace-popup-open "popup")
(declare-function zettel-workspace-link-successor "daemon-link")
(declare-function zettel-workspace--ws-put "workspace")
(declare-function zettel-workspace--ws-switch "workspace")
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace-link-connect "daemon-link")
(declare-function zettel-workspace-link-teardown "daemon-link")
(declare-function zettel-workspace-wire-decode-watch-host-workspace-response "wire-host")
(declare-function zettel-workspace-status--set-marker "status")
(declare-function zettel-workspace-session-health "verbs")
(declare-function zettel-workspace--frontend-precreate-webview "frontend")
(declare-function zettel-workspace--frontend-xwidget-available-p "frontend")
(declare-function zettel-workspace--call-in-background-workspace "zettel-workspace-worktree")
(declare-function zettel-workspace-host-on-link-up "host")
(declare-function zettel-workspace-host-on-link-down "host")
(declare-function zettel-workspace--initialize-input-buffer "panels")
(declare-function zettel-workspace--create-buffer "core")
(declare-function zettel-workspace--input-buffer-name "core")
(declare-function zettel-workspace--input-buffer-name-for-id "panels")
(declare-function zettel-workspace--history-restore "history")
(defvar zettel-workspace-host-update-functions)
(defvar zettel-workspace-host-last-selected-id)
(defvar zettel-workspace-host-handover-retry-delay)
(defvar zettel-workspace-connect-unary-timeout-seconds)
(defvar zettel-workspace-link-up-functions)
(defvar zettel-workspace-link-down-functions)
(defvar zettel-workspace-link-handover-functions)
(defvar zettel-workspace-link-drain-functions)
(defvar zettel-workspace-link-no-daemon-functions)
(defvar zettel-workspace-link-drain)
(defvar zettel-workspace-link-drain-segment)
(defvar zettel-workspace-verbs-health-buffer)
(defvar zettel-workspace-itest-webview-urls)
(defvar zettel-workspace--input-buffer-re)
(defvar dired-directory)

(require 'url-util)

;;;; ---- Fixtures ----

(defconst zettel-workspace-itest-host--ws "itest-host-ws"
  "The Doom workspace name this suite's host state is keyed by.")

(defun zettel-workspace-itest-host--live (composer &rest overrides)
  "Return a HostWorkspace protojson alist whose session is LIVE.
COMPOSER is the composer arm's protojson key symbol (`open', `merging',
`draining', `restarting').  OVERRIDES replaces entries of
the live arm, so one test changes exactly one fact.

Every non-optional field is populated: an unset one is ILLEGAL on this
contract, so a fixture missing one would test the breach path by
accident."
  (let ((live (append overrides
                      `((generation . ((value . "gen-1")))
                        (shimAttached . t)
                        (claude . ((sessionId . "vendor-1")
                                   (configDir . "/home/itest/.claude")))
                        (backfill . ((done . ())))
                        (,composer . ())))))
    `((existing . ((id . ((value . "host-session-1")))
                   (live . ,live)))
      (naming . ()) (composerEntries . ()))))

(defun zettel-workspace-itest-host--push-host (daemon workspace-id host &optional snapshot)
  "Push HOST (a HostWorkspace alist) on DAEMON's host stream for WORKSPACE-ID."
  (zettel-workspace-itest--push daemon "host" `((host . ,host)) workspace-id snapshot))

(defmacro zettel-workspace-itest-host--with-subscription (daemon ref &rest body)
  "Register and subscribe the suite's workspace on DAEMON, then run BODY.
REF is bound to the WorkspaceRef the daemon minted.  The subscription is
always cancelled afterwards — a client cancel IS the graceful close.
No link stands in this suite, so the daemon the web view host belongs on
\(`zettel-workspace-webhost-daemon-conn') is DAEMON, the one the workspace
registered on."
  (declare (indent 2) (debug (form symbolp body)))
  `(let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon))))
     (unwind-protect
         (let ((,ref nil))
           (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
           (zettel-workspace-host-register
            conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
            (lambda (minted) (setq ,ref minted)))
           (zettel-workspace-itest--wait-until (lambda () ,ref) nil
                                         "RegisterWorkspace to answer")
           (zettel-workspace-host-subscribe conn zettel-workspace-itest-host--ws ,ref)
           (zettel-workspace-itest--await-subscriber
            ,daemon "host" (plist-get ,ref :id))
           (cl-letf (((symbol-function 'zettel-workspace-webhost-daemon-conn) (lambda () conn)))
             ,@body))
       ;; FORGET, not merely unsubscribe: host state is keyed by workspace
       ;; name and outlives a subscription by design, so leaving it behind
       ;; would let one scenario's pushed state answer the next scenario's
       ;; accessors -- which is exactly what a `no push yet' assertion means.
       (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-host--ws))
       (zettel-workspace-connect-close conn))))

(defun zettel-workspace-itest-host--push-invalid-context-strings (daemon)
  "Return every logged argument string from DAEMON's `elisp.rpc.push-invalid'
entries.  `zettel-workspace-rpc--stream' logs the offending push's RAW parsed
JSON
alist in its context (fanout §4: \"with the raw JSON in context\"); the
harness records that as `prin1-to-string' of each format argument under
one of its named `context' values (core.el's `zettel-workspace--log-record')."
  (zettel-workspace-itest--logged-context-strings daemon "elisp.rpc.push-invalid" "error"))

(defun zettel-workspace-itest-host--dired-buffer-for (dir)
  "Return a live dired buffer visiting DIR, or nil.
Used to observe `zettel-workspace-popup-open' UN-STUBBED: the shared subroutine
opens a directory with `dired-noselect', which this walks the buffer list
to find rather than assuming any particular buffer name."
  (seq-find (lambda (buf)
              (with-current-buffer buf
                (and (eq major-mode 'dired-mode)
                     (equal (file-name-as-directory (expand-file-name dired-directory))
                            (file-name-as-directory (expand-file-name dir))))))
            (buffer-list)))

;;;; ---- Scenario 3: the host stream ----

;;;; ---- Reading a record's values ----

(ert-deftest zettel-workspace-itest-host-context-strings-reads-every-string-value-in-order ()
  "The shared reader answers each record's string context values, in order."
  ;; Arrange
  (let ((records '(((context . ((ws . "alpha") (rows . 3) (arm . ":refused"))))
                   ((context . ((path . "/x")))))))
    ;; Act / Assert
    (should (equal (zettel-workspace-itest--context-strings records) '("alpha" ":refused" "/x")))))

(ert-deftest zettel-workspace-itest-host-context-strings-of-no-context-is-empty ()
  "A record with no context contributes nothing."
  ;; Act / Assert
  (should-not (zettel-workspace-itest--context-strings '(((message . "m"))))))

(ert-deftest zettel-workspace-itest-host-subscribes-once-per-open-workspace ()
  "One WatchHostWorkspace subscription exists per OPEN workspace.
elisp.md: there is no global host-workspace stream; the per-workspace
channel is a distinct type by ruling, which is why WatchDaemon exists
separately."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Assert.
      (should (equal 1 (length (zettel-workspace-itest--subscribers
                                daemon "host" (plist-get ref :id))))))))

(ert-deftest zettel-workspace-itest-host-echoes-the-registered-ref-on-subscribe ()
  "The subscription echoes the ref the daemon minted, verbatim.
A path is never an identity; the ref comes from RegisterWorkspace's
success and is handed back unchanged."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((body (car (zettel-workspace-itest--call-bodies daemon "WatchHostWorkspace"))))
        ;; Assert.
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                       (plist-get ref :id)))
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'dir)
                       (plist-get ref :dir)))))))

(ert-deftest zettel-workspace-itest-host-replays-the-snapshot-on-subscribe ()
  "A subscription receives the snapshot FIRST, then pushes.
Streams are \"now\", never \"since\": there is no resume token, so the
snapshot is how a fresh subscription learns the standing state."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let* ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
           (ref nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            (zettel-workspace-host-register conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
                                      (lambda (minted) (setq ref minted)))
            (zettel-workspace-itest--wait-until (lambda () ref) nil "RegisterWorkspace to answer")
            ;; The standing state is stored BEFORE anyone subscribes.
            (zettel-workspace-itest-host--push-host
             daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open) t)
            ;; Act.
            (zettel-workspace-host-subscribe conn zettel-workspace-itest-host--ws ref)
            ;; Assert.
            (zettel-workspace-itest--wait-until
             (lambda () (zettel-workspace-host-state zettel-workspace-itest-host--ws))
             nil "the snapshot to reach host state")
            (should (zettel-workspace-host-state zettel-workspace-itest-host--ws)))
        (ignore-errors (zettel-workspace-host-unsubscribe zettel-workspace-itest-host--ws))
        (zettel-workspace-connect-close conn)))))

(ert-deftest zettel-workspace-itest-host-push-whole-replaces-the-state ()
  "Each push replaces the host state WHOLE; nothing is merged.
PUSH CADENCE: event-driven, whole-view, no ticks — a consumer that
merged would keep a fact the daemon has retracted."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((id (plist-get ref :id)))
        (zettel-workspace-itest-host--push-host daemon id (zettel-workspace-itest-host--live 'open))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))
         nil "the first push's gate")
        ;; Act: a second, whole push carrying a different composer arm.
        (zettel-workspace-itest-host--push-host daemon id (zettel-workspace-itest-host--live 'merging))
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :merging))
         nil "the second push's gate")
        (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :merging))))))

(defun zettel-workspace-itest-host--assert-arm-resolves (arm expected)
  "Push a live session carrying composer ARM and assert it gates EXPECTED.
The RESOLVED ARM IS THE GATE (elisp.md): Emacs renders a fixed treatment
per arm and never maps values."
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) (zettel-workspace-itest-host--live arm))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) expected))
       nil (format "the %s arm to resolve to %s" arm expected))
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) expected)))))

(ert-deftest zettel-workspace-itest-host-open-arm-resolves-to-its-gate ()
  "The `open' composer arm resolves to the `:open' gate."
  (zettel-workspace-itest-host--assert-arm-resolves 'open :open))

(ert-deftest zettel-workspace-itest-host-merging-arm-resolves-to-its-gate ()
  "The `merging' composer arm resolves to the `:merging' gate."
  (zettel-workspace-itest-host--assert-arm-resolves 'merging :merging))

(ert-deftest zettel-workspace-itest-host-draining-arm-resolves-to-its-gate ()
  "The `draining' composer arm resolves to the `:draining' gate."
  (zettel-workspace-itest-host--assert-arm-resolves 'draining :draining))

(ert-deftest zettel-workspace-itest-host-restarting-arm-resolves-to-its-gate ()
  "The `restarting' composer arm resolves to the `:restarting' gate."
  (zettel-workspace-itest-host--assert-arm-resolves 'restarting :restarting))

(ert-deftest zettel-workspace-itest-host-session-none-gates-as-no-session ()
  "A registered workspace with no session ever created gates `:no-session'.
The gate exists only on the LIVE arm; the other standings are blocked by
their own nature, and the daemon starts or revives implicitly on submit."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) '((none . ()) (naming . ()) (composerEntries . ())))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :no-session))
       nil "the none arm to resolve to :no-session")
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :no-session)))))

(ert-deftest zettel-workspace-itest-host-terminal-standing-gates-as-terminal ()
  "A terminal session gates `:terminal'.
HostSessionTerminal carries only `rehydratable'; the composer's own
treatment for this gate is the composer suite's business."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       '((existing . ((id . ((value . "host-session-1")))
                      (terminal . ((rehydratable . t)))))
         (naming . ()) (composerEntries . ())))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :terminal))
       nil "the terminal arm to resolve to :terminal")
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :terminal)))))

(ert-deftest zettel-workspace-itest-host-gate-is-unknown-before-any-push ()
  "Before the first host push the gate is `:unknown', not `:open'.
No push yet is a distinct fact from an open composer; §7 has the composer
SEND under it while logging INFO, because the daemon is the authority."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Assert: subscribed, but nothing pushed yet.
      (should ref)
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :unknown)))))

(ert-deftest zettel-workspace-itest-host-shim-detached-keeps-the-gate-open ()
  "`shim_attached' false has NO treatment: a parked workspace looks live.
Hibernation does not exist on the wire — the frontend cannot distinguish
parked from idle, on purpose, and typing revives under the hood."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live 'open '(shimAttached . :false)))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))
       nil "a detached shim to still gate :open")
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open)))))

(ert-deftest zettel-workspace-itest-host-naming-title-becomes-the-display-title ()
  "`naming.title' names the workspace's buffers when it is present.
Naming sits BESIDE the session oneof because buffers need a name in every
standing; both fields are unset until derived."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       `((none . ()) (naming . ((slug . "itest-slug") (title . "Itest Title"))) (composerEntries . ())))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                         "Itest Title"))
       nil "naming.title to become the display title")
      (should (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                     "Itest Title")))))

(ert-deftest zettel-workspace-itest-host-naming-slug-is-the-title-fallback ()
  "With no title, `naming.slug' names the buffers.
Absence is expressed by field presence, never by an empty string, so an
unset title genuinely means \"not derived yet\"."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       `((none . ()) (naming . ((slug . "itest-slug"))) (composerEntries . ())))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                         "itest-slug"))
       nil "naming.slug to become the display title")
      (should (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                     "itest-slug")))))

(ert-deftest zettel-workspace-itest-host-standing-faults-are-exposed ()
  "Generation-scoped `faults' are exposed for doctor output.
HostFault carries a dynamic `detail' plus `opened_at_ms'; fault windows
scope to the generation, which is why the generation rides the live arm."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live
        'open '(faults . [((detail . "store socket unreachable")
                           (openedAtMs . "1735689600000")
                           (linkSevered . ()))])))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-faults zettel-workspace-itest-host--ws))
       nil "the standing fault to reach host state")
      (should (zettel-workspace-host-faults zettel-workspace-itest-host--ws)))))

(ert-deftest zettel-workspace-itest-host-backfill-failed-arm-is-exposed ()
  "The `backfill' arm is exposed as the never-blue signal it is.
Its four arms are none | pending | done | failed{detail}; the comment's
known gap is that a non-parse sidecar read error still shows as pending."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live
        'open '(backfill . ((failed . ((detail . "sidecar parse error")))))))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-backfill zettel-workspace-itest-host--ws) :failed))
       nil "the failed backfill arm")
      (should (eq (zettel-workspace-host-backfill zettel-workspace-itest-host--ws) :failed)))))

(ert-deftest zettel-workspace-itest-host-every-backfill-arm-resolves-to-its-keyword ()
  "Each of `backfill''s four arms exposes its own keyword, not just `failed'.
proto `HostBackfill': \"THE ARM IS THE STATE\" — none | pending | done |
failed{detail} are four distinct facts and a suite that only ever drives
`failed' cannot tell a decoder collapsing them apart from one that keeps
them straight."
  ;; Arrange: the four arms the proto declares.
  (let ((cases '((none . :none) (pending . :pending) (done . :done)
                 (failed . :failed))))
    (zettel-workspace-itest--with-fake-daemon daemon
      (zettel-workspace-itest-host--with-subscription daemon ref
        (dolist (case cases)
          (let* ((arm (car case))
                 (expected (cdr case))
                 (payload (if (eq arm 'failed) '((detail . "sidecar parse error")) '())))
            ;; Act.
            (zettel-workspace-itest-host--push-host
             daemon (plist-get ref :id)
             (zettel-workspace-itest-host--live 'open `(backfill . ((,arm . ,payload)))))
            ;; Assert.
            (zettel-workspace-itest--wait-until
             (lambda () (eq (zettel-workspace-host-backfill zettel-workspace-itest-host--ws) expected))
             nil (format "the %s backfill arm" arm))
            (should (eq (zettel-workspace-host-backfill zettel-workspace-itest-host--ws) expected))))))))

(ert-deftest zettel-workspace-itest-host-live-with-no-vendor-conversation-is-accepted ()
  "A LIVE session with `vendor_info' entirely unset is a legal push, not a breach.
proto `HostSessionLive.vendor_info': \"Unset while no vendor conversation
exists yet.\"  A decoder treating this oneof as required would refuse every
freshly-started session's very first host push."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: a live push with no `claude' arm (or any other vendor arm) at all.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       `((existing . ((id . ((value . "host-session-1")))
                      (live . ((generation . ((value . "gen-1")))
                               (shimAttached . t)
                               (backfill . ((done . ())))
                               (open . ())))))
         (naming . ()) (composerEntries . ())))
      ;; Assert: the gate resolves normally — this is an accepted push.
      (zettel-workspace-itest--wait-until
       (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))
       nil "a vendorless live push to still gate :open")
      (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))

(ert-deftest zettel-workspace-itest-host-naming-absent-falls-back-to-the-row-name ()
  "With `naming' entirely empty, buffers are named from the roster row name.
fanout §7: \"buffer titles use `naming.title', else `naming.slug', else the
row name\" — `zettel-workspace-itest-host--ws' stands in for that row name here,
since the suite has no separate roster row of its own."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: the fixture's `naming' is already the empty message.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                         zettel-workspace-itest-host--ws))
       nil "absent naming to fall back to the row name")
      (should (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                     zettel-workspace-itest-host--ws)))))

(ert-deftest zettel-workspace-itest-host-standing-faults-reach-the-health-buffer ()
  "`zettel-workspace-session-health' prints the host stream's standing fault
detail.
fanout §14 scenario 3 / verbs.el §9: SessionHealth renders \"the host
stream's standing faults for the workspace\" beside the pulled verdict — a
doctor reading only the accessor, never the rendered buffer, would miss a
regression that drops the fault from the printed report."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest--script daemon "SessionHealth" '((success . ((healthy . ())))))
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live
        'open '(faults . [((detail . "store socket unreachable")
                           (openedAtMs . "1735689600000")
                           (linkSevered . ()))])))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-faults zettel-workspace-itest-host--ws))
       nil "the standing fault to reach host state")
      (when (get-buffer zettel-workspace-verbs-health-buffer) (kill-buffer zettel-workspace-verbs-health-buffer))
      ;; Act.
      (zettel-workspace-session-health zettel-workspace-itest-host--ws)
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (get-buffer zettel-workspace-verbs-health-buffer)
              (with-current-buffer zettel-workspace-verbs-health-buffer
                (string-match-p "store socket unreachable" (buffer-string)))))
       nil "the standing fault's detail to reach the health buffer")
      (should (with-current-buffer zettel-workspace-verbs-health-buffer
                (string-match-p "store socket unreachable" (buffer-string)))))))

(defun zettel-workspace-itest-host--composer-arm-of (host)
  "Return HOST's live composer arm keyword, or nil.
Mirrors host.el's own private walk (`zettel-workspace-host--live') so the hook
test below can inspect the exact plist the hook was called with, rather
than the accessor's CURRENT (possibly later) state."
  (let ((session (plist-get host :session)))
    (when (eq (plist-get session :arm) :existing)
      (let ((standing (plist-get (plist-get session :value) :standing)))
        (when (eq (plist-get standing :arm) :live)
          (plist-get (plist-get (plist-get standing :value) :composer) :arm))))))

(ert-deftest zettel-workspace-itest-host-update-functions-runs-after-every-host-push ()
  "`zettel-workspace-host-update-functions' runs with (WS HOST-PLIST) after each
push.
fanout §7: \"`zettel-workspace-host-update-functions' (WS HOST-PLIST) runs after
every host push.\""
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((calls nil)
            (zettel-workspace-host-update-functions nil))
        (add-hook 'zettel-workspace-host-update-functions
                  (lambda (ws host) (push (cons ws host) calls)))
        ;; Act: two whole pushes, carrying different composer arms.
        (zettel-workspace-itest-host--push-host
         daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
        (zettel-workspace-itest--wait-until (lambda () calls) nil "the first hook invocation")
        (zettel-workspace-itest-host--push-host
         daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'merging))
        (zettel-workspace-itest--wait-until (lambda () (= 2 (length calls))) nil
                                      "the second hook invocation")
        ;; Assert: two invocations, WS on both, carrying the decoded plists
        ;; in push order.
        (should (= 2 (length calls)))
        (let ((ordered (reverse calls)))
          (should (equal (mapcar #'car ordered)
                         (list zettel-workspace-itest-host--ws zettel-workspace-itest-host--ws)))
          (should (eq (zettel-workspace-itest-host--composer-arm-of (cdr (nth 0 ordered))) :open))
          (should (eq (zettel-workspace-itest-host--composer-arm-of (cdr (nth 1 ordered))) :merging)))))))

(ert-deftest zettel-workspace-itest-host-unsubscribe-cancels-the-daemon-side-subscriber ()
  "`(zettel-workspace-host-unsubscribe WS)' empties the daemon's subscriber list.
fanout §7: \"one WatchHostWorkspace per open workspace; unsubscribe
cancels.\""
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (should (equal 1 (length (zettel-workspace-itest--subscribers
                                daemon "host" (plist-get ref :id)))))
      ;; Act.
      (zettel-workspace-host-unsubscribe zettel-workspace-itest-host--ws)
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda () (null (zettel-workspace-itest--subscribers daemon "host" (plist-get ref :id))))
       nil "the daemon to observe the unsubscribe")
      (should (null (zettel-workspace-itest--subscribers daemon "host" (plist-get ref :id)))))))

(ert-deftest zettel-workspace-itest-host-register-error-arm-answers-on-done-with-nil ()
  "RegisterWorkspace's error arm calls ON-DONE with nil and logs ERROR.
fanout §7: \"error arm → `zettel-workspace--error' and ON-DONE nil.\""
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "RegisterWorkspace"
                              '((error . ((notAWorktree . ())))))
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (done-called nil)
          (result :never))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            ;; Act.
            (zettel-workspace-host-register
             conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
             (lambda (ref) (setq done-called t result ref)))
            (zettel-workspace-itest--wait-until (lambda () done-called) nil
                                          "RegisterWorkspace to answer")
            ;; Assert.
            (should (null result))
            (should (zettel-workspace-itest--logged-p daemon "elisp.host.register-refused" "error")))
        (zettel-workspace-connect-close conn)))))

(ert-deftest zettel-workspace-itest-host-select-sends-the-ref-and-records-it ()
  "A tab switch sends SelectWorkspace echoing the ref.
The daemon stamps `current', records last-selected and CLEARS the
attention marker; Emacs's ordinary tab switch is the clearing act and no
dedicated ack verb exists."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-host-select zettel-workspace-itest-host--ws)
      (zettel-workspace-itest--await-call daemon "SelectWorkspace")
      ;; Assert.
      (let ((body (car (zettel-workspace-itest--call-bodies daemon "SelectWorkspace"))))
        (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                       (plist-get ref :id)))
        (should (equal zettel-workspace-host-last-selected-id (plist-get ref :id)))))))

;;;; ---- Scenario 7: reload_webapp ----

(ert-deftest zettel-workspace-itest-host-reload-webapp-reloads-that-workspace ()
  "`reload_webapp' reloads against the SAME daemon, naming the build it brings.
No address rides it, because the daemon is not changing.  It is a PUSH,
never a terminal frame."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((reloaded nil))
        (cl-letf (((symbol-function 'zettel-workspace-frontend-reload-webapp)
                   (lambda (ws build) (push (list ws build) reloaded))))
          ;; Act.
          (zettel-workspace-itest--push daemon "host" '((reloadWebapp . ((webappBuild . "Web2"))))
                                  (plist-get ref :id))
          ;; Assert.
          (zettel-workspace-itest--wait-until (lambda () reloaded) nil "the webview reload")
          (should (equal reloaded (list (list zettel-workspace-itest-host--ws "Web2")))))))))

(ert-deftest zettel-workspace-itest-host-reload-webapp-leaves-the-stream-standing ()
  "A `reload_webapp' push does not end the stream.
`transferred' and `reload_webapp' are PUSHES, not endings — a standing
stream stands until the CLIENT cancels."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (cl-letf (((symbol-function 'zettel-workspace-frontend-reload-webapp) (lambda (_ws _build) nil)))
        ;; Act.
        (zettel-workspace-itest--push daemon "host" '((reloadWebapp . ()))
                                (plist-get ref :id))
        (zettel-workspace-itest--await-call daemon "WatchHostWorkspace")
        ;; Assert: the subscription is still registered on the daemon side.
        (should (equal 1 (length (zettel-workspace-itest--subscribers
                                  daemon "host" (plist-get ref :id)))))))))

(ert-deftest zettel-workspace-itest-host-open-in-editor-uses-the-shared-popup ()
  "`open_in_editor' reaches the ONE shared editor-popup subroutine.
Divergence between call sites is a defect: the consistency requirement is
code-level, the same ruling as the blink cadence.  Nothing acks."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((opened nil))
        (cl-letf (((symbol-function 'zettel-workspace-popup-open)
                   (lambda (path &optional line) (push (list path line) opened))))
          ;; Act.
          (zettel-workspace-itest--push
           daemon "host"
           `((openInEditor . ((path . ,(expand-file-name "plan.md" (zettel-workspace-itest--fixture-dir "itest-host-ws"))) (line . 42))))
           (plist-get ref :id))
          ;; Assert: the uint32 line rides through as a number.
          (zettel-workspace-itest--wait-until (lambda () opened) nil "the editor popup")
          (should (equal (car opened) (list (expand-file-name "plan.md" (zettel-workspace-itest--fixture-dir "itest-host-ws")) 42))))))))

(ert-deftest zettel-workspace-itest-host-open-in-editor-directory-with-no-line-opens-dired ()
  "An `open_in_editor' push with a directory and no `line' opens it in dired.
proto `HostOpenInEditor.line': \"UNSET = the file's top (or a directory).\"
fanout §7: \"`open_in_editor' ... a directory opens in dired.  Log INFO
with the path.\"  Runs the REAL `zettel-workspace-popup-open', not a stub — the
sibling test above proves only that host.el calls the shared subroutine,
never that the subroutine itself does the right thing with a directory."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((dir (make-temp-file "zettel-workspace-itest-open-in-editor-" t)))
        (unwind-protect
            (progn
              ;; Act: no `line' field at all, and the real popup subroutine.
              (zettel-workspace-itest--push
               daemon "host" `((openInEditor . ((path . ,dir))))
               (plist-get ref :id))
              ;; Assert: a dired buffer for DIR.
              (zettel-workspace-itest--wait-until
               (lambda () (zettel-workspace-itest-host--dired-buffer-for dir))
               nil "the directory to open in dired")
              (should (zettel-workspace-itest-host--dired-buffer-for dir))
              ;; Assert: the INFO log carries the path.
              (zettel-workspace-itest--await-log daemon "elisp.host.open-in-editor" "info")
              (should (seq-some
                       (lambda (record)
                         (string-match-p (regexp-quote dir) (or (alist-get 'message record) "")))
                       (zettel-workspace-itest--log-entries daemon "elisp.host.open-in-editor" "info"))))
          (let ((buf (zettel-workspace-itest-host--dired-buffer-for dir)))
            (when (buffer-live-p buf) (kill-buffer buf)))
          (delete-directory dir t))))))

(ert-deftest zettel-workspace-itest-host-webview-url-carries-workspace-dir-and-log-level ()
  "The URL carries workspace identity plus the page's logging threshold.
Kickoff ruling: \"The webview URL is `http://<daemon.addr>/?workspace=<id>
&dir=<dir>'.\"  The page names its editor (`editor', this Emacs's
identity), and logging adds `log_level'; no `composer' flag or other view
state rides this suite's non-dev-mode mount.  The HOST is the workspace's
own `ws-<id>.localhost' on the daemon's port (2026-09-23): pages sharing
the daemon's bare address shared WebKit's six-connection pool, and six
standing page streams starved every later request."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace--ws-put zettel-workspace-itest-host--ws :frontend 'gui)
      (let ((held nil))
        (zettel-workspace-itest-host--with-page-views held
          ;; Act.
          (should (eq (zettel-workspace--frontend-precreate-webview zettel-workspace-itest-host--ws) :created))
          ;; Assert.
          (should (equal held
                         (list (format "http://ws-%s.localhost:%s/?workspace=%s&dir=%s&editor=%s&log_level=info"
                                      (zettel-workspace--frontend-page-host-label (plist-get ref :id))
                                      (car (last (split-string (zettel-workspace-itest-daemon-address daemon) ":")))
                                      (url-hexify-string (plist-get ref :id))
                                      (url-hexify-string (plist-get ref :dir))
                                      (url-hexify-string (zettel-workspace-editor-instance)))))))))))

;;;; ---- Scenario 5, host half: the handover ----

(ert-deftest zettel-workspace-itest-host-transferred-adopts-on-the-successor ()
  "`transferred' → AdoptHostWorkspace on the NEW connection.
Ordering is enforced BY REFUSAL, not convention: the old stream is
cancelled only once the adopt succeeds."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                ;; Assert: the adopt landed on the SUCCESSOR, not the old daemon.
                (zettel-workspace-itest--await-call successor "AdoptHostWorkspace")
                (let ((body (car (zettel-workspace-itest--call-bodies
                                  successor "AdoptHostWorkspace"))))
                  (should (equal (zettel-workspace-itest--body-field body 'workspace 'id)
                                 (plist-get ref :id))))
                (should (null (zettel-workspace-itest--calls primary "AdoptHostWorkspace"))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-resubscribes-on-the-successor ()
  "After adopting, the workspace's stream is re-opened on the successor.
Emacs's obligation, in order: adopt on the new connection, cancel the old
stream, re-subscribe on the new one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                ;; Assert.
                (zettel-workspace-itest--await-subscriber successor "host" (plist-get ref :id))
                (should (equal 1 (length (zettel-workspace-itest--subscribers
                                          successor "host" (plist-get ref :id))))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-cancels-the-old-stream ()
  "The OLD daemon observes its stream going away once adoption succeeded.
A client cancel is the graceful close, and the old daemon sees exactly
that — no verb announces it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                ;; Assert.
                (zettel-workspace-itest--wait-until
                 (lambda () (null (zettel-workspace-itest--subscribers
                                   primary "host" (plist-get ref :id))))
                 nil "the old daemon to observe the cancel")
                (should (null (zettel-workspace-itest--subscribers
                               primary "host" (plist-get ref :id)))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-adopts-before-cancelling-the-old-stream ()
  "Ordering is enforced BY OBSERVING THE IN-FLIGHT ADOPT, not by convention.
elisp.md: \"Emacs's obligation, in order: call `AdoptHostWorkspace' ... then
cancel the old stream and re-subscribe on the new connection.\"  The gate
withholds the adopt's ANSWER (the call is still recorded) so the scenario
can assert the old stream is STILL standing and the new one has NO
subscriber yet, then release it and assert the re-subscribe follows."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                (zettel-workspace-itest--gate successor "AdoptHostWorkspace")
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                (zettel-workspace-itest--await-call successor "AdoptHostWorkspace")
                ;; Assert: the adopt is IN FLIGHT — the old stream still
                ;; stands and the successor has not been subscribed yet.
                (should (equal 1 (length (zettel-workspace-itest--subscribers
                                          primary "host" (plist-get ref :id)))))
                (should (equal 0 (length (zettel-workspace-itest--subscribers
                                          successor "host" (plist-get ref :id)))))
                ;; Act: let the adopt answer.
                (zettel-workspace-itest--release-gate successor "AdoptHostWorkspace")
                ;; Assert: the re-subscribe follows, and only then.
                (zettel-workspace-itest--await-subscriber successor "host" (plist-get ref :id))
                (zettel-workspace-itest--wait-until
                 (lambda () (null (zettel-workspace-itest--subscribers
                                   primary "host" (plist-get ref :id))))
                 nil "the old stream to be cancelled after the adopt lands")
                (should (null (zettel-workspace-itest--subscribers
                               primary "host" (plist-get ref :id)))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-adopt-error-keeps-the-old-stream ()
  "AdoptHostWorkspace's error arm logs ERROR and keeps the OLD stream standing.
fanout §7: \"error arm → ERROR log, keep the old stream.\"  The scripted
refusal names a REAL cause arm: `AdoptHostWorkspaceError.cause' is a
oneof over the daemon\='s own refusal sites, so an error carrying no arm
at all is not a legal message and is refused as a contract breach one
layer earlier (`elisp.rpc.response-invalid'), which would test the
decoder rather than this arm."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                (zettel-workspace-itest--script
                 successor "AdoptHostWorkspace"
                 '((error . ((unknownWorkspace . ())))))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                ;; Assert.
                (zettel-workspace-itest--await-log primary "elisp.host.adopt-refused" "error")
                (should (zettel-workspace-itest--logged-p primary "elisp.host.adopt-refused" "error"))
                (should (equal 1 (length (zettel-workspace-itest--subscribers
                                          primary "host" (plist-get ref :id)))))
                (should (equal 0 (length (zettel-workspace-itest--subscribers
                                          successor "host" (plist-get ref :id))))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-updates-the-workspace-conn ()
  "After a successful transfer, `zettel-workspace-host-conn' names the SUCCESSOR.
fanout §7: \"success → cancel the old stream, subscribe on NEW, update
`:conn'.\"  A verb sent afterwards (SelectWorkspace) must land on the
successor's own recorded calls, never the old daemon's."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                (zettel-workspace-itest--await-subscriber successor "host" (plist-get ref :id))
                ;; Assert: `:conn' is the successor.
                (should (eq (zettel-workspace-host-conn zettel-workspace-itest-host--ws) successor-conn))
                ;; Act: a tab switch after the transfer.
                (zettel-workspace-host-select zettel-workspace-itest-host--ws)
                ;; Assert: it lands on the successor, never the old daemon.
                (zettel-workspace-itest--await-call successor "SelectWorkspace")
                (should (null (zettel-workspace-itest--calls primary "SelectWorkspace"))))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferred-adopts-through-the-real-link ()
  "The handover runs end to end through `daemon-link.el', with NO stub anywhere.
On one shared address the stand-down names the primary\='s own address, so
the real link dials no second daemon, and the transfer\='s adopt goes out
on the real primary connection, which forwards it to the adopting daemon
\=(docs/investigations/2026-11-18-stable-sockets-design.md)."
  ;; Arrange: connect the link for real, isolated from every OTHER global
  ;; link hook so only this scenario's own reactions run.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (let ((zettel-workspace-link-up-functions nil)
            (zettel-workspace-link-down-functions nil)
            (zettel-workspace-link-handover-functions nil)
            (zettel-workspace-link-drain-functions nil)
            (zettel-workspace-link-no-daemon-functions nil)
            (zettel-workspace-link-drain nil)
            (zettel-workspace-link-drain-segment nil))
        (unwind-protect
            (progn
              (zettel-workspace-link-connect)
              (zettel-workspace-itest--await-subscriber primary "daemon")
              ;; Act: the stand-down names the shared address, then the
              ;; workspace is released.
              (zettel-workspace-itest-host--announce primary (zettel-workspace-itest-daemon-address primary))
              (zettel-workspace-itest--push primary "host" '((transferred . ())) (plist-get ref :id))
              ;; Assert: the adopt rides the real primary, and no second
              ;; daemon was dialed.
              (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
              (should-not (zettel-workspace-link-successor))
              (should-not (zettel-workspace-link-successor-pending-p))
              (should (= 1 (length (zettel-workspace-itest--subscribers primary "daemon")))))
          (zettel-workspace-link-teardown))))))
;;;; ---- Scenario 15: validation ----

(ert-deftest zettel-workspace-itest-host-push-without-naming-is-refused ()
  "A HostWorkspace push missing `naming' is a contract breach: ERROR, dropped.
THE VALIDATION INVARIANT on the consumer side: a push carrying an unset
non-optional field makes the consumer raise a loud error itself."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: a legal-JSON push with no `naming' at all.
      (zettel-workspace-itest--push daemon "host" '((host . ((none . ()))))
                              (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))

(ert-deftest zettel-workspace-itest-host-invalid-push-leaves-the-stream-standing ()
  "A dropped push does not end the stream; the next one still arrives.
The stream continues by design — one bad frame is not a reason to lose
every later fact about the workspace."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((id (plist-get ref :id)))
        (zettel-workspace-itest--push daemon "host" '((host . ((none . ())))) id)
        (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
        ;; Act: a well-formed push after the bad one.
        (zettel-workspace-itest-host--push-host daemon id (zettel-workspace-itest-host--live 'open))
        ;; Assert.
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))
         nil "the push after the invalid one")
        (should (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :open))))))

(ert-deftest zettel-workspace-itest-host-push-with-unset-session-oneof-is-refused ()
  "A HostWorkspace push with an unset `session' oneof is a contract breach.
fanout §0: \"a push ... with an unset oneof ... is a contract breach: signal
`zettel-workspace-wire-error' and log ERROR.\"  `/_fake/push' does not itself
enforce this invariant (only unknown-field strictness), so this pins
ELISP's own decoder, not the fake's."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: `naming' present, but neither `none' nor `existing' set.
      (zettel-workspace-itest--push daemon "host" '((host . ((naming . ()) (composerEntries . ()))))
                              (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      ;; Assert (fanout §4): the context carries the RAW pushed JSON.
      (should (seq-some (lambda (arg) (string-match-p "naming" arg))
                        (zettel-workspace-itest-host--push-invalid-context-strings daemon))))))

(ert-deftest zettel-workspace-itest-host-push-existing-without-id-is-refused ()
  "`existing' without its non-optional `id' is a contract breach.
proto `HostSessionExisting.id': a required message field; fanout §2: \"a
non-optional MESSAGE field absent → `zettel-workspace-wire-error'.\""
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: `existing.live' well-formed, but `existing.id' entirely absent.
      (zettel-workspace-itest--push
       daemon "host"
       '((host . ((existing . ((live . ((generation . ((value . "gen-1")))
                                        (shimAttached . t)
                                        (backfill . ((done . ())))
                                        (open . ())))))
                  (naming . ()) (composerEntries . ()))))
       (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (seq-some (lambda (arg) (string-match-p "live" arg))
                        (zettel-workspace-itest-host--push-invalid-context-strings daemon))))))

(ert-deftest zettel-workspace-itest-host-push-existing-with-unset-standing-is-refused ()
  "`existing' with neither `live' nor `terminal' set is a contract breach.
proto `HostSessionExisting.standing': \"THE ARM IS THE STANDING\" — an
unset oneof here is as much a breach as anywhere else in the contract."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: `existing.id' present, but its `standing' oneof is unset.
      (zettel-workspace-itest--push
       daemon "host"
       '((host . ((existing . ((id . ((value . "host-session-1")))))
                  (naming . ()) (composerEntries . ()))))
       (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
      (should (seq-some (lambda (arg) (string-match-p "host-session-1" arg))
                        (zettel-workspace-itest-host--push-invalid-context-strings daemon))))))

(ert-deftest zettel-workspace-itest-host-retired-notification-arm-is-refused ()
  "The retired `notification' push is not a field this Emacs decodes.
Field 2 of WatchHostWorkspaceResponse is reserved: desktop banners are the
daemon's, so a push naming it is a contract breach, logged and dropped
with the stream left standing."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: the fake refuses to serve a push its own types reject, so the
      ;; retired arm is proved unservable at the daemon's edge.
      (let ((result (zettel-workspace-itest--control
                     daemon "/_fake/push"
                     (json-serialize
                      `((stream . "host") (workspace_id . ,(plist-get ref :id))
                        (message . ((notification . ((text . "x"))))))))))
        ;; Assert.
        (should (equal (car result) 400))
        (should (equal 1 (length (zettel-workspace-itest--subscribers
                                  daemon "host" (plist-get ref :id)))))))))

(ert-deftest zettel-workspace-itest-host-unknown-push-arm-is-refused ()
  "The DECODER ALONE refuses any `WatchHostWorkspaceResponse' push arm the
schema does not declare — a decoder pin, not a control-plane one.
Asserting only that the fake's `/_fake/push' answers 400 for an unknown
arm (the fake's own protojson strictness) would pass against ANY elisp,
including one whose decoder has no such check at all; calling elisp's own
`zettel-workspace-wire-decode-watch-host-workspace-response' directly is what
actually pins IT."
  ;; Arrange / Act / Assert.
  (should-error
   (zettel-workspace-wire-decode-watch-host-workspace-response '((hibernated . nil)))
   :type 'zettel-workspace-wire-error))

;;;; ---- Audit-2 additions (R-SUITE-2) ----
;;
;; Findings 6-16 of docs/overhaul/reports/elisp-suite-audit-2.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.

(declare-function zettel-workspace-host-stream "host")
(declare-function zettel-workspace-host-handle-refusal "host")
(declare-function zettel-workspace-link-successor "daemon-link")
(declare-function zettel-workspace-link-successor-pending-p "daemon-link")
(declare-function zettel-workspace-host--recorded-conn "host" (ws))
(declare-function zettel-workspace-link-dial-successor "daemon-link")
(declare-function zettel-workspace-connect-connection-address "connect")
(declare-function zettel-workspace--ws-get "workspace")
(defvar persp-activated-functions)
(defvar persp-before-deactivate-functions)

(defun zettel-workspace-itest-host--announce (daemon address)
  "Push `shutdown_announced' on DAEMON's daemon stream naming ADDRESS.
The host suite's own copy of the announcement: the refusal-driven
handover paths need a REAL dual attach through `daemon-link.el', and the
link suite's helper is not loaded here."
  (zettel-workspace-itest--push
   daemon "daemon"
   `((shutdownAnnounced
      . ((address . ,address)
         (cause . ((selfMergeRollout . ())))
         (expectedOutageMs . "1500")
         (mintedAtMs . ,(format "%d" (truncate (* 1000 (float-time))))))))))

(defmacro zettel-workspace-itest-host--with-link-and-subscription (daemon ref &rest body)
  "Stand a real link on DAEMON and subscribe the suite's workspace on it.
The refusal-driven handover needs BOTH: `zettel-workspace-link-dial-successor'
attaches the successor to the link's own primary, and the acceptance seam
that wakes a deferred adopt is the link's handover hook.  Every link hook
is scratch-bound, so only this scenario's reactions run."
  (declare (indent 2) (debug (form symbolp body)))
  `(let ((zettel-workspace-link-up-functions nil)
         (zettel-workspace-link-down-functions nil)
         (zettel-workspace-link-handover-functions nil)
         (zettel-workspace-link-drain-functions nil)
         (zettel-workspace-link-no-daemon-functions nil)
         (zettel-workspace-link-drain nil)
         (zettel-workspace-link-drain-segment nil))
     (unwind-protect
         (progn
           (zettel-workspace-link-connect)
           (zettel-workspace-itest--await-subscriber ,daemon "daemon")
           (zettel-workspace-itest-host--with-subscription ,daemon ,ref ,@body))
       (zettel-workspace-link-teardown))))

(defmacro zettel-workspace-itest-host--with-two-subscriptions (daemon ref-a ref-b &rest body)
  "Register and subscribe TWO workspaces on DAEMON, then run BODY.
REF-A and REF-B are bound to the refs the daemon minted for
`zettel-workspace-itest-host--ws' and its `-b' sibling.  Ownership and
per-workspace fan-out are only observable with a second workspace in the
picture: with one, a broadcast implementation is indistinguishable from a
targeted one."
  (declare (indent 3) (debug (form symbolp symbolp body)))
  `(let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon)))
         (ws-b (concat zettel-workspace-itest-host--ws "-b")))
     (unwind-protect
         (let ((,ref-a nil) (,ref-b nil))
           (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
           (zettel-workspace--ws-put ws-b :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws-b"))
           (zettel-workspace-host-register conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
                                     (lambda (minted) (setq ,ref-a minted)))
           (zettel-workspace-host-register conn (zettel-workspace-itest--fixture-dir "itest-host-ws-b")
                                     (lambda (minted) (setq ,ref-b minted)))
           (zettel-workspace-itest--wait-until (lambda () (and ,ref-a ,ref-b)) nil
                                         "both RegisterWorkspace calls to answer")
           (zettel-workspace-host-subscribe conn zettel-workspace-itest-host--ws ,ref-a)
           (zettel-workspace-host-subscribe conn ws-b ,ref-b)
           (zettel-workspace-itest--await-subscriber ,daemon "host" (plist-get ,ref-a :id))
           (zettel-workspace-itest--await-subscriber ,daemon "host" (plist-get ,ref-b :id))
           ,@body)
       (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-host--ws))
       (ignore-errors (zettel-workspace-host-forget ws-b))
       (zettel-workspace-connect-close conn))))

;; audit-2 #8
(ert-deftest zettel-workspace-itest-host-handover-adopts-on-the-successor-and-reloads-no-page ()
  "A handover's adopt reaches the successor, and no page is reloaded for it.
The page is the rendezvous\='s other participant and adopts itself in
place on its own transfer notice (owner ruling, 2026-11-22), so the
host\='s adopt waits on nothing Emacs produces."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor)))
              (reloaded nil))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-frontend-reload-webview)
                         (lambda (_ws) (setq reloaded t))))
                ;; Act.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref :id))
                ;; Assert.
                (zettel-workspace-itest--await-call successor "AdoptHostWorkspace")
                (should-not reloaded))
            (zettel-workspace-connect-close successor-conn)))))))

(ert-deftest zettel-workspace-itest-host-transferring-away-without-address-is-a-breach ()
  "`transferring_away' carrying NO address is a breach: ERROR, no dial.
`address' is a plain string on the wire, so an empty one is the daemon's
zero value rather than an absence it is allowed to send.  There is
nothing to dial, and dialing anything would be inventing a daemon."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-link-and-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (zettel-workspace-itest--script primary "SelectWorkspace"
                                  '((error . ((transferringAway . ())))))
        ;; Act.
        (zettel-workspace-host-select zettel-workspace-itest-host--ws)
        ;; Assert.
        (zettel-workspace-itest--await-log
         primary "elisp.host.transferring-away-without-address" "error")
        (should (null (zettel-workspace-link-successor)))
        (should (null (zettel-workspace-itest--subscribers successor "daemon")))
        (should (null (zettel-workspace-itest--calls successor "AdoptHostWorkspace")))))))

;; audit-2 #10
(ert-deftest zettel-workspace-itest-host-transfer-of-one-workspace-leaves-the-other ()
  "A `transferred' for A moves ONLY A; B keeps flowing from the old daemon.
daemon.md handover step 3: \"each workspace's updates flow ONLY from the
daemon that currently owns it\".  During the dual-attach window the old
daemon still owns everything it has not released, so a client that
adopted the whole fleet on the first release would take workspaces away
from the daemon still serving them."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-two-subscriptions primary ref-a ref-b
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-frontend-reload-webview) #'ignore))
                ;; Act: only A is released.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref-a :id))
                (zettel-workspace-itest--await-subscriber
                 successor "host" (plist-get ref-a :id))
                ;; Assert: B never moved.
                (should (equal 1 (length (zettel-workspace-itest--subscribers
                                          primary "host" (plist-get ref-b :id)))))
                (should (null (zettel-workspace-itest--subscribers
                               successor "host" (plist-get ref-b :id))))
                (should (equal 1 (length (zettel-workspace-itest--calls
                                          successor "AdoptHostWorkspace"))))
                ;; And B's own state still arrives from the OLD daemon.
                (zettel-workspace-itest-host--push-host
                 primary (plist-get ref-b :id) (zettel-workspace-itest-host--live 'merging))
                (zettel-workspace-itest--wait-until
                 (lambda () (eq (zettel-workspace-host-composer-gate ws-b) :merging))
                 nil "B's gate to still be updated by the old daemon")
                (should (eq (zettel-workspace-host-composer-gate ws-b) :merging)))
            (zettel-workspace-connect-close successor-conn)))))))

;; audit-2 #11
(ert-deftest zettel-workspace-itest-host-reload-webapp-reloads-only-that-workspace ()
  "`reload_webapp' reloads EXACTLY the pushed workspace's webview.
Scenario 7 says \"for that workspace only\"; with a single workspace
subscribed a reload-everything implementation is indistinguishable from
the contract, so the assertion needs a second one to leave alone."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-two-subscriptions daemon ref-a ref-b
      (let ((reloaded nil))
        (cl-letf (((symbol-function 'zettel-workspace-frontend-reload-webapp)
                   (lambda (ws _build) (push ws reloaded))))
          ;; Act: A only.  B's own stream is pushed a state afterwards and
          ;; waited for, so a broadcast reload would have been recorded by
          ;; the time the assertion runs.
          (zettel-workspace-itest--push daemon "host" '((reloadWebapp . ()))
                                  (plist-get ref-a :id))
          (zettel-workspace-itest-host--push-host
           daemon (plist-get ref-b :id) (zettel-workspace-itest-host--live 'merging))
          (zettel-workspace-itest--wait-until
           (lambda () (eq (zettel-workspace-host-composer-gate ws-b) :merging))
           nil "B's own later push to be applied")
          ;; Assert.
          (should (equal reloaded (list zettel-workspace-itest-host--ws))))))))

;; audit-2 #12
(ert-deftest zettel-workspace-itest-host-stream-ended-by-the-producer-is-an-error ()
  "A producer-side END of a STANDING host stream is a failure.
fanout §3: \"an end frame or process death on a standing stream is always
a failure\".  The link's own reconnect owns the recovery, so host.el
records the fact and drops the dead stream — and KEEPS the last state,
because an outage the reconnect will cover must not blank the editor."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-state zettel-workspace-itest-host--ws))
       nil "the host push to apply")
      ;; Act: a CLEAN end frame, no error at all.
      (zettel-workspace-itest--end daemon "host" (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.host.stream-lost" "error")
      (zettel-workspace-itest--wait-until
       (lambda () (null (zettel-workspace-host-stream zettel-workspace-itest-host--ws)))
       nil "the dead stream to be dropped")
      (should (null (zettel-workspace-host-stream zettel-workspace-itest-host--ws)))
      (should (zettel-workspace-host-state zettel-workspace-itest-host--ws)))))

(ert-deftest zettel-workspace-itest-host-stream-ended-after-the-planned-ending-is-info ()
  "A clean end after the daemon's planned ending is a stand-down, not a loss.
The daemon's last frame (`DaemonStreamEnding') says the end is PLANNED, so
host.el records it at INFO and drops the stream to follow the live daemon."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-state zettel-workspace-itest-host--ws))
       nil "the host push to apply")
      ;; Act: the planned ending, then a clean end frame.
      (zettel-workspace-itest--push daemon "host" '((ending . ())) (plist-get ref :id))
      (zettel-workspace-itest--await-log daemon "elisp.host.stream-ending" "info")
      (zettel-workspace-itest--end daemon "host" (plist-get ref :id))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.host.stream-ended-planned" "info")
      (should-not (zettel-workspace-itest--logged-p daemon "elisp.host.stream-lost" "error")))))

;; audit-2 #12
(ert-deftest zettel-workspace-itest-host-stream-aborted-by-the-producer-is-an-error ()
  "A producer-side ABORT of a standing host stream is a failure too.
The same contract as the clean end frame, reached by the other
producer-side death: no end frame is written at all, the transport simply
goes away."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-state zettel-workspace-itest-host--ws))
       nil "the host push to apply")
      ;; Act.
      (zettel-workspace-itest--end daemon "host" (plist-get ref :id) nil t)
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.host.stream-lost" "error")
      (zettel-workspace-itest--wait-until
       (lambda () (null (zettel-workspace-host-stream zettel-workspace-itest-host--ws)))
       nil "the dead stream to be dropped")
      (should (null (zettel-workspace-host-stream zettel-workspace-itest-host--ws)))
      (should (zettel-workspace-host-state zettel-workspace-itest-host--ws)))))

;; audit-2 #13
(ert-deftest zettel-workspace-itest-host-two-session-arms-set-is-a-breach ()
  "A `session' oneof with TWO arms set is a contract breach.
fanout §14 scenario 9 \"two arms → ERROR\"; §0 \"a oneof with two arms
set\".  The fake refuses this before the wire — protojson cannot even
represent it — so the DECODER is pinned directly, exactly as the
`hibernated' arm is."
  ;; Arrange / Act / Assert.
  (should-error
   (zettel-workspace-wire-decode-watch-host-workspace-response
    '((host . ((none . nil)
               (existing . ((id . ((value . "host-session-1")))
                            (live . ((generation . ((value . "gen-1")))
                                     (shimAttached . t)
                                     (backfill . ((done . nil)))
                                     (open . nil)))))
               (naming . nil) (composerEntries . ())))))
   :type 'zettel-workspace-wire-error))

;; audit-2 #13
(ert-deftest zettel-workspace-itest-host-two-composer-arms-set-is-a-breach ()
  "A `composer' oneof with both `open' and `merging' set is a breach.
The same rule one level deeper: the standing session's composer gate is a
oneof too, and \"exactly one arm\" is not weaker inside a nested message."
  ;; Arrange / Act / Assert.
  (should-error
   (zettel-workspace-wire-decode-watch-host-workspace-response
    '((host . ((existing . ((id . ((value . "host-session-1")))
                            (live . ((generation . ((value . "gen-1")))
                                     (shimAttached . t)
                                     (backfill . ((done . nil)))
                                     (open . nil)
                                     (merging . nil)))))
               (naming . nil) (composerEntries . ())))))
   :type 'zettel-workspace-wire-error))

;; audit-2 #14
(ert-deftest zettel-workspace-itest-host-select-refusal-context-carries-the-arm ()
  "A NON-handover Select refusal names its arm and its payload in the log.
fanout §0: \"Dynamic values go in the context.\"  Landing 4's relay says
the host decoder accepts every new `<Rpc>Error' arm, so the arms that are
NOT handover signals must still be reported with the fields they carry —
`workspace_ref_mismatch{registry_dir}' is useless without the dir."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest--script
       daemon "SelectWorkspace"
       '((error . ((workspaceRefMismatch . ((registryDir . "/x")))))))
      ;; Act.
      (zettel-workspace-host-select zettel-workspace-itest-host--ws)
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.host.select-refused" "error")
      (let ((arguments (zettel-workspace-itest--logged-context-strings
                        daemon "elisp.host.select-refused" "error")))
        (should (seq-some (lambda (s) (string-match-p ":workspace-ref-mismatch" s))
                          arguments))
        (should (seq-some (lambda (s) (string-match-p "/x" s)) arguments))))))

;; audit-2 #14
(ert-deftest zettel-workspace-itest-host-select-refusal-does-not-record-the-selection ()
  "A REFUSED SelectWorkspace does not become the last selected workspace.
`zettel-workspace-host-last-selected-id' is what Emacs believes the daemon
stamped as `current'; a refusal is the daemon saying it stamped nothing,
so recording the id anyway leaves Emacs disagreeing with the daemon about
which workspace is current — and an `unknown_workspace' refusal would
record an id the registry does not even hold."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest--script daemon "SelectWorkspace"
                                '((error . ((unknownWorkspace . ())))))
      (let ((zettel-workspace-host-last-selected-id nil))
        ;; Act.
        (zettel-workspace-host-select zettel-workspace-itest-host--ws)
        (zettel-workspace-itest--await-log daemon "elisp.host.select-refused" "error")
        ;; Assert.
        (should (null zettel-workspace-host-last-selected-id))))))

;; audit-2 #16
(ert-deftest zettel-workspace-itest-host-naming-title-renames-the-input-buffer ()
  "A `naming.title' push RENAMES the workspace's buffers.
fanout §7: \"buffer titles use `naming.title', else `naming.slug', else
the row name\".  TITLES NAME THE BUFFERS — an accessor that answers the
right string while every buffer keeps its old name satisfies nothing the
user can see."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((buffer (generate-new-buffer " *itest-host-input*")))
        (unwind-protect
            (let ((before (buffer-name buffer)))
              (zettel-workspace--ws-put zettel-workspace-itest-host--ws :input-buffer buffer)
              ;; Act.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref :id)
               '((existing . ((id . ((value . "host-session-1")))
                              (live . ((generation . ((value . "gen-1")))
                                       (shimAttached . t)
                                       (backfill . ((done . ())))
                                       (open . ())))))
                 (naming . ((title . "Refactor the codec"))) (composerEntries . ())))
              ;; Assert.
              (zettel-workspace-itest--wait-until
               (lambda () (and (buffer-live-p buffer)
                               (not (equal (buffer-name buffer) before))))
               nil "the input buffer to be renamed from the pushed title")
              (should (string-match-p (regexp-quote "Refactor the codec")
                                      (buffer-name buffer))))
          (kill-buffer buffer))))))

;; audit-2 #46
(ert-deftest zettel-workspace-itest-host-registers-the-workspace-activation-hook ()
  "PRODUCTION installs the tab-switch hook once persp-mode loads.
fanout §7: `zettel-workspace-host--on-workspace-activated' is \"called from
workspace.el's perspective-activated hook\", registered through
`zettel-workspace--ws-add-activated-hook' — a `with-eval-after-load' on
persp-mode.  persp-mode is absent in this batch harness, so that form has
never run in any test: the roster suite registers the function BY HAND to
get a real SelectWorkspace, which means a production that dropped its
registration would break every tab switch and no test would notice.

Providing the feature is what runs the queued form, and it is the only
way to observe the registration without persp-mode itself.  The hook
variables are scratch-bound and the feature is withdrawn afterwards, so
nothing here leaks into another scenario."
  ;; Arrange.
  (let ((persp-activated-functions nil)
        (persp-before-deactivate-functions nil)
        (already (featurep 'persp-mode)))
    (unwind-protect
        (progn
          ;; Act: loading persp-mode is exactly what the registration waits on.
          (unless already (provide 'persp-mode))
          ;; Assert.
          (should (memq #'zettel-workspace-host--on-workspace-activated
                        persp-activated-functions)))
      (unless already (setq features (delq 'persp-mode features))))))

;;;; ---- Audit-3 additions (R-SUITE-3) ----
;;
;; Findings 18-32 of docs/overhaul/reports/elisp-suite-audit-3.md.  Kept in
;; their own section so they merge cleanly beside concurrent edits above.
;;
;; Finding #30 ("`transferring_away' naming an address DIFFERENT from the
;; standing successor", real link) is DISPUTED and has no test here: see
;; this suite's final report for the evidence (it contradicts the very
;; guard test-integration-link.el's own finding #8 of this same audit pins
;; as PRODUCTION's deliberate behavior).

;; audit-3 #20
(defconst zettel-workspace-itest-host--adopt-non-handover-refusal-arms
  '((workspaceRefMismatch ((registryDir . "/x")) ":workspace-ref-mismatch")
    (noTransferAnnounced () ":no-transfer-announced")
    (participantNotExpected () ":participant-not-expected"))
  "Every `AdoptHostWorkspaceError' cause arm that is NOT handover news.
`unknown_workspace' is pinned by the register-refused sibling tests
already; `transferring_away' and `not_yet_adopted' are handover arms and
route through `zettel-workspace-host-handle-refusal', never through here.")

(ert-deftest zettel-workspace-itest-host-adopt-non-handover-refusals-are-reported ()
  "Each non-handover AdoptHostWorkspace refusal arm is `elisp.host.adopt-refused'.
Landing-4 relay; fanout §0: dynamic values ride the log CONTEXT.  Only
`unknown_workspace' ever rode through host.el's adopt path before this;
the other two arms never had a test at all, and `workspace_ref_mismatch'
is useless without its `registry_dir'."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn)))
                (dolist (case zettel-workspace-itest-host--adopt-non-handover-refusal-arms)
                  (cl-destructuring-bind (wire-key payload keyword-string) case
                    (let ((before (length (zettel-workspace-itest--log-entries
                                           primary "elisp.host.adopt-refused" "error"))))
                      (zettel-workspace-itest--script
                       successor "AdoptHostWorkspace"
                       `((error . ((,wire-key . ,payload)))))
                      ;; Act.
                      (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                              (plist-get ref :id))
                      ;; Assert: waits for a NEW entry -- an earlier iteration's
                      ;; own `adopt-refused' record already satisfies "any
                      ;; entry exists" the moment this loop reaches its second
                      ;; case, which is exactly the flake the harness forbids.
                      (zettel-workspace-itest--wait-until
                       (lambda () (> (length (zettel-workspace-itest--log-entries
                                              primary "elisp.host.adopt-refused" "error"))
                                    before))
                       nil (format "the %s arm to be reported" wire-key))
                      (let ((arguments
                             (zettel-workspace-itest--context-strings
                              (nthcdr before
                                      (zettel-workspace-itest--log-entries
                                       primary "elisp.host.adopt-refused"
                                       "error")))))
                        (should (seq-some (lambda (s) (string-match-p
                                                       (regexp-quote keyword-string) s))
                                          arguments))
                        (when (eq wire-key 'workspaceRefMismatch)
                          (should (seq-some (lambda (s) (string-match-p "/x" s))
                                            arguments)))))
                    (should (equal 1 (length (zettel-workspace-itest--subscribers
                                              primary "host" (plist-get ref :id)))))
                    (should (equal 0 (length (zettel-workspace-itest--subscribers
                                              successor "host" (plist-get ref :id))))))))
            (zettel-workspace-connect-close successor-conn)))))))

;; audit-3 #21
(ert-deftest zettel-workspace-itest-host-adopt-transport-failure-keeps-the-old-stream ()
  "A TRANSPORT failure of AdoptHostWorkspace keeps the OLD stream and `:conn'.
host.el: the old stream is \"kept standing on every failure path\" -- a
gated call the client gives up on (a shrunk unary timeout) is a transport
failure, distinct from every scripted `error' arm covered above.

AMENDED: THE PAGE IS PUT BACK RATHER THAN NEVER MOVED.  The webview is
now redialed BEFORE the adopt is issued, because the reloaded page is the
participant the successor's rendezvous waits on and only the host can
produce it (host.el, and the deadlock recorded there).  So a failed adopt
can no longer be answered by the page never having moved; it is answered
by the page being back on the daemon that still serves the workspace,
which is the same guarantee stated about the END state.  The `:conn' and
the standing stream assertions are unchanged.

AMENDED 2026-11-15: a transport failure onto a STANDING, live successor
is retried with the workspace and its page left on the successor, because
restoring and reloading on every attempt was ~800k reloads in the 0.440.1
handover.  The END state is owed when the retry stops, so the successor
here stops standing after the first failure, as a promotion or a lost
successor stream makes it, and the assertions read the walk\='s end."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let* ((successor-conn (zettel-workspace-connect-open
                                (zettel-workspace-itest-daemon-address successor)))
               (standing successor-conn)
               (conn-at-reload nil)
               (zettel-workspace-connect-unary-timeout-seconds 0.3)
               ;; The adopt runs under its own bound, so it is shrunk too.
               (zettel-workspace-host-adopt-timeout-seconds 0.3))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () standing))
                        ;; ONE SHARED ADDRESS: the adopt goes out on the
                        ;; primary link, which reaches the adopting daemon.
                        ((symbol-function 'zettel-workspace-link-primary)
                         (lambda () standing))
                        ((symbol-function 'zettel-workspace-frontend-reload-webview)
                         (lambda (ws) (push (zettel-workspace-host-conn ws) conn-at-reload))))
                (zettel-workspace-itest--gate successor "AdoptHostWorkspace")
                (unwind-protect
                    (progn
                      ;; Act.
                      (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                              (plist-get ref :id))
                      (zettel-workspace-itest--await-log primary "elisp.host.adopt-failed" "error")
                      (setq standing nil)
                      ;; Assert.
                      (zettel-workspace-itest--wait-until
                       (lambda () (not (eq (zettel-workspace-host--recorded-conn
                                            zettel-workspace-itest-host--ws)
                                           successor-conn)))
                       nil "the stopped retry to put the workspace back")
                      (should (equal 1 (length (zettel-workspace-itest--subscribers
                                                primary "host" (plist-get ref :id)))))
                      (should-not (eq (zettel-workspace-host-conn zettel-workspace-itest-host--ws)
                                      successor-conn))
                      ;; No handover walk navigates the page (2026-11-22).
                      (should-not conn-at-reload))
                  (zettel-workspace-itest--release-gate successor "AdoptHostWorkspace")))
            (zettel-workspace-connect-close successor-conn)))))))

;; audit-3 #22
(ert-deftest zettel-workspace-itest-host-register-transport-failure-answers-on-done-nil ()
  "RegisterWorkspace's TRANSPORT failure calls ON-DONE with nil too.
audit-1 #33 pinned the scripted `error' ARM only; a gated call the client
gives up on is a different fact and reaches ON-DONE through `:on-failure'
instead."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--gate daemon "RegisterWorkspace")
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (done-called nil) (result :never)
          (zettel-workspace-connect-unary-timeout-seconds 0.3))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            ;; Act.
            (zettel-workspace-host-register
             conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
             (lambda (ref) (setq done-called t result ref)))
            ;; Assert.
            (zettel-workspace-itest--wait-until (lambda () done-called) nil
                                          "RegisterWorkspace to answer via the failure path")
            (should (null result))
            (should (zettel-workspace-itest--logged-p daemon "elisp.host.register-failed" "error")))
        (zettel-workspace-itest--release-gate daemon "RegisterWorkspace")
        (zettel-workspace-connect-close conn)))))

;; audit-3 #23
(ert-deftest zettel-workspace-itest-host-link-up-skips-a-workspace-without-a-dir ()
  "Link-up WARNS and skips a live workspace with no `:project-dir', not the rest.
fanout §7: \"for every live workspace register its dir, then subscribe\" --
`:project-dir' is the one fact link-up cannot invent, so a workspace
missing it is the one entry the walk cannot touch, and the others must
still go through."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((ws-no-dir (concat zettel-workspace-itest-host--ws "-no-dir"))
          (conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon))))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            (zettel-workspace--ws-put ws-no-dir :project-dir nil)
            ;; Act.
            (zettel-workspace-host-on-link-up conn)
            ;; Assert.
            (zettel-workspace-itest--await-log daemon "elisp.host.link-up-skipped" "warn")
            (zettel-workspace-itest--await-call daemon "RegisterWorkspaces")
            (should (equal 1 (length (zettel-workspace-itest--calls daemon "RegisterWorkspaces"))))
            (let ((body (car (zettel-workspace-itest--call-bodies daemon "RegisterWorkspaces"))))
              (should (equal (append (zettel-workspace-itest--body-field body 'dirs) nil)
                             (list (zettel-workspace-itest--fixture-dir "itest-host-ws"))))))
        (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-host--ws))
        (zettel-workspace-connect-close conn)))))

;; audit-3 #23
(ert-deftest zettel-workspace-itest-host-link-up-register-refusal-skips-the-subscribe ()
  "A refused link-up REGISTER logs ERROR and never opens the subscription.
fanout §7 `link-up-register-failed'; a workspace whose register failed has
no ref to subscribe with, so nothing must call `WatchHostWorkspace' for
it."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest--script daemon "RegisterWorkspaces"
                              `((outcomes . [((dir . ,(zettel-workspace-itest--fixture-dir "itest-host-ws"))
                                              (refused . ((notAWorktree . ()))))])))
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon))))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            ;; Act.
            (zettel-workspace-host-on-link-up conn)
            ;; Assert.
            (zettel-workspace-itest--await-log daemon "elisp.host.link-up-register-failed" "error")
            (should (null (zettel-workspace-itest--subscribers daemon "host")))
            (should (equal 1 (length (zettel-workspace-itest--calls daemon "RegisterWorkspaces")))))
        (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-host--ws))
        (zettel-workspace-connect-close conn)))))

(ert-deftest zettel-workspace-itest-host-link-up-navigates-no-page ()
  "After a daemon restart the page is left to reopen its own streams.

Every daemon serves one shared address, the one its socket holder keeps
\(docs/investigations/2026-11-18-stable-sockets-design.md), so the page\='s
url still names the daemon that serves, and its streams reopen there by
themselves (owner ruling, 2026-11-22).  Re-pointing the page reloaded it
on every relaunch."
  ;; Arrange: a mounted webview, and a SECOND daemon to come back on.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-subscription primary _ref
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((fresh (zettel-workspace-connect-open
                      (zettel-workspace-itest-daemon-address successor)))
              (navigated nil)
              (host-moved nil)
              (calls-moved nil))
          (unwind-protect
              (zettel-workspace-itest-host--with-page-views navigated
                (cl-letf (((symbol-function 'zettel-workspace--frontend-webview-navigate-widget)
                           (lambda (_widget url) (push url host-moved)))
                          ((symbol-function 'zettel-workspace--frontend-webview-execute-script-value)
                           (lambda (_widget script _callback)
                             (when-let ((origin (zettel-workspace-itest-host--set-daemon-origin script)))
                               (push origin calls-moved))))
                          ((symbol-function 'zettel-workspace--call-in-background-workspace)
                           (lambda (_ws fn) (funcall fn))))
                  (zettel-workspace--ws-put zettel-workspace-itest-host--ws :frontend 'gui)
                  (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir
                                      (zettel-workspace-itest--fixture-dir "itest-host-ws"))
                  (zettel-workspace--frontend-precreate-webview zettel-workspace-itest-host--ws)
                  ;; THE HOST HOLDS THE PAGE: a slot off screen is made with none, and a
                  ;; workspace with no page has nothing to re-point.
                  (zettel-workspace-webhost-ensure-page zettel-workspace-itest-host--ws 'shown)
                  (setq navigated nil)
                  ;; Act.
                  (zettel-workspace-host-on-link-up fresh)
                  ;; Assert.
                  (zettel-workspace-itest--await-call successor "RegisterWorkspaces")
                  (zettel-workspace-itest--wait-until
                   (lambda () (eq (zettel-workspace-host-conn zettel-workspace-itest-host--ws) fresh)) nil
                   "the workspace to be registered on the new daemon")
                  ;; Assert.
                  (should (null navigated))
                  (should (null host-moved))
                  (should (null calls-moved))))
            (zettel-workspace-connect-close fresh)))))))

;; audit-3 #24
(ert-deftest zettel-workspace-itest-host-select-with-no-ref-sends-nothing ()
  "Select on a workspace with no ref yet sends nothing at all.
host.el: \"an unregistered workspace has no identity to select\" -- a
select attempted before RegisterWorkspace has even answered must not
synthesize a call."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((ws (concat zettel-workspace-itest-host--ws "-unregistered")))
      (zettel-workspace--ws-put ws :project-dir (zettel-workspace-itest--fixture-dir ws))
      ;; Act.
      (zettel-workspace-host-select ws)
      ;; Assert: nothing was ever sent, and nothing ever will be -- there
      ;; is no pending callback left to race.
      (should (null (zettel-workspace-itest--calls daemon "SelectWorkspace"))))))

;; audit-3 #24
(ert-deftest zettel-workspace-itest-host-select-with-no-connection-defers-and-sends-nothing ()
  "Select with a ref but NO connection anywhere sends nothing and DEFERS.
host.el `elisp.host.select-deferred reason=no-connection' -- distinct from
the no-ref case: the workspace IS registered, but neither its own `:conn'
nor a standing primary exists to send on, so the selection is recorded for
the next link-up to re-assert, an expected path logged at INFO."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-host-on-link-down (zettel-workspace-host-conn zettel-workspace-itest-host--ws))
      (should (null (zettel-workspace-host-conn zettel-workspace-itest-host--ws)))
      (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () nil)))
        ;; Act.
        (zettel-workspace-host-select zettel-workspace-itest-host--ws)
        ;; Assert.
        (zettel-workspace-itest--await-log daemon "elisp.host.select-deferred" "info")
        (should (zettel-workspace-itest--logged-p daemon "elisp.host.select-deferred" "info"))
        (should (null (zettel-workspace-itest--calls daemon "SelectWorkspace")))))))

;; audit-3 #24
(ert-deftest zettel-workspace-itest-host-select-falls-back-to-the-standing-primary ()
  "With `:conn' cleared, Select falls back to `(zettel-workspace-link-primary)'.
host.el: `(or (zettel-workspace-host-conn ws) (zettel-workspace-link-primary))'
-- a
link-down clears the per-workspace `:conn', but once a fresh primary
stands, the very next select must find it there rather than staying
skipped forever."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (let ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address daemon)))
          (ref nil))
      (unwind-protect
          (progn
            (zettel-workspace--ws-put zettel-workspace-itest-host--ws :project-dir (zettel-workspace-itest--fixture-dir "itest-host-ws"))
            (zettel-workspace-host-register conn (zettel-workspace-itest--fixture-dir "itest-host-ws")
                                      (lambda (r) (setq ref r)))
            (zettel-workspace-itest--wait-until (lambda () ref) nil "RegisterWorkspace to answer")
            (zettel-workspace-host-subscribe conn zettel-workspace-itest-host--ws ref)
            (zettel-workspace-itest--await-subscriber daemon "host" (plist-get ref :id))
            (zettel-workspace-host-on-link-down conn)
            (should (null (zettel-workspace-host-conn zettel-workspace-itest-host--ws)))
            (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () conn)))
              ;; Act.
              (zettel-workspace-host-select zettel-workspace-itest-host--ws)
              ;; Assert.
              (zettel-workspace-itest--await-call daemon "SelectWorkspace")
              (should (equal (zettel-workspace-itest--body-field
                              (car (zettel-workspace-itest--call-bodies daemon "SelectWorkspace"))
                              'workspace 'id)
                             (plist-get ref :id)))))
        (ignore-errors (zettel-workspace-host-forget zettel-workspace-itest-host--ws))
        (zettel-workspace-connect-close conn)))))

;; audit-3 #26
(ert-deftest zettel-workspace-itest-host-renamed-input-buffer-stays-an-agent-panel ()
  "A titled input buffer is STILL an agent panel by every predicate.
host.el `--apply-naming': \"keeps the name matching
`zettel-workspace--input-buffer-re'\" -- an accessor that answers the display
title correctly while the rename breaks the regexp, the id lookup, or the
asterisk-stripping rule would still fail every caller that finds the
composer BY NAME rather than by the buffer object it already holds."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (let ((buffer (zettel-workspace--create-buffer zettel-workspace-itest-host--ws "-input")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put zettel-workspace-itest-host--ws :input-buffer buffer)
              ;; Act 1: a title carrying `*', the name form's own delimiter.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref :id)
               `((none . ()) (naming . ((title . "Fix *the* codec"))) (composerEntries . ())))
              (zettel-workspace-itest--wait-until
               (lambda () (string-match-p (regexp-quote "Fix the codec")
                                          (buffer-name buffer)))
               nil "the asterisks to be stripped from the title")
              ;; Assert: still a matched, resolvable agent panel.
              (should (string-match-p zettel-workspace--input-buffer-re (buffer-name buffer)))
              (should (equal (zettel-workspace--input-buffer-name-for-id zettel-workspace-itest-host--ws)
                             (buffer-name buffer)))
              (should-not (string-match-p "\\*the\\*" (buffer-name buffer)))
              ;; Act 2: a SECOND, different title renames again.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref :id)
               `((none . ()) (naming . ((title . "Refactor the parser"))) (composerEntries . ())))
              (zettel-workspace-itest--wait-until
               (lambda () (string-match-p (regexp-quote "Refactor the parser")
                                          (buffer-name buffer)))
               nil "the second title to take effect")
              (should (string-match-p zettel-workspace--input-buffer-re (buffer-name buffer)))
              (should (equal (zettel-workspace--input-buffer-name-for-id zettel-workspace-itest-host--ws)
                             (buffer-name buffer)))
              ;; Act 3: a title EQUAL to WS itself yields the bare canonical name.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref :id)
               `((none . ()) (naming . ((title . ,zettel-workspace-itest-host--ws))) (composerEntries . ())))
              (zettel-workspace-itest--wait-until
               (lambda () (equal (buffer-name buffer)
                                 (zettel-workspace--input-buffer-name zettel-workspace-itest-host--ws nil)))
               nil "a title equal to WS to yield the bare canonical name")
              (should (equal (buffer-name buffer)
                             (zettel-workspace--input-buffer-name zettel-workspace-itest-host--ws nil)))
              ;; Act 4: `naming: {}' (whole-replace) reverts to the canonical name.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref :id) (zettel-workspace-itest-host--live 'open))
              (zettel-workspace-itest--wait-until
               (lambda () (equal (buffer-name buffer)
                                 (zettel-workspace--input-buffer-name zettel-workspace-itest-host--ws nil)))
               nil "an empty naming to revert the buffer to its canonical name")
              (should (equal (buffer-name buffer)
                             (zettel-workspace--input-buffer-name zettel-workspace-itest-host--ws nil))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

;; audit-3 #27
(ert-deftest zettel-workspace-itest-host-input-buffer-created-after-a-title-push-carries-it ()
  "An input buffer created AFTER a `naming.title' push is named WITH it.
host.el docstring: the input buffer's name is \"built at creation from the
title the daemon has by then\" -- a naming push that lands before the
composer exists must not be lost the moment the composer IS created.

EXPECTED RED until the parallel production fix lands (R-AUDIT3-PROD #27):
`zettel-workspace--initialize-input-buffer' creates the buffer through
`zettel-workspace--create-buffer', which always writes the BARE canonical name,
never `zettel-workspace--input-buffer-name' with the title host.el already has
in `zettel-workspace-host-state' by then."
  ;; Arrange: the title arrives before any composer exists.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       `((none . ()) (naming . ((title . "Refactor the codec"))) (composerEntries . ())))
      (zettel-workspace-itest--wait-until
       (lambda () (equal (zettel-workspace-host-display-title zettel-workspace-itest-host--ws)
                         "Refactor the codec"))
       nil "the title to reach host state before the composer exists")
      ;; Act: the composer is created only NOW, through production.
      (cl-letf (((symbol-function 'zettel-workspace-input-mode) #'ignore)
                ((symbol-function 'zettel-workspace--history-restore) #'ignore))
        (unwind-protect
            (progn
              (zettel-workspace--initialize-input-buffer zettel-workspace-itest-host--ws)
              ;; Assert: the buffer's name carries the title the daemon
              ;; already had.
              (let ((buffer (zettel-workspace--ws-get zettel-workspace-itest-host--ws :input-buffer)))
                (should (string-match-p (regexp-quote "Refactor the codec")
                                        (buffer-name buffer)))))
          (let ((buffer (zettel-workspace--ws-get zettel-workspace-itest-host--ws :input-buffer)))
            (when (buffer-live-p buffer) (kill-buffer buffer))))))))

;; audit-3 #28
(ert-deftest zettel-workspace-itest-host-two-input-buffers-may-share-a-title ()
  "Two workspaces handed the SAME vendor title both stay live composers.
host.el: \"UNIQUE-OK ... a rename that ERRORED on the collision would
strand the second composer\" -- `rename-buffer' is called with UNIQUE
non-nil for exactly this reason."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-two-subscriptions daemon ref-a ref-b
      (let ((buffer-a (zettel-workspace--create-buffer zettel-workspace-itest-host--ws "-input"))
            (buffer-b (zettel-workspace--create-buffer ws-b "-input")))
        (unwind-protect
            (progn
              (zettel-workspace--ws-put zettel-workspace-itest-host--ws :input-buffer buffer-a)
              (zettel-workspace--ws-put ws-b :input-buffer buffer-b)
              ;; Act: the SAME title, pushed for both workspaces.
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref-a :id)
               `((none . ()) (naming . ((title . "Same Vendor Title"))) (composerEntries . ())))
              (zettel-workspace-itest-host--push-host
               daemon (plist-get ref-b :id)
               `((none . ()) (naming . ((title . "Same Vendor Title"))) (composerEntries . ())))
              ;; Assert: both live, both still agent panels, distinct names.
              (zettel-workspace-itest--wait-until
               (lambda () (and (string-match-p "Same Vendor Title" (buffer-name buffer-a))
                               (string-match-p "Same Vendor Title" (buffer-name buffer-b))))
               nil "both buffers to carry the shared title")
              (should (buffer-live-p buffer-a))
              (should (buffer-live-p buffer-b))
              (should-not (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error"))
              (should (string-match-p zettel-workspace--input-buffer-re (buffer-name buffer-a)))
              (should (string-match-p zettel-workspace--input-buffer-re (buffer-name buffer-b)))
              (should-not (equal (buffer-name buffer-a) (buffer-name buffer-b)))
              (should (equal (zettel-workspace--input-buffer-name-for-id zettel-workspace-itest-host--ws)
                             (buffer-name buffer-a)))
              (should (equal (zettel-workspace--input-buffer-name-for-id ws-b)
                             (buffer-name buffer-b))))
          (when (buffer-live-p buffer-a) (kill-buffer buffer-a))
          (when (buffer-live-p buffer-b) (kill-buffer buffer-b)))))))

;; audit-3 #29
(defconst zettel-workspace-itest-host--fault-kinds
  '((shimStartFailed . :shim-start-failed)
    (shimDied . :shim-died)
    (linkSevered . :link-severed)
    (resumeFailed . :resume-failed)
    (bounceDied . :bounce-died)
    (bounceUnknown . :bounce-unknown)
    (classifierFailed . :classifier-failed)
    (shimReported . :shim-reported)
    (conversationAbandoned . :conversation-abandoned)
    (sessionAbsent . :session-absent)
    (watchOpenRefused . :watch-open-refused)
    (daemonStateUnreadable . :daemon-state-unreadable)
    (adoptionWindowExpired . :adoption-window-expired))
  "Every `HostFault.kind' arm `endpoint_watch_host_workspace.proto' declares.")

(ert-deftest zettel-workspace-itest-host-declares-every-fault-kind ()
  "The suite's fault-kind table matches the contract's arm count exactly.
A drifted table would let a newly landed kind ship with no decode test at
all, which is how a kind quietly collapses into another one."
  ;; Arrange / Act / Assert.
  (should (equal 13 (length zettel-workspace-itest-host--fault-kinds))))

(ert-deftest zettel-workspace-itest-host-every-fault-kind-reaches-the-decoded-plist ()
  "Each of `HostFault''s thirteen kinds decodes to its OWN `:kind' arm.
Landing-4 relay declares thirteen arms; only `link_severed' ever rode a push
in this suite before, and `zettel-workspace-verbs--fault-lines' prints `detail'
alone -- so a decoder collapsing every OTHER kind into the same arm would
still pass every existing test."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (dolist (case zettel-workspace-itest-host--fault-kinds)
        (let ((wire-key (car case)) (expected (cdr case)))
          ;; Act.
          (zettel-workspace-itest-host--push-host
           daemon (plist-get ref :id)
           (zettel-workspace-itest-host--live
            'open `(faults . [((detail . "fault detail")
                               (openedAtMs . "1735689600000")
                               (,wire-key . ()))])))
          ;; Assert.
          (zettel-workspace-itest--wait-until
           (lambda ()
             (let ((fault (car (zettel-workspace-host-faults zettel-workspace-itest-host--ws))))
               (eq (plist-get (plist-get fault :kind) :arm) expected)))
           nil (format "the %s kind to decode to %s" wire-key expected))
          (should (eq (plist-get (plist-get (car (zettel-workspace-host-faults
                                                   zettel-workspace-itest-host--ws))
                                             :kind)
                                  :arm)
                      expected)))))))

(ert-deftest zettel-workspace-itest-host-fault-kind-name-reaches-the-health-buffer ()
  "A standing fault's KIND, not only its detail, must reach the health buffer.
proto `HostFault': \"`detail' SUPPLEMENTS the typed kind, never replaces
it.\"  `zettel-workspace-session-health''s own \"standing host faults\" rendering
prints the kind beside the detail (audit-3 #29 ruling), through the one
shared `zettel-workspace-verbs--fault-line' formatter the daemon and session
verdicts also use, so a doctor reading only the health buffer can tell a
`shim_died' fault from a `bounce_unknown' one."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest--script daemon "SessionHealth" '((success . ((healthy . ())))))
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live
        'open '(faults . [((detail . "store socket unreachable")
                           (openedAtMs . "1735689600000")
                           (bounceUnknown . ()))])))
      (zettel-workspace-itest--wait-until
       (lambda () (zettel-workspace-host-faults zettel-workspace-itest-host--ws))
       nil "the standing fault to reach host state")
      (when (get-buffer zettel-workspace-verbs-health-buffer) (kill-buffer zettel-workspace-verbs-health-buffer))
      ;; Act.
      (zettel-workspace-session-health zettel-workspace-itest-host--ws)
      ;; Assert.
      (zettel-workspace-itest--wait-until
       (lambda ()
         (and (get-buffer zettel-workspace-verbs-health-buffer)
              (with-current-buffer zettel-workspace-verbs-health-buffer
                (string-match-p "store socket unreachable" (buffer-string)))))
       nil "the standing fault's detail to reach the health buffer")
      (should (with-current-buffer zettel-workspace-verbs-health-buffer
                (string-match-p "bounce-unknown\\|bounceUnknown\\|bounce_unknown"
                                (buffer-string)))))))

(ert-deftest zettel-workspace-itest-host-fault-with-no-kind-is-a-breach ()
  "A HostFault carrying `detail' and `openedAtMs' but NO kind arm is refused.
`HostFault.kind': \"THE ARM IS THE FAULT CLASS ... a fault with no kind is
a contract breach\" -- R-POLISH found this refused already; nothing pinned
it until now."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act: a legal-JSON fault with no kind arm set at all.
      (zettel-workspace-itest-host--push-host
       daemon (plist-get ref :id)
       (zettel-workspace-itest-host--live
        'open '(faults . [((detail . "store socket unreachable")
                           (openedAtMs . "1735689600000"))])))
      ;; Assert.
      (zettel-workspace-itest--await-log daemon "elisp.rpc.push-invalid" "error")
      (should (zettel-workspace-itest--logged-p daemon "elisp.rpc.push-invalid" "error")))))

;; audit-3 #32
(ert-deftest zettel-workspace-itest-host-link-down-leaves-a-transferred-workspace-untouched ()
  "Link-down forgets ONLY the workspaces still owned by the dying connection.
fanout §7 \"On link down: mark streams gone\"; host.el `elisp.host.link-down
workspaces=N' -- A already lives on the SUCCESSOR when the PRIMARY dies, so
counting every subscribed workspace rather than every workspace OWNED BY
the dying conn would over-count and blank an editor the outage never
touched."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-two-subscriptions primary ref-a ref-b
      (zettel-workspace-itest--with-second-daemon primary successor
        (let ((successor-conn (zettel-workspace-connect-open
                               (zettel-workspace-itest-daemon-address successor))))
          (unwind-protect
              (cl-letf (((symbol-function 'zettel-workspace-link-successor)
                         (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-link-primary) (lambda () successor-conn))
                        ((symbol-function 'zettel-workspace-frontend-reload-webview) #'ignore))
                ;; A transfers to the successor; B stays on the primary.
                (zettel-workspace-itest--push primary "host" '((transferred . ()))
                                        (plist-get ref-a :id))
                (zettel-workspace-itest--await-subscriber successor "host" (plist-get ref-a :id))
                (should (eq (zettel-workspace-host-conn zettel-workspace-itest-host--ws) successor-conn))
                ;; Act: the PRIMARY connection dies.
                (zettel-workspace-host-on-link-down conn)
                ;; Assert: A survives untouched; B is dropped; the count is 1.
                (should (eq (zettel-workspace-host-conn zettel-workspace-itest-host--ws) successor-conn))
                (should (zettel-workspace-host-stream zettel-workspace-itest-host--ws))
                (should (null (zettel-workspace-host-conn ws-b)))
                (should (null (zettel-workspace-host-stream ws-b)))
                (should (zettel-workspace-itest--logged-p primary "elisp.host.link-down" "warn"))
                (let ((entries (zettel-workspace-itest--log-entries
                                primary "elisp.host.link-down" "warn")))
                  (should (seq-some (lambda (r) (string-match-p
                                                 "workspaces=1"
                                                 (or (alist-get 'message r) "")))
                                    entries))))
            (zettel-workspace-connect-close successor-conn)))))))

;;;; ---- Audit-3 #30 (R-SUITE-3) ----
;;
;; Finding 30 has two halves.  The SECOND half -- the `awaiting-successor'
;; branch, otherwise reached only through a hand-called `handle-refusal' -- is
;; pinned here against the real link.
;;
;; The FIRST half, as the audit words it ("assert WatchDaemon and adopt land
;; on B, not A"), is NOT pinnable as written, and the test below pins what
;; production actually does instead.  host.el's `--redial-successor' docstring
;; does say "a successor already standing at a DIFFERENT address is a stale
;; handover, so the dial is made either way" -- but the dial it makes goes
;; through `zettel-workspace-link-dial-successor', which delegates to
;; `zettel-workspace-link--attach-successor', whose second `cond' arm refuses a
;; changed address outright: it logs `elisp.link.successor-address-changed'
;; ERROR and leaves the standing successor untouched.  That guard is not
;; incidental -- audit-3 #8 pins it, in this same document, as the CORRECT
;; behavior of the announced path.  So host.el's docstring and daemon-link.el's
;; guard contradict each other, and only a ruling can say which one is the
;; contract.  Pinning the audit's wording would pin a fiction; pinning the
;; guard's behavior documents the conflict where the next reader will find it.

;;;; ---- A refusal naming the daemon that already serves Emacs ----
;;
;; Regression, 2026-11-15: the outgoing daemon answered a per-workspace rpc
;; with `transferring_away' AFTER the handover completed, naming the daemon
;; that had just become the primary.  The link dialed the primary's own
;; daemon as a successor of itself, that successor was never ended, and the
;; next deploy's announcement hit `elisp.link.successor-address-changed'.

(defmacro zettel-workspace-itest-host--with-refusal-naming-the-primary (primary &rest body)
  "Stand the link on PRIMARY, select through a refusal naming PRIMARY, then BODY.
BODY runs once the host has read the refusal; on one shared address it
adopts on the primary link."
  (declare (indent 1) (debug (symbolp body)))
  `(zettel-workspace-itest-host--with-link-and-subscription ,primary ref
     (ignore ref)
     (zettel-workspace-itest--script
      ,primary "SelectWorkspace"
      `((error . ((transferringAway
                   . ((address . ,(zettel-workspace-itest-daemon-address ,primary))))))))
     (zettel-workspace-host-select zettel-workspace-itest-host--ws)
     (zettel-workspace-itest--await-log ,primary "elisp.host.transferring-away" "info")
     ,@body))

(ert-deftest zettel-workspace-itest-host-refusal-naming-the-primary-dials-no-successor ()
  "The primary's own address stands no second watch and adopts on the primary."
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-refusal-naming-the-primary primary
      ;; Assert.
      (zettel-workspace-itest--await-call primary "AdoptHostWorkspace")
      (should (= 1 (length (zettel-workspace-itest--subscribers primary "daemon"))))
      (should-not (zettel-workspace-link-successor))
      (should-not (zettel-workspace-link-successor-pending-p)))))

(ert-deftest zettel-workspace-itest-host-refusal-naming-the-primary-leaves-the-next-handover-free ()
  "The next announcement still attaches its successor: no stale successor blocks
it."
  (zettel-workspace-itest--with-fake-daemon primary
    (zettel-workspace-itest-host--with-refusal-naming-the-primary primary
      (zettel-workspace-itest--with-second-daemon primary successor
        ;; Act.
        (zettel-workspace-itest-host--announce
         primary (zettel-workspace-itest-daemon-address successor))
        ;; Assert.
        (zettel-workspace-itest--wait-until #'zettel-workspace-link-successor nil
                                      "the announced successor to be ACCEPTED")
        (should (equal (zettel-workspace-itest-daemon-address successor)
                       (zettel-workspace-connect-connection-address
                        (zettel-workspace-link-successor))))
        (should-not (zettel-workspace-itest--logged-p
                     primary "elisp.link.successor-address-changed"))))))

;;;; ---- Registering an existing directory (`SPC TAB p') ----

(declare-function zettel-workspace-add-project-workspace "commands")
(declare-function zettel-workspace-verbs-select-minted "verbs")

(defmacro zettel-workspace-itest-host--with-registered-directory (daemon dir minted &rest body)
  "Run `zettel-workspace-add-project-workspace' on a fresh DIR against DAEMON, then
BODY.
MINTED is bound to the ref the command handed to
`zettel-workspace-verbs-select-minted'.
The landing and the projectile registration are Doom boundaries: the landing
is recorded, never performed."
  (declare (indent 3) (debug (form symbolp symbolp body)))
  `(let* ((conn (zettel-workspace-connect-open (zettel-workspace-itest-daemon-address ,daemon)))
          (,dir (zettel-workspace-itest--fixture-dir "itest-host-added"))
          (,minted nil))
     (make-directory ,dir t)
     (unwind-protect
         (cl-letf (((symbol-function 'zettel-workspace-link-primary) (lambda () conn))
                   ((symbol-function 'zettel-workspace-verbs-select-minted)
                    (lambda (ref _dispatched-at &optional _lander) (setq ,minted ref))))
           (zettel-workspace-add-project-workspace ,dir)
           (zettel-workspace-itest--wait-until (lambda () ,minted) nil
                                         "RegisterWorkspace's ref to reach the landing")
           ,@body)
       (zettel-workspace-connect-close conn))))

(ert-deftest zettel-workspace-itest-host-adding-a-directory-sends-the-daemon-that-directory ()
  "`SPC TAB p' hands the daemon the directory it was given."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-registered-directory daemon dir minted
      (ignore minted)
      ;; Assert.
      (let ((body (car (zettel-workspace-itest--call-bodies daemon "RegisterWorkspace"))))
        (should (equal (file-name-as-directory (zettel-workspace-itest--body-field body 'dir))
                       (file-name-as-directory dir)))))))

(ert-deftest zettel-workspace-itest-host-adding-a-directory-sends-no-identity ()
  "The register request carries a directory and no identity: the daemon mints it."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-registered-directory daemon dir minted
      (ignore dir minted)
      ;; Assert.
      (let ((body (car (zettel-workspace-itest--call-bodies daemon "RegisterWorkspace"))))
        (should (null (zettel-workspace-itest--body-field body 'id)))))))

(ert-deftest zettel-workspace-itest-host-adding-a-directory-lands-on-the-daemons-minted-ref ()
  "The workspace Emacs stands on is the ref the daemon answered with."
  ;; Arrange / Act.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-registered-directory daemon dir minted
      (ignore dir)
      ;; Assert.
      (should (stringp (plist-get minted :id)))
      (should-not (string-empty-p (plist-get minted :id))))))

;;;; ---- The gui frontend's durable session id, off the host stream ----

(declare-function zettel-workspace--gui-durable-session-id "frontend")
(declare-function zettel-workspace-host-vendor-session-id "host")

(defun zettel-workspace-itest-host--await-vendor-id (daemon ref)
  "Push a live host state on DAEMON for REF and wait for its vendor id to land."
  (zettel-workspace-itest-host--push-host daemon (plist-get ref :id)
                                    (zettel-workspace-itest-host--live 'open))
  (zettel-workspace-itest--wait-until
   (lambda () (zettel-workspace-host-vendor-session-id zettel-workspace-itest-host--ws))
   nil "the live arm's vendor session id"))

(ert-deftest zettel-workspace-itest-host-the-gui-durable-session-id-is-the-vendor-conversation ()
  "The gui capability answers the vendor id the daemon's host push published."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--await-vendor-id daemon ref)
      ;; Assert.
      (should (equal (zettel-workspace--gui-durable-session-id zettel-workspace-itest-host--ws)
                     "vendor-1")))))

(ert-deftest zettel-workspace-itest-host-the-gui-durable-session-id-has-exactly-one-source ()
  "The capability and the host stream's accessor answer the same id."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--await-vendor-id daemon ref)
      ;; Assert.
      (should (equal (zettel-workspace--gui-durable-session-id zettel-workspace-itest-host--ws)
                     (zettel-workspace-host-vendor-session-id zettel-workspace-itest-host--ws))))))

(ert-deftest zettel-workspace-itest-host-the-gui-durable-session-id-is-not-the-ref-id ()
  "The vendor conversation's uuid is not the daemon-minted echo token."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      ;; Act.
      (zettel-workspace-itest-host--await-vendor-id daemon ref)
      ;; Assert.
      (should-not (equal (zettel-workspace--gui-durable-session-id zettel-workspace-itest-host--ws)
                         (plist-get ref :id))))))

(ert-deftest zettel-workspace-itest-host-the-gui-durable-session-id-holds-while-a-turn-runs ()
  "A later host push in the same conversation does not move the id."
  ;; Arrange.
  (zettel-workspace-itest--with-fake-daemon daemon
    (zettel-workspace-itest-host--with-subscription daemon ref
      (zettel-workspace-itest-host--await-vendor-id daemon ref)
      (let ((before (zettel-workspace--gui-durable-session-id zettel-workspace-itest-host--ws)))
        ;; Act.
        (zettel-workspace-itest-host--push-host daemon (plist-get ref :id)
                                          (zettel-workspace-itest-host--live 'merging))
        (zettel-workspace-itest--wait-until
         (lambda () (eq (zettel-workspace-host-composer-gate zettel-workspace-itest-host--ws) :merging))
         nil "the second push to land")
        ;; Assert.
        (should (equal (zettel-workspace--gui-durable-session-id zettel-workspace-itest-host--ws)
                       before))))))

(provide 'test-integration-host)

;;; test-integration-host.el ends here
