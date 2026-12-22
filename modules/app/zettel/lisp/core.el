;;; core.el --- Zettel core definitions -*- lexical-binding: t; -*-

;;; Code:

;; Cross-file forward declarations.  These sources load in the dependency
;; order config.el establishes and resolve each other's calls at call time,
;; so the declarations below exist for the byte-compiler alone.
(declare-function zettel-workspace--kill-buffer-safely "worktree")
(declare-function zettel-workspace--ws-add-buffer "workspace")
(declare-function zettel-workspace--ws-current-name "workspace")
(declare-function zettel-workspace--ws-dir "status")
(declare-function zettel-workspace--ws-get "workspace")
(declare-function zettel-workspace--ws-resolve-persp "workspace")

;; Every log call in this file is a log-site macro (log-site.el), so the
;; macros must exist when this file is expanded: config.el loads log-site.el
;; before this file, and a standalone compile requires it here.
(require 'log-site)

;; Special variables owned by other sources in this module, declared here
;; so the byte-compiler binds and reads them dynamically rather than
;; lexically.
(defvar zettel-workspace--workspaces)

(require 'cl-lib)

;;;; ---- Killing a buffer without a query ----

(defun zettel-workspace--kill-buffer-unasked (buf)
  "Kill BUF without running any `kill-buffer-query-functions'.
Answers non-nil when BUF is dead afterwards.
THE QUERY LIST IS BOUND INSIDE BUF.  `kill-buffer' runs BUF's own list, so
binding the list in the caller's buffer clears it only when neither buffer
has a local value: a caller with a local list of its own left the default
standing, BUF's local list ran up to its `t', and the global
`xwidget-kill-buffer-query-function' asked whether to kill a buffer that
has xwidgets (2026-12-15, page views killed from workspace teardowns).
Every kill zettel means to make goes through here, so none can stop
to ask."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf))))
  (not (buffer-live-p buf)))

;;;; ---- Timer registry ----
;;
;; Every long-lived Zettel timer is armed under a KEY through
;; `zettel-workspace--register-timer'.  Keyed registration is what makes arming
;; IDEMPOTENT: re-arming a key cancels and replaces the timer already held
;; under it instead of stacking a second one beside it.
;;
;; The landmine this exists to disarm has two halves, both reachable by an
;; ordinary hot-reload of a subset of the module's files:
;;
;;   (a) loading core.el WITHOUT its timer owners ran `--cancel-all-timers'
;;       and nothing re-armed, leaving zero timers — a dead 1Hz heartbeat
;;       and a frozen tab bar; and
;;   (b) re-loading an owner file WITHOUT a preceding cancel-all pushed a
;;       SECOND timer for the same job, so the heartbeat ran at 2Hz, 3Hz, …
;;
;; (b) is now structurally impossible: arming goes through the key, and a
;; key holds at most one timer.  (a) is caught by
;; `zettel-workspace--assert-heartbeat-armed' at the bottom of this file.

(defvar zettel-workspace--timers nil
  "List of active timers created by zettel.
Cancelled and reset whenever this file is re-evaluated.  Every entry is
also reachable by key through `zettel-workspace--keyed-timers'.")

(defvar zettel-workspace--keyed-timers nil
  "Alist of (KEY . TIMER) for every timer armed via
`zettel-workspace--register-timer'.
KEY is a keyword naming the JOB, not the timer object, so re-arming the
same job replaces its timer rather than adding one.  Reset alongside
`zettel-workspace--timers' by `zettel-workspace--cancel-all-timers'.")

(defconst zettel-workspace--required-timer-keys
  '((:state-poll    . zettel-workspace--arm-state-poll-timer)
    (:autosave      . zettel-workspace--arm-autosave-timer)
    (:stall-sampler . zettel-workspace--arm-stall-sampler))
  "Alist of (KEY . ARM-FUNCTION) for every timer the module must keep armed.

This is the contract `zettel-workspace--assert-heartbeat-armed' enforces: each
KEY names a job that must have exactly one live timer once the module is
loaded, and ARM-FUNCTION is the owner file's entry point for (re-)arming
it.  The owners are `status.el' (:state-poll, the heartbeat that repaints
the tab bar), `autosave.el' (:autosave) and `stall.el' (:stall-sampler, the
command loop's stall measurement).

EVERY KEY HERE MUST HAVE A LIVE OWNER.  Two did not: `:readiness-poll' and
`:workspace-status-export' outlived `readiness.el' and
`workspace-status-export.el', both deleted in the overhaul's dead-module
pre-pass, so their arm functions are defined nowhere.  No load order can
satisfy a key whose owner does not exist, and the deferral cannot either:
every cold start spent its idle second waiting and then warned
`outcome=unavailable reason=owner-not-loaded' twice, for jobs the daemon's
own roster push and address file had already taken over.  A key added here
without an owner is that warning again, forever.

Declared HERE rather than accumulated by the owners so a core.el loaded
by itself still knows what is supposed to be running — which is exactly
the case where the owners have not run and cannot have registered
anything.")

(defun zettel-workspace--timer-armed-p (key)
  "Return non-nil when KEY holds a timer that is actually scheduled.
A cancelled timer is still a `timerp', so membership in `timer-list' /
`timer-idle-list' is the only honest test of \"armed\"."
  (let ((timer (cdr (assq key zettel-workspace--keyed-timers))))
    (and (timerp timer)
         (or (memq timer timer-list)
             (memq timer timer-idle-list))
         t)))

(defvar zettel-workspace--quiet-paused-timer-keys nil
  "The keys of `zettel-workspace--required-timer-keys' the lid-closed quiet state
has paused (persistent-wifi.el).  A paused key is not a strand:
`zettel-workspace--assert-heartbeat-armed' reports it paused and leaves it, and
leaving the quiet state re-arms it.")

(defun zettel-workspace--register-timer (key timer)
  "Register TIMER under KEY, cancelling and replacing any timer already held.
KEY is a keyword naming the job (see `zettel-workspace--required-timer-keys').
Returns TIMER.

This is the ONLY sanctioned way to arm a long-lived zettel timer:
going through the key is what makes re-loading an owner file idempotent
instead of additive.

Both arguments are invariants of the caller, not user input: a non-symbol
KEY or a non-timer TIMER is a programming error and is signalled rather
than absorbed."
  (unless (and key (symbolp key))
    (error "[zettel] register-timer: KEY must be a non-nil symbol, got %S" key))
  (unless (timerp timer)
    (error "[zettel] register-timer: TIMER must be a timer, got %S" timer))
  (let* ((cell (assq key zettel-workspace--keyed-timers))
         (prior (cdr cell))
         (replaced (timerp prior)))
    (when replaced
      (cancel-timer prior)
      (setq zettel-workspace--timers (delq prior zettel-workspace--timers)))
    (if cell
        (setcdr cell timer)
      (setq zettel-workspace--keyed-timers
            (append zettel-workspace--keyed-timers (list (cons key timer)))))
    (push timer zettel-workspace--timers)
    ;; Guard: owner files can arm before `zettel-workspace--log' exists on an
    ;; unusual load order; the registration itself must not depend on it.
    (when (fboundp 'zettel-workspace--emit-log-record)
      (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state") "register-timer: key={key} replaced={replaced} timer={timer} keyed-count={keyed_count} total-count={total_count}"
                       :key key :replaced (if replaced "t" "nil") :timer (prin1-to-string timer)
                       :keyed_count (length zettel-workspace--keyed-timers) :total_count (length zettel-workspace--timers)))
    timer))

(defun zettel-workspace--cancel-timer-key (key)
  "Cancel and deregister the timer held under KEY.
Returns non-nil when a timer was actually cancelled."
  (let* ((cell (assq key zettel-workspace--keyed-timers))
         (timer (cdr cell))
         (cancelled (timerp timer)))
    (when cancelled
      (cancel-timer timer)
      (setq zettel-workspace--timers (delq timer zettel-workspace--timers)))
    (when cell
      (setq zettel-workspace--keyed-timers (delq cell zettel-workspace--keyed-timers)))
    ;; Only a cancel that cancelled something is an event: asking to cancel a
    ;; key that holds no timer is how every caller makes sure, and recording
    ;; each of those asks was hundreds of records a switch.
    (when (and cancelled (fboundp 'zettel-workspace--emit-log-record))
      (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state") "cancel-timer-key: key={key} cancelled=t keyed-count={keyed_count}"
                       :key key :keyed_count (length zettel-workspace--keyed-timers)))
    cancelled))

(defun zettel-workspace--cancel-all-timers ()
  "Cancel every timer in `zettel-workspace--timers' and reset both registries.

THE ONLY TIMERS LEFT ARE REGISTERED ONES.  The workspace-state update
chain this used to tear down separately — one-shot `run-at-time'
continuations outside the registry — died with the local state machine:
the roster pushes every workspace's state, so nothing polls and there is
no unregistered chain to leave armed across a reload."
  (let ((count (length zettel-workspace--timers))
        (keyed-count (length zettel-workspace--keyed-timers)))
    (dolist (timer zettel-workspace--timers)
      (when (timerp timer)
        (cancel-timer timer)))
    (setq zettel-workspace--timers nil)
    (setq zettel-workspace--keyed-timers nil)
    ;; Guard: this function is called at load time (line below), before
    ;; zettel-workspace--log is defined.  Only log when logging is available.
    (when (fboundp 'zettel-workspace--emit-log-record)
      (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state") "cancel-all-timers: cancelled={cancelled} keyed-cleared={keyed_cleared}"
                       :cancelled count :keyed_cleared keyed-count))))

(zettel-workspace--cancel-all-timers)

;;;; ---- Serialized reports ----
;;
;; A REPORT OF STATE TO THE DAEMON is sent ONE AT A TIME.  Two unary calls in
;; flight at once may land in either order, and the daemon would keep
;; whichever arrived last rather than the state Emacs holds now.  So while a
;; report is in flight a new one is OWED, and once the one in flight ends the
;; report runs again, reading the state as it stands then: the daemon's state
;; always ends on Emacs's.  THE ONE SERIALIZER every such report runs
;; through (the desktop focus, the composer's entries).
;;
;; A REPORT OF AN EVENT is sent one at a time too, but never coalesced: each
;; is counted by the daemon, so every one is sent, in the order it was made,
;; the next once the one in flight has ended (`zettel-workspace-serial-queue-send';
;; the page loads and unloads).

(cl-defstruct (zettel-workspace-serial
               (:constructor zettel-workspace-serial-create))
  "One serialized report: whether a call is in flight, and whether one is owed."
  (in-flight nil)
  (owed nil))

(defun zettel-workspace-serial-send (serial report send)
  "Run SEND for SERIAL unless a call is in flight, in which case owe REPORT.
SEND is called with one argument, DONE, a function to call once the call
has ended, answered or failed; DONE then runs REPORT again when one was
owed meanwhile.  Answers `:owed' when the call was owed, `:sent' when SEND
ran."
  (if (zettel-workspace-serial-in-flight serial)
      (progn (setf (zettel-workspace-serial-owed serial) t) :owed)
    (setf (zettel-workspace-serial-in-flight serial) t
          (zettel-workspace-serial-owed serial) nil)
    (funcall send (lambda ()
                    (setf (zettel-workspace-serial-in-flight serial) nil)
                    (when (zettel-workspace-serial-owed serial)
                      (setf (zettel-workspace-serial-owed serial) nil)
                      (funcall report))))
    :sent))

(defun zettel-workspace-serial-queue-send (lines key send)
  "Run SEND once every earlier send queued under KEY of LINES has ended.
LINES is a hash table of the sends not yet ended, by key, the one in
flight first.  SEND is called with one argument, DONE, a function to call
once the call has ended, answered or failed; DONE then runs the next send
queued under KEY.  Sends under different keys never wait on each other.
Answers `:queued' when SEND waits behind another, `:sent' when it ran."
  (let ((line (gethash key lines)))
    (if line
        (progn (puthash key (append line (list send)) lines) :queued)
      (puthash key (list send) lines)
      (zettel-workspace-serial--queue-run lines key send)
      :sent)))

(defun zettel-workspace-serial--queue-run (lines key send)
  "Run SEND, the head of KEY's line in LINES, and on its end the next."
  (funcall send (lambda ()
                  (let ((rest (cdr (gethash key lines))))
                    (if (null rest)
                        (remhash key lines)
                      (puthash key rest lines)
                      (zettel-workspace-serial--queue-run lines key (car rest)))))))

(declare-function zettel-workspace-link-newest "daemon-link")

(defun zettel-workspace-serial-send-to-newest (serial report scope label send)
  "Run SEND for SERIAL against the newest daemon, one report at a time.
THE ONE DISPATCH of every daemon-wide report (the desktop focus, the
recency walk's reach): such a report belongs to the daemon that serves
next, `zettel-workspace-link-newest', never to one a handover is leaving.  SEND
is called with CONN and DONE (`zettel-workspace-serial-send'); REPORT runs again
when one is owed.  With no link there is nothing to tell, which is recorded
under SCOPE as `elisp.LABEL skipped reason=no-link'; the link edge that
answers the next daemon reports again.  An owed report is recorded as
`elisp.LABEL owed reason=in-flight'."
  (let ((conn (zettel-workspace-link-newest)))
    (if (null conn)
        (zettel-workspace--log scope "elisp.{label} skipped reason=no-link" :label label)
      (when (eq (zettel-workspace-serial-send serial report (lambda (done) (funcall send conn done)))
                :owed)
        (zettel-workspace--log scope "elisp.{label} owed reason=in-flight" :label label)))))

;;;; ---- One-shot settle latch ----
;;
;; Every asynchronous operation in this module races several arrivals for
;; the right to finish it: the daemon's ack, a deadline timer, a polling
;; tick, a command rejection.  Exactly one of them may settle the
;; operation, and settling means three things happening together —
;; claiming the one-shot flag, cancelling the timers the operation armed,
;; and releasing whatever it registered elsewhere.
;;
;; Written inline, that sequence is INTERRUPTIBLE.  `C-g' landing between
;; the flag and the timer cancels leaves a settled operation with a live
;; deadline timer behind it; landing between the cancels and the release
;; leaves a workspace registered to a request nothing will ever untrack.
;; Both are exactly the stranded state the heartbeat assertion reports as
;; `outcome=stranded'.
;;
;; The latch below makes the sequence UNINTERRUPTIBLE instead of merely
;; short: `zettel-workspace--latch-claim' runs the whole of it with `inhibit-quit'
;; bound, so a quit arriving anywhere inside is held until the state is
;; consistent again.  Continuations run OUTSIDE that guard — a quit there
;; abandons the caller's work, which is what the user asked for, and finds
;; the registry already whole.
;;
;; Timers are held by KEY (`zettel-workspace--latch-set-timer') rather than in a
;; list, because a polling operation re-arms the same logical timer many
;; times per settle and a list would accumulate one entry per tick.  A
;; timer armed after the latch is claimed is cancelled on the spot rather
;; than recorded, which is what makes "no timer outlives its operation" a
;; structural property of the latch instead of a discipline every caller
;; has to keep.

(cl-defstruct (zettel-workspace--latch
               (:constructor zettel-workspace--make-latch (&optional cleanup))
               (:copier nil))
  "A one-shot, quit-safe settle guard for one asynchronous operation.

CLEANUP is an optional thunk run — with quit inhibited, after the latch's
timers are cancelled — by the single `zettel-workspace--latch-claim' that wins.
It is where the operation releases correlation handles it registered
elsewhere (tracked command ids, in-flight reservations).

TIMERS is an alist of (KEY . TIMER); see `zettel-workspace--latch-set-timer'."
  settled timers cleanup)

(defun zettel-workspace--latch-set-timer (latch key timer)
  "Hold TIMER on LATCH under KEY, cancelling any timer already held there.
KEY is a symbol naming the ROLE the timer plays for the operation
\(`deadline', `poll'), so re-arming a poll replaces its predecessor
instead of accumulating beside it.

A latch that is already settled records nothing and cancels TIMER
immediately: the operation it belonged to is over, so the only correct
lifetime for a timer arriving late is none at all.  Returns TIMER when it
was recorded, nil when it was cancelled as late.

Runs with quit inhibited: a `C-g' between cancelling the predecessor and
recording the replacement would strand whichever one the latch is no
longer holding."
  (unless (zettel-workspace--latch-p latch)
    (error "[zettel] latch-set-timer: LATCH must be a latch, got %S" latch))
  (unless (and key (symbolp key))
    (error "[zettel] latch-set-timer: KEY must be a non-nil symbol, got %S" key))
  (let ((inhibit-quit t))
    (if (zettel-workspace--latch-settled latch)
        (progn (when (timerp timer) (cancel-timer timer)) nil)
      (let* ((cell (assq key (zettel-workspace--latch-timers latch)))
             (prior (cdr cell)))
        (when (timerp prior) (cancel-timer prior))
        (if cell
            (setcdr cell timer)
          (setf (zettel-workspace--latch-timers latch)
                (append (zettel-workspace--latch-timers latch) (list (cons key timer)))))
        timer))))

(defun zettel-workspace--latch-claim (latch)
  "Claim LATCH for the caller, returning non-nil for exactly one caller.

The winner's claim cancels every timer LATCH holds and runs its CLEANUP
thunk, all with quit inhibited, so the operation's bookkeeping is whole
before any `C-g' is delivered.  Every later caller gets nil and must do
nothing.

The caller runs its own continuation AFTER this returns, deliberately
outside the guard."
  (unless (zettel-workspace--latch-p latch)
    (error "[zettel] latch-claim: LATCH must be a latch, got %S" latch))
  (let ((inhibit-quit t))
    (unless (zettel-workspace--latch-settled latch)
      (setf (zettel-workspace--latch-settled latch) t)
      (dolist (cell (zettel-workspace--latch-timers latch))
        (when (timerp (cdr cell)) (cancel-timer (cdr cell))))
      (setf (zettel-workspace--latch-timers latch) nil)
      (when-let ((cleanup (zettel-workspace--latch-cleanup latch)))
        (funcall cleanup))
      t)))

(defvar zettel-workspace--eager-open-in-progress nil
  "Non-nil while `zettel-workspace--eager-open-panels' transiently activates a
background workspace to pre-build its REPL panels at generation time.

The two `persp-activated-functions' reactions that would misfire on the
eager-open switch-in / build-panels / switch-back consult this flag and
no-op while it is set:

- `zettel-workspace--after-persp-activated' must NOT schedule the async
  `zettel-workspace--on-workspace-switch' — that deferred pass would fire for
  the now-background workspace after focus has returned to the caller and
  reclaim the caller's frame with the background workspace's panels (the
  eviction bug `zettel-workspace--gui-boot' documents).  The panels are built
  directly by `zettel-workspace--eager-open-panels' via the same drains that
  pass would run, so suppressing it loses no work.
- `zettel-workspace--record-workspace-history' must NOT record the transient
  visit — otherwise `SPC b p' would treat the just-generated workspace as
  the caller's previous workspace and stamp a phantom `:last-viewed-at'.")

(defgroup zettel-workspace nil
  "Claude Code REPL integration for Doom Emacs."
  :group 'tools
  :prefix "zettel-workspace-")

;;;; Canonical state directory
;;
;; Zettel's OWN persisted state and cross-process IPC live in a
;; single, account-independent tree at `~/.claude-emacs' — a fixed
;; sibling of the Claude CLI config dir (~/.claude), deliberately
;; separate so account selection can never split it.
;;
;; The path is a plain hardcoded sibling rather than `doom-data-dir' so
;; the managed out-of-process shell scripts (hooks/*.sh) can compute the
;; IDENTICAL location
;; as `$HOME/.claude-emacs' without replicating Doom/XDG internals.
;;
;; The `ZETTEL_STATE_DIR' environment variable overrides the root,
;; honored identically by BOTH the elisp helper below and the shell
;; scripts.  It exists so the test suite can isolate state to a temp dir;
;; production leaves it unset and uses the `~/.claude-emacs' fallback.

;; ---- The shared vocabulary (proto/vocab/) ----
;;
;; A value two runtimes must agree on lives in one JSON file under
;; proto/vocab/, and the elisp side reads it at load rather than spelling it.

(defconst zettel-workspace--vocab-dir
  ;; `proto/' sits at the module root; this file lives in `lisp/'.
  (expand-file-name "../proto/vocab/" (file-name-directory (or load-file-name buffer-file-name)))
  "The directory of the shared cross-language vocabulary files.")

(defun zettel-workspace-vocab-read (file &rest keys)
  "The value at KEYS in the shared vocabulary FILE under proto/vocab/.
FILE is the file\='s name, e.g. \"image-thumbnail.json\"; each of KEYS names one
object member deeper.  The files are checked in, so a missing member is a
broken contract and signals."
  (let ((value (with-temp-buffer
                 (insert-file-contents (expand-file-name file zettel-workspace--vocab-dir))
                 (json-parse-buffer)))
        (path nil))
    (dolist (key keys value)
      (push key path)
      (unless (hash-table-p value)
        (error "zettel: %s at %S is no object" file (reverse (cdr path))))
      (setq value (gethash key value 'zettel-workspace--vocab-missing))
      (when (eq value 'zettel-workspace--vocab-missing)
        (error "zettel: %s has no member %S" file (reverse path))))))

(defconst zettel-workspace--state-dir-env "ZETTEL_STATE_DIR"
  "Name of the environment variable overriding
`zettel-workspace--global-state-dir'.
Honored identically by the managed shell scripts.  Unset in production;
the test suite sets it to a temp dir to isolate state.")

(defconst zettel-workspace--state-dir-default "~/.claude-emacs"
  "Fallback root for zettel state when `zettel-workspace--state-dir-env' is unset.
A fixed sibling of the Claude CLI config dir (~/.claude).")

(defun zettel-workspace--now ()
  "External-boundary wrapper: the host\='s wall clock now, in float seconds.
The one seam a measurement reads its clock through, so a test steps the
clock by stubbing this alone."
  (float-time))

(defun zettel-workspace--now-unix-ms ()
  "The host\='s wall clock now, in Unix milliseconds.
The one spelling of the instants zettel puts on the wire and compares:
the daemon and the page read the same host clock, so an instant stamped
here measures against theirs."
  (truncate (* 1000 (float-time))))

(defun zettel-workspace--global-state-dir ()
  "Return zettel's canonical state directory (with trailing slash).
Resolves the `zettel-workspace--state-dir-env' override, else
`zettel-workspace--state-dir-default' (~/.claude-emacs).  See the commentary
above for why this is a fixed sibling dir rather than `doom-data-dir'.
Creates nothing."
  (file-name-as-directory
   (expand-file-name (or (getenv zettel-workspace--state-dir-env)
                         zettel-workspace--state-dir-default))))

(defun zettel-workspace--global-state-file (relative)
  "Return the absolute path of RELATIVE under `zettel-workspace--global-state-dir'.
RELATIVE is a path fragment such as \"workspaces.el\" or \"output\".  An
empty string yields the state dir itself.  The parent directory is NOT
created here."
  (expand-file-name relative (zettel-workspace--global-state-dir)))

(defun zettel-workspace--write-file-atomically (file text &optional binary)
  "Write TEXT to FILE as UTF-8, ATOMICALLY, and return FILE.
BINARY non-nil writes TEXT, a unibyte string, as the bytes it holds,
with no encoding at all (an image's bytes).
TEXT goes to a hidden temporary sibling of FILE, `.<name>.<random>.tmp',
which is then renamed over FILE: FILE holds its previous contents or TEXT
in full and never a torn write, and a directory watcher matching FILE\='s
own name never sees the temporary.  FILE\='s parent directory is created
when missing.  A failure removes the temporary and is re-signalled; the
caller owns logging it, because only the caller knows what was lost."
  (let* ((file (expand-file-name file))
         (dir (file-name-directory file))
         tmp)
    (condition-case err
        (progn
          (make-directory dir t)
          (setq tmp (make-temp-file
                     (expand-file-name (concat "." (file-name-nondirectory file) ".") dir)
                     nil ".tmp"))
          (let ((coding-system-for-write (if binary 'no-conversion 'utf-8-unix)))
            (with-temp-file tmp
              (when binary (set-buffer-multibyte nil))
              (insert text)))
          (rename-file tmp file t)
          file)
      (error
       (when (and tmp (file-exists-p tmp))
         (delete-file tmp))
       (signal (car err) (cdr err))))))

(defconst zettel-workspace--legacy-state-migrations
  '(("~/.claude/emacs"                  . "")
    ("~/.claude/workspace-notifications" . "workspace-notifications"))
  "Alist (LEGACY-ABS . NEW-RELATIVE) of state dirs to migrate once.
LEGACY-ABS is the old location under the Claude CLI config dir;
NEW-RELATIVE is the fragment under `zettel-workspace--global-state-dir'.  The
legacy `~/.claude/emacs' dir flattens onto the state-dir root (empty
NEW-RELATIVE), so `~/.claude/emacs/workspaces.el' becomes
`~/.claude-emacs/workspaces.el'.")

(defun zettel-workspace--migrate-legacy-state ()
  "One-time move of zettel state out of the legacy ~/.claude location.
Historically zettel kept its own state and IPC under the Claude CLI
config dir; it now lives under `zettel-workspace--global-state-dir'.  For each
entry
in `zettel-workspace--legacy-state-migrations' whose legacy path still exists
and whose new counterpart does NOT, move it.  Idempotent: a no-op once
migrated or on a fresh install.  Never overwrites an existing
new-location path.  A failed move is surfaced (warned/logged), never
swallowed, and does not abort the remaining migrations."
  (dolist (pair zettel-workspace--legacy-state-migrations)
    (let ((old (expand-file-name (car pair)))
          (new (zettel-workspace--global-state-file (cdr pair))))
      (when (and (file-exists-p old) (not (file-exists-p new)))
        (condition-case err
            (progn
              (make-directory (file-name-directory (directory-file-name new)) t)
              (rename-file old new)
              ;; This runs at load time BEFORE the severity ladder below is
              ;; defined (the `fboundp' guard is exactly that case), so the
              ;; fallback cannot call `zettel-workspace--info' / `zettel-workspace--warn'.
              ;; The success line is quieted with `inhibit-message' (*Messages*
              ;; only, never the echo area); the failure line stays a LOUD bare
              ;; `message', which is already the channel `zettel-workspace--warn'
              ;; would have used.
              (if (fboundp 'zettel-workspace--emit-log-record)
                  (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state") "migrate-legacy-state: moved {old} -> {new}" :old old :new new)
                (let ((inhibit-message t))
                  (message "[zettel] migrated state %s -> %s" old new))))
          (error
           (message "[zettel] WARNING: state migration %s -> %s failed: %S"
                    old new err)))))))

;; Run only in a real interactive session.  The `noninteractive' guard
;; keeps batch invocations (the ERT suite, CI, ad-hoc `emacs -batch'
;; scripts) from MOVING the developer's live ~/.claude state out from
;; under a separately-running interactive Emacs — which would split state
;; across the two locations.  The function itself is still exercised
;; directly (with isolated temp paths) by test-core.el.
(unless noninteractive
  (zettel-workspace--migrate-legacy-state))

(defcustom zettel-debug nil
  "Controls debug visibility without changing durable persistence.
nil suppresses debug output from *Messages*; t shows standard debug output;
\\='verbose also shows high-frequency events (window changes, resolve-root,
process-alive predicates, sentinel re-entry).

THIS SETTING CONTROLS VISIBILITY ONLY.  It does not gate the durable
sinks and never has: records still persist whenever they clear
`zettel-workspace-log-file-level' and `zettel-workspace-log-to-file' is non-nil.
If
what you want is a smaller LOG FILE, this is the wrong knob — set
`zettel-workspace-log-file-level'.  Use \\[zettel-workspace-toggle-debug] (with a
`C-u' prefix for verbose) to flip at runtime."
  :type '(choice (const :tag "Off" nil)
                 (const :tag "On" t)
                 (const :tag "Verbose" verbose))
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-to-file t
  "Master kill-switch for file-writing of zettel log lines.
When non-nil (the default), every call to `zettel-workspace--log',
`zettel-workspace--info', `zettel-workspace--warn',
`zettel-workspace--error', or `zettel-workspace--fatal' appends its JSONL record
to
the workspace's canonical
sink, or to `zettel-workspace-log-file-name' when the call is genuinely
workspace-agnostic, REGARDLESS of `zettel-debug'.
`zettel-workspace--log-verbose' persists as well; `zettel-debug' controls
only *Messages* visibility.  This is the ALL-OR-NOTHING switch; for a
threshold that keeps warnings and errors while dropping chatter, use
`zettel-workspace-log-file-level'.  `setq' this variable to flip the
kill-switch at runtime."
  :type 'boolean
  :group 'zettel-workspace)

(defconst zettel-workspace--log-level-window-seconds 300
  "The longest a durable log level other than `info' may last, in seconds.
A level other than `info' is a WINDOW, never a standing setting: it holds
until its end and then reverts to `info' by itself.  The same rule binds
every runtime (proto/vocab/log-level-window.json).")

(defvar zettel-workspace--log-level-clock #'float-time
  "Function answering the current time in seconds, for level windows.
Tests bind it to move time instead of waiting for it.")

(defvar zettel-workspace--log-level-expires-at nil
  "When the current non-`info' `zettel-workspace-log-file-level' ends, or nil.
Seconds since the epoch.  nil is a level that never ends, which is what
`info' always is and what a direct `setq' of the level gives.")

(defun zettel-workspace--log-level-window (level until now)
  "Decide the durable log level from LEVEL and UNTIL at NOW.
LEVEL and UNTIL are the raw values of `ZETTEL_LOG_LEVEL' and
`ZETTEL_LOG_LEVEL_UNTIL' (nil when unset); UNTIL and NOW are Unix
seconds.  Return a plist: `:level' the symbol to start at, `:until' when it
ends (nil when it never does), `:outcome' one of `default', `honored',
`no_expiry', `expired' or `beyond_window', and `:requested' /
`:requested-until' as read.

A level other than `info' holds only inside an unexpired window no longer
than `zettel-workspace--log-level-window-seconds'; otherwise the answer is
`info'.
An unknown LEVEL or an UNTIL that is not a decimal integer signals: a
setting nobody can read is refused, never reinterpreted."
  (let ((parsed (cond
                 ((null level) 'info)
                 ((member level '("debug" "info" "warn" "error")) (intern level))
                 (t (error "zettel: ZETTEL_LOG_LEVEL must be debug, info, warn, or error; got %S"
                           level))))
        (end (cond
              ((or (null until) (string-empty-p until)) nil)
              ((string-match-p "\\`[+-]?[0-9]+\\'" until) (string-to-number until))
              (t (error "zettel: ZETTEL_LOG_LEVEL_UNTIL must be a Unix second; got %S"
                        until)))))
    (append
     (list :requested level :requested-until until)
     (cond
      ((eq parsed 'info) (list :level 'info :until nil :outcome 'default))
      ((null end) (list :level 'info :until nil :outcome 'no_expiry))
      ((>= now end) (list :level 'info :until nil :outcome 'expired))
      ((> (- end now) zettel-workspace--log-level-window-seconds)
       (list :level 'info :until nil :outcome 'beyond_window))
      (t (list :level parsed :until end :outcome 'honored))))))

(defun zettel-workspace--log-level-selection-from-environment ()
  "Return `zettel-workspace--log-level-window' for this process's environment now."
  (zettel-workspace--log-level-window (getenv "ZETTEL_LOG_LEVEL")
                                (getenv "ZETTEL_LOG_LEVEL_UNTIL")
                                (funcall zettel-workspace--log-level-clock)))

(defun zettel-workspace--log-level-from-environment ()
  "Return the durable log level selected by `ZETTEL_LOG_LEVEL'.
An unset variable selects `info', and so does a level other than `info'
outside the window `ZETTEL_LOG_LEVEL_UNTIL' names.  Any set value
outside the shared `debug|info|warn|error' vocabulary, or a malformed
window, aborts the module load."
  (plist-get (zettel-workspace--log-level-selection-from-environment) :level))

(defcustom zettel-workspace-log-file-level (zettel-workspace--log-level-from-environment)
  "Least severe rung the LOG FILE records.  See the ladder in core.el.

This is the knob `zettel-debug' is repeatedly mistaken for.  That one
governs *Messages* visibility ONLY and has never had any effect on what
reaches disk.

Ordered least to most severe: `debug', `info', `warn', `error'.  A record is
written when its level is at or above this one.  Verbose records carry level
`debug' and persist whenever debug records do; verbosity controls presentation,
not durability.

The initial value comes from `ZETTEL_LOG_LEVEL' at module load and is
`info' when that variable is absent.  A level other than `info' is a window
of at most `zettel-workspace--log-level-window-seconds': it is honored only with
an unexpired `ZETTEL_LOG_LEVEL_UNTIL' (Unix seconds) and reverts to
`info' by itself when the window ends.  The Elisp variable remains the runtime
knob: \\[zettel-workspace-set-log-file-level] changes subsequent records
immediately.

This does NOT control the per-workspace log BUFFERS; see
`zettel-workspace-log-buffer-level'."
  :type '(choice (const :tag "Debug" debug)
                 (const :tag "Info" info)
                 (const :tag "Warnings" warn)
                 (const :tag "Errors only" error))
  :group 'zettel-workspace)

;; `defcustom' preserves an already-bound value across a Doom reload.  The
;; process environment is the shared startup switch, so every module load
;; re-reads it and resets the Elisp knob to the process-level selection --
;; including its window's end, so a leftover debug level never outlives it.
(defvar zettel-workspace--log-level-startup-selection nil
  "The level decision this module load made, noted once logging exists.")

(let ((selection (zettel-workspace--log-level-selection-from-environment)))
  (setq zettel-workspace-log-file-level (plist-get selection :level)
        zettel-workspace--log-level-expires-at (plist-get selection :until)
        zettel-workspace--log-level-startup-selection selection))

(defcustom zettel-workspace-log-buffer-level 'warn
  "Least severe rung the per-workspace log BUFFERS display.

Same ladder as `zettel-workspace-log-file-level', and independent of it: the
file is a forensic record nobody reads top to bottom, while these buffers
are read by a human, live, while debugging.  The verbose rung is
hot-path chatter — `json-null-if-nil', `ws-keyword-to-string',
`sidebar-tick' — which drowns out the lines a reader is actually
following, so the default keeps it out of the buffers while the file goes
on recording it.

THE DEFAULT IS `warn', which is deliberately stricter than the file's.
These buffers exist to show a human what went WRONG in a workspace, and a
running commentary of ordinary debug lines buries that.  Lower it to
`debug' to follow a workspace's ordinary activity, or to `verbose' when
the chatter itself is the object of study."
  :type '(choice (const :tag "Verbose (everything)" verbose)
                 (const :tag "Debug" debug)
                 (const :tag "Info" info)
                 (const :tag "Warnings (default)" warn)
                 (const :tag "Errors only" error))
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-size-cap-bytes (* 64 1024 1024)
  "Maximum bytes in one active Emacs log generation.  Default 64 MiB.
The write that would cross the cap first moves the active file to `.1', shifts
older generations, and writes the complete new record to a fresh file."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-generation-count 5
  "Number of completed Emacs log generations retained beside the active file.
`.1' is the newest completed generation and `.N' is the oldest."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-workspace-dir-hash-length 8
  "Number of hex characters from the MD5 of a workspace's canonical directory.
This is the width of `workspace_dir_hash', the shim-held kernel lock file's
derivation (`dlog.WorkspaceDirHashLength').  It is NOT a `workspace_id':
that identity is minted by the daemon and only received here."
  :type 'integer
  :group 'zettel-workspace)

(defun zettel-workspace--default-log-directory ()
  "Return zettel's private directory under the OS temporary root.
It held the central sink until the sink moved under the state root's
`logs/' (see `zettel-workspace--default-log-file-name'); it is still validated
as private whenever `zettel-workspace-log-file-name' is customized into it.
The numeric Unix user ID keeps users from colliding when
`temporary-file-directory' names a shared directory such as /tmp on Linux.
The directory is not created here.

Do not instrument this path resolver through the logging ladder: resolving
the logfile path is itself a prerequisite for emitting a log line."
  (unless (and (stringp temporary-file-directory)
               (not (string= temporary-file-directory ""))
               (file-name-absolute-p temporary-file-directory))
    (error "zettel-workspace--default-log-directory: invalid temporary-file-directory=%S"
           temporary-file-directory))
  (file-name-as-directory
   (expand-file-name (format "doom-zettel-%d" (user-uid))
                     temporary-file-directory)))

(defconst zettel-workspace--central-log-file-basename "emacs.central.log"
  "File name of the durable central Emacs sink inside the state `logs/'.
It follows that directory's `<runtime>.<kind>.log' scheme, beside the
daemon's own `daemon.run.log'.")

(defconst zettel-workspace--default-log-file-name
  (zettel-workspace--global-state-file
   (concat "logs/" zettel-workspace--central-log-file-basename))
  "Default durable path for workspace-agnostic zettel records.

THE CENTRAL SINK LIVES BESIDE EVERY OTHER DURABLE TARGET (owner ruling,
2026-09-27): `~/.claude-emacs/logs/emacs.central.log'.  Creation, fork,
kill, teardown and daemon administration are recorded under the
`:zettel-workspace-central' scope, and a record a person is asked to read must
not sit where the operating system may sweep it or where a per-launcher
TMPDIR moves it -- the same rule the workspace targets already follow
\(`zettel-workspace--emacs-log-target-directory').")

(defconst zettel-workspace--retired-state-log-file-name
  (zettel-workspace--global-state-file "doom-zettel.log")
  "Retired pre-temp-directory default for workspace-agnostic records.")

(defconst zettel-workspace--retired-temp-log-file-name
  (expand-file-name "doom-zettel.log"
                    (zettel-workspace--default-log-directory))
  "Retired OS-temporary default for workspace-agnostic records.")

(defun zettel-workspace--normalize-log-file-name (value)
  "Return the active logfile path for configured VALUE.
Each retired default -- the state-tree root file and the OS-temporary
file -- is redirected to the current default so reloading this module
updates an already-bound defcustom.  Every other explicit path is
preserved.  No file is moved, copied, read, or deleted."
  (if (member (expand-file-name value)
              (list (expand-file-name zettel-workspace--retired-state-log-file-name)
                    (expand-file-name zettel-workspace--retired-temp-log-file-name)))
      zettel-workspace--default-log-file-name
    value))

(defcustom zettel-workspace-log-file-name zettel-workspace--default-log-file-name
  "Path to the workspace-agnostic zettel log file.
Defaults to `emacs.central.log' in the state root's `logs/' directory,
normally ~/.claude-emacs/logs/emacs.central.log, beside the daemon's
`daemon.run.log' and every workspace's log target.

Workspace-owned records do not use this path.  They persist through the
workspace's canonical .claude/emacs/emacs.log symlink.

Logs at the retired defaults are intentionally neither migrated nor
deleted.  The value is passed through `expand-file-name', and the parent
directory is created on demand by `zettel-workspace--logfile-path'."
  :type 'string
  :group 'zettel-workspace)

;; `defcustom' does not reset an already-bound variable during a Doom module
;; reload.  Redirect the exact retired default so this change takes effect
;; without an Emacs restart.  This runs before the logging ladder exists and
;; intentionally performs no file migration or logging.
(setq zettel-workspace-log-file-name
      (zettel-workspace--normalize-log-file-name zettel-workspace-log-file-name))

;; NOTE: zettel-workspace-default-workspace-name was removed as part of the
;; no-defaults-no-fallbacks refactor.  Buffer naming now errors when no
;; workspace name can be determined, rather than silently using "default"
;; (which caused unrelated contexts to collide on the same buffer).

(defcustom zettel-workspace-ws-name-allowed-chars-re "[^[:alnum:]_-]"
  "Regexp matching characters to replace in workspace names.
Characters matching this pattern are replaced with underscores."
  :type 'string
  :group 'zettel-workspace)

(defcustom zettel-workspace-panel-buffer-name-format "*agent-panel%s-%s*"
  "Format string for agent panel buffer names.
First %s is the suffix (e.g. \"-input\" or empty), second %s is the
workspace name."
  :type 'string
  :group 'zettel-workspace)

;;; Workspace-name prefix

(defun zettel-workspace--workspace-prefix ()
  "Return the workspace-name prefix from the workspace-prefix env vars.
Reads AGENT_WORKSPACE_PREFIX first, falling back to the legacy
CLAUDE_WORKSPACE_PREFIX (external launchers still set the old name).
Returns the bare prefix with no trailing slash (e.g. \"ABC\"), or the
empty string when neither env var is set or non-empty.  This mirrors how
the workspace-dispatch run.sh derives the branch prefix solely from the
same env vars, so the Emacs process must be launched with one of them
set to obtain a prefix."
  (let ((new (getenv "AGENT_WORKSPACE_PREFIX"))
        (legacy (getenv "CLAUDE_WORKSPACE_PREFIX")))
    (if (and new (not (string-empty-p new)))
        (progn
          (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                            "workspace-prefix: source=AGENT_WORKSPACE_PREFIX value={value}"
                            :value (prin1-to-string new))
          new)
      (let ((result (or legacy "")))
        (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                          "workspace-prefix: source=CLAUDE_WORKSPACE_PREFIX value={value}"
                          :value (prin1-to-string result))
        result))))

;;; Kill-cause attribution

(defvar zettel-workspace--kill-cause nil
  "Why the current teardown is happening, for log attribution.
Every entry point that kills an agent session or tears down a
workspace let-binds this to a short human-readable cause string
\(e.g. \"interactive kill command\", \"merged-clear idle timer (auto)\")
for the dynamic extent of the teardown.  The shared chokepoints
\(`zettel-workspace--kill-one-workspace', `zettel-workspace--finish-workspace',
`zettel-workspace--ws-del', the frontend kill dispatch) read it into their
log lines so the log always answers HOW a session was killed.  A nil
value logs as \"unattributed(BUG: bind zettel-workspace--kill-cause)\" —
treat that as a missing binding at the initiator, not an acceptable
state.")

(defun zettel-workspace--kill-cause-str ()
  "Return `zettel-workspace--kill-cause' rendered for a log line."
  (or zettel-workspace--kill-cause "unattributed(BUG: bind zettel-workspace--kill-cause)"))

;;; Logging

(defun zettel-workspace--ws-dir-hash-cached (ws)
  "Return the cached workspace DIRECTORY HASH for WS, computing if needed.
Uses :project-dir from the workspace state to derive
md5hex(canonical dir)[:`zettel-workspace-workspace-dir-hash-length'] -- the
derivation the shim-held kernel lock file uses, recorded on every workspace
record as `workspace_dir_hash'.  Caches the result under :ws-dir-hash to
avoid repeated `file-truename' calls.  Returns nil if WS is nil or no
:project-dir is set.

THIS IS NOT A `workspace_id'.  A record's `workspace_id' is the
daemon-minted 16-hex identity every runtime shares
(`zettel-workspace--ws-daemon-log-id'); the two never substitute for each other.
See logging-contract.md (\"JSONL schema\")."
  (when ws
    (or (plist-get (gethash ws zettel-workspace--workspaces) :ws-dir-hash)
        (when-let ((dir (plist-get (gethash ws zettel-workspace--workspaces) :project-dir)))
          (let ((hash (substring (md5 (directory-file-name (file-truename dir)))
                                 0 zettel-workspace-workspace-dir-hash-length)))
            (puthash ws (plist-put (gethash ws zettel-workspace--workspaces) :ws-dir-hash hash)
                     zettel-workspace--workspaces)
            hash)))))

(defun zettel-workspace--ws-daemon-log-id (ws)
  "Return the DAEMON-MINTED workspace id for WS, or nil when unknown.
The roster push is what teaches Emacs this id: each reconciled row writes
its ref onto the workspace (`zettel-workspace--ws-put name :ref ref'), and the
ref carries `:id' -- the 16-hex `wsm.IDLength' identity the daemon minted
and every other runtime stamps as `workspace_id'.  Emacs RECEIVES it; it
never computes one.

Nil is the honest answer before the first roster push has reached this
workspace, and `zettel-workspace--log-add-workspace-identity' then omits
`workspace_id' entirely rather than stamping a path-derived stand-in that
would make one workspace look like two in a harvest grouped by that field."
  (when ws
    (let ((id (or (plist-get (zettel-workspace--ws-get ws :ref) :id)
                  (zettel-workspace--ws-get ws :id))))
      (and (stringp id) (not (string-empty-p id)) id))))

(defun zettel-workspace--format-ws-metadata (ws)
  "Return a context string with all workspace metadata for WS, or \"\".
Includes every meaningful key from the workspace plist in
`zettel-workspace--workspaces'.  Returns \"\" when WS is nil or has no
registered state.  Object-valued keys (buffers, processes, timers,
structs) are represented compactly (live/dead, running/nil, present/nil)."
  (if (or (null ws) (not (boundp 'zettel-workspace--workspaces)))
      ""
    (let ((plist (gethash ws zettel-workspace--workspaces)))
      (if (null plist)
          (format " {ws=%s}" ws)
        (let* ((id       (zettel-workspace--ws-dir-hash-cached ws))
               (dir      (plist-get plist :project-dir))
               (cstate   (plist-get plist :agent-state))
               (rstate   (plist-get plist :repl-state))
               (env      (plist-get plist :active-env))
               (fbuf     (plist-get plist :frontend-buffer))
               (ibuf     (plist-get plist :input-buffer))
               (wt       (plist-get plist :worktree-p))
               (fork     (plist-get plist :fork-session-id))
               (rtimer   (plist-get plist :ready-timer))
               (pri      (plist-get plist :priority))
               (pshow    (plist-get plist :pending-show-panels)))
          (format (concat " {ws=%s id=%s dir=%s cst=%s rst=%s env=%s"
                          " fe=%s in=%s"
                          " wt=%s fork=%s"
                          " rtmr=%s pri=%s pshow=%s}")
                  ws
                  (or id "-")
                  (or dir "-")
                  (or cstate "-")
                  (or rstate "-")
                  (or env "-")
                  (if fbuf (if (buffer-live-p fbuf) "live" "dead") "-")
                  (if ibuf (if (buffer-live-p ibuf) "live" "dead") "-")
                  (if wt "t" "-")
                  (or fork "-")
                  (if rtimer "t" "-")
                  (or pri "-")
                  (if pshow "t" "-")))))))

(defvar zettel-workspace--log-format-bug-captured nil
  "Set to t once a non-string FMT has been captured by
`zettel-workspace--log-format'.
Prevents repeated backtrace captures from flooding the diagnostic buffer.")

(defun zettel-workspace--log-format-capture-bug (fmt)
  "Write a backtrace to *zettel-workspace-log-bug* the first time FMT isn't a
string.
Lets us find the caller passing a bad FMT without crashing it.  Subsequent
bad calls are silently coerced so the log stays usable."
  (unless zettel-workspace--log-format-bug-captured
    (setq zettel-workspace--log-format-bug-captured t)
    (let ((buf (get-buffer-create "*zettel-workspace-log-bug*"))
          (bt (with-output-to-string (ignore-errors (backtrace)))))
      (with-current-buffer buf
        (goto-char (point-max))
        (insert (format "\n=== non-string fmt=%S at %s ===\n"
                        fmt (format-time-string "%H:%M:%S.%3N")))
        (insert bt)))))

(defun zettel-workspace--log-format (ws fmt)
  "Return FMT with a timestamp, [zettel] tag, and trailing workspace context.
WS is the workspace name (or nil for workspace-free contexts).  When non-nil,
all workspace metadata from `zettel-workspace--workspaces' is appended after
FMT.

Hardened against non-string FMT: captures a backtrace to
*zettel-workspace-log-bug*
the first time it happens, then coerces the value so the caller doesn't crash.

Note: callers using this to build a format string for `apply #\\='message'
should be aware that the returned string embeds the workspace metadata
literally, so any `%' characters in metadata will be interpreted as
format directives.  `zettel-workspace--build-log-text' avoids this by passing
metadata as an argument rather than splicing it into the format."
  (let ((safe-fmt (if (stringp fmt)
                      fmt
                    (zettel-workspace--log-format-capture-bug fmt)
                    (format "[BUG non-string-fmt=%S]" fmt))))
    (concat (format-time-string "%H:%M:%S.%3N") " [zettel] "
            safe-fmt (zettel-workspace--format-ws-metadata ws))))

(defvar zettel-workspace--validated-private-log-directories
  (make-hash-table :test #'equal)
  "Private temporary log directories validated during this Emacs process.")

(defun zettel-workspace--logfile-path ()
  "Return the expanded path of `zettel-workspace-log-file-name'.
The parent directory is created if it does not exist.  The state root's
`logs/' directory, where the default sink lives, is required to be a real
directory rather than a symlink.  The retired UID-qualified temporary
directory, when a customized path still names it, is required to be a real
directory owned by the current user and is forced to mode 0700.

Do not instrument this helper through the logging ladder: it is called while
constructing every file-backed log entry."
  (let* ((path (expand-file-name zettel-workspace-log-file-name))
         (dir (file-name-directory path)))
    (unless (file-directory-p dir)
      (make-directory dir t)
      (remhash dir zettel-workspace--validated-private-log-directories))
    (when (equal (directory-file-name dir)
                 (directory-file-name (zettel-workspace--default-log-directory)))
      (zettel-workspace--validate-private-log-directory dir))
    ;; The state `logs/' directory holds every Emacs target, so the central
    ;; sink is held to the SAME real-directory rule the workspace targets are
    ;; minted under: a symlinked `logs/' is refused, never followed.
    (when (equal (directory-file-name dir)
                 (directory-file-name (zettel-workspace--emacs-log-target-directory)))
      (zettel-workspace--ensure-real-log-directory dir))
    path))

(defun zettel-workspace--validate-private-log-directory (dir)
  "Validate ownership and permissions for private temporary log DIR once.
Validation is cached because this path runs for every file-backed log line.
`zettel-workspace--logfile-path' evicts the cache entry whenever it has to
recreate
DIR.  This helper intentionally does not log because doing so would recurse."
  (unless (gethash dir zettel-workspace--validated-private-log-directories)
    (when (file-symlink-p (directory-file-name dir))
      (error "zettel-workspace--validate-private-log-directory: directory is a symlink: %s"
             dir))
    (let* ((attrs (file-attributes dir 'integer))
           (owner (and attrs (file-attribute-user-id attrs))))
      (unless (equal owner (user-uid))
        (error "zettel-workspace--validate-private-log-directory: owner=%S expected=%S path=%s"
               owner (user-uid) dir)))
    (set-file-modes dir #o700)
    (puthash dir t zettel-workspace--validated-private-log-directories)))

(defvar zettel-workspace--workspace-log-targets (make-hash-table :test #'equal)
  "Runtime-owned external targets for workspace `emacs.log' symlinks.

KEYED BY THE WORKSPACE'S IDENTITY, NOT BY ITS NAME
\(`zettel-workspace--workspace-log-target-key'), because the thing a target
belongs to is a DIRECTORY and the name is only one spelling of it.

Keyed by name, two names for one directory each installed their own
target and each overwrote the other's canonical `emacs.log' symlink, so
the LOSER wrote to an orphaned temp file that nothing on disk pointed at.
Measured 2026-08-11: `main' held
`/var/.../zettel-emacs-EGrKmo.log' and `marcos-pr-remediation' held
`/var/.../zettel-emacs-ZqvegH.log' for the SAME `:project-dir' and
the SAME `workspace_id', the symlink pointed at the pseudo's, and every
record the real workspace wrote for a day was invisible in the file every
reader opens.

With the identity as the key that is unrepresentable: one directory has
one target and one link, whatever names resolve to it.")

(defun zettel-workspace--workspace-log-target-key (identity)
  "Return the durable-target registry key for IDENTITY.
IDENTITY is an `zettel-workspace--workspace-log-identity' plist.  Both halves
are in the key because either changing rebinds the sink: a directory-hash
change is a different workspace at the same path, and a project-dir
change is the same workspace at a different path.  NUL-joined because it
is the one byte a path cannot contain, so two identities can never
collide by concatenation.

The DIRECTORY HASH is the half used, not the daemon-minted `workspace_id':
the id is unknown until the roster push arrives, so keying by it would give
one directory two sinks — one for its pre-registration records and one for
the rest — which is exactly the split of records this registry exists to
make unrepresentable."
  (concat (plist-get identity :workspace-dir-hash)
          "\0"
          (plist-get identity :project-dir)))

(defun zettel-workspace--workspace-log-target-entry (ws)
  "Return the durable-target registry entry for WS's identity, or nil.
The registry is keyed by IDENTITY, so a caller holding only a NAME asks
through here rather than rebuilding the key — which is also what keeps a
reader from pinning the key's encoding.

Screened through `zettel-workspace--ws-log-routable-p', the documented predicate
form of the identity resolver's precondition, so a name that owns no sink
answers nil instead of reaching a resolver that would signal.  The signal
itself is untouched at the one call site that must honour it,
`zettel-workspace--workspace-emacs-log-target'."
  (and (zettel-workspace--ws-log-routable-p ws)
       (gethash (zettel-workspace--workspace-log-target-key
                 (zettel-workspace--workspace-log-identity ws))
                zettel-workspace--workspace-log-targets)))

(defconst zettel-workspace--emacs-log-target-prefix "zettel-emacs-"
  "Filename prefix that identifies an Emacs-owned external log target.")

(defun zettel-workspace--json-object (&rest pairs)
  "Return PAIRS as a JSON object with string keys.
Each member of PAIRS is a cons whose car is the field name and whose cdr is
already JSON-serializable.  A hash table avoids the nil/empty-alist ambiguity
in `json-serialize'."
  (let ((object (make-hash-table :test #'equal)))
    (dolist (pair pairs object)
      (puthash (car pair) (cdr pair) object))))

(defconst zettel-workspace--log-timestamp-format "%FT%T.%6N%:z"
  "The log timestamp representation shared by every zettel runtime.
RFC 3339 in the machine's local zone, on a 24-hour clock, with fixed-width
microseconds and an explicit numeric offset.  Fixed width keeps records from
different runtimes lexically comparable.")

(defun zettel-workspace--log-rfc3339-timestamp (&optional time)
  "Return TIME, or the current time, in `zettel-workspace--log-timestamp-format'."
  (format-time-string zettel-workspace--log-timestamp-format time))

(defun zettel-workspace--log-operation (template)
  "Return the stable operation name of a site writing TEMPLATE.
The site carries it, derived at expansion
\(`zettel-workspace-log-site-operation-name'):
TEMPLATE's text with each placeholder spelled `%s', normalized into a
deterministic machine-readable name.  Values never take part in it."
  (zettel-workspace-log-site-operation-name template))

(defvar zettel-workspace--log-dir-truenames (make-hash-table :test #'equal)
  "Each workspace directory's canonical spelling, keyed by the registered spelling.
Logging asks for it on EVERY record, and asking the filesystem each time
\(`file-directory-p' then `file-truename', which walks every path
component) was two-thirds of Emacs's CPU while workspaces were switched
\(profiled 2026-10-03).  A directory's canonical spelling does not change
while it exists, so it is resolved once.  Only an EXISTING directory is
remembered: one that does not exist yet is asked again, so it routes the
moment it appears.  A workspace that leaves the registry stops routing at
the registry lookup, before this is consulted.

THE SPELLING IS REMEMBERED, NOT THE EXISTENCE.  A remembered directory is
still `stat'ed on every lookup (one call, never the `file-truename' walk),
and one that has gone is forgotten.  A worktree a merge or a plain `rm'
removed while its tab still stands is otherwise routable forever: every
record of that workspace then tried to re-make its `.claude/emacs' link
under the vanished directory and signalled out of whatever handler logged
-- a roster push, a successor's link-up -- instead of landing centrally.")

(defvar zettel-workspace--log-dir-confirmed nil
  "Directories confirmed to exist while the record in progress is emitted.
nil outside `zettel-workspace--emit-log-record'.  Inside it, a list headed by
`:confirmed' whose tail is (DIR . CANONICAL) pairs.  One record asks
whether its workspace's directory exists twice -- once to route, once to
stamp or check its identity -- microseconds apart, and the second `stat'
was a quarter of a dropped workspace record's cost.  The confirmation lasts
for that one record only; the record's central-fallback re-check binds this
back to nil, so a directory that goes between routing and writing is still
found gone.")

(defun zettel-workspace--log-dir-truename (dir)
  "Return DIR's canonical spelling when it is an existing directory, else nil.
The spelling is resolved once per DIR (`zettel-workspace--log-dir-truenames');
its existence is confirmed on every call, and a directory that has gone
is forgotten.  Within one record, a confirmation is reused
\=(`zettel-workspace--log-dir-confirmed')."
  (or (cdr (assoc dir (cdr zettel-workspace--log-dir-confirmed)))
      (let* ((remembered (gethash dir zettel-workspace--log-dir-truenames))
             (canonical
              (if (and remembered (file-directory-p remembered))
                  remembered
                (when remembered
                  (remhash dir zettel-workspace--log-dir-truenames))
                (and (file-directory-p dir)
                     (puthash dir (directory-file-name (file-truename dir))
                              zettel-workspace--log-dir-truenames)))))
        (when (and canonical zettel-workspace--log-dir-confirmed)
          (setcdr zettel-workspace--log-dir-confirmed
                  (cons (cons dir canonical) (cdr zettel-workspace--log-dir-confirmed))))
        canonical)))

(defun zettel-workspace--ws-log-routable-p (ws)
  "Return non-nil when WS can be resolved to a durable workspace log sink.
This is the predicate form of `zettel-workspace--workspace-log-identity''s
precondition, and the two must agree: passing a WS that satisfies this
predicate must never make the identity resolver signal.  A test pins that
equivalence so the two cannot drift apart.

A nil WS is deliberately NOT routable.  nil is the logging ladder's explicit
global-sink value, not a workspace, and callers pass it directly rather than
asking this predicate about it.

This exists so a caller holding a name of UNKNOWN provenance — a persp-mode
perspective, a wire field, a workspace mid-teardown — can ask whether that
name owns a sink before handing it to the ladder.  It never suppresses the
invariant; it lets a caller avoid violating it.

A PSEUDO-PERSPECTIVE IS REFUSED BEFORE THE REGISTRY IS CONSULTED, and the
order is the whole point.  persp-mode's built-ins (\"none\",
`+workspaces-main') are not workspaces and own no directory of their own —
but nothing STOPS a stray `zettel-workspace--ws-put' from writing one into their
hash entry, and one did: on 2026-08-11 the live registry held
`main' -> .../marcos-pr-remediation/ and
`none' -> .../slack-cee-ceac-integration-shj/,
the trailing-slash shape of a captured `default-directory'.  Those entries
satisfied every clause below, so both built-ins were ROUTABLE, and every
record they carried was written into a real workspace's durable log and
stamped with that workspace's `workspace_dir' / `workspace_id'.  Measured:
60 of 60 `recovery-slo:' records in each of those two files named the
pseudo, and neither workspace had ever produced a record of its own.

Deciding the name CLASS first makes that unrepresentable: a built-in
perspective cannot own a sink no matter what got registered under its name,
so it can never shadow the workspace whose directory it borrowed.  The
record is classified as central and stamped with `pseudo_workspace', so it
cannot be confused with a workspace-owned record."
  (and ws
       (not (zettel-workspace--pseudo-workspace-name-p ws))
       (fboundp 'zettel-workspace--ws-get)
       (let ((dir (zettel-workspace--ws-get ws :project-dir)))
         (and (stringp dir)
              (zettel-workspace--log-dir-truename dir)
              (zettel-workspace--ws-dir-hash-cached ws)
              t))))

;; persp-mode and Doom own these; core.el only reads them, and only when the
;; owning package has bound them.
(defvar persp-nil-name)
(declare-function zettel-workspace--ws-main-name "workspace" ())

(defun zettel-workspace--pseudo-workspace-name-p (ws)
  "Return non-nil when WS names one of persp-mode's own built-in perspectives.
Those are `persp-nil-name' (\"none\", the perspective that is active outside
any perspective) and Doom's startup perspective (`+workspaces-main', read
through `zettel-workspace--ws-main-name').  Both are real, live perspectives
that
zettel never created and that intentionally own no `:project-dir', so a
record attributed to one is not an anomaly — it is simply a record about
something that is not a workspace.

The classification is grounded in the two variables persp-mode and Doom
publish for their own perspectives rather than in string literals, so it
tracks a renamed built-in instead of drifting from it.  Neither variable being
bound means the built-in does not exist in this session, and nothing can be
that perspective.

This is deliberately NOT \"any name without a registered directory\": a real
zettel workspace whose registration is missing is exactly the anomaly
`zettel-workspace--note-unroutable-log-workspace' exists to shout about, and it
must
keep shouting."
  (and (stringp ws)
       (let ((nil-name (and (boundp 'persp-nil-name) persp-nil-name))
             (main-name (and (fboundp 'zettel-workspace--ws-main-name)
                             (zettel-workspace--ws-main-name))))
         (or (and (stringp nil-name) (equal ws nil-name))
             (and (stringp main-name) (equal ws main-name))))))

(defvar zettel-workspace--log-canonicalizing-workspace nil
  "Non-nil while `zettel-workspace--log-canonical-workspace' is resolving a name.
The reverse lookup reads the workspace registry, and anything it touches
may itself log; the guard makes the resolution non-reentrant so one record
can never drive an unbounded chain of resolutions.")

(defun zettel-workspace--log-canonical-workspace (ws)
  "Return the registry key naming the same workspace as WS.

The registry (`zettel-workspace--workspaces') is keyed by workspace NAME, but a
log record can reach the ladder carrying that workspace's DIRECTORY
instead: a caller holding a worktree path — a daemon `cwd' field, a
`default-directory', a project root — is naming a real, live, registered
workspace under its other spelling.  Routing that record on the raw string
found it absent from the registry and warned that a LIVE workspace was
unroutable, while its records went to the global sink.

So the two spellings are reduced to the one the registry uses, here, at
the single point where attribution becomes a sink.  A path-shaped WS is
resolved through `zettel-workspace--path-canonical' — the same canonicalizer
every other workspace-key producer uses, so a symlinked worktree resolves
to the same entry — against each live workspace's `:project-dir'.

Anything else is returned unchanged: a name that is genuinely absent from
the registry is exactly the anomaly
`zettel-workspace--note-unroutable-log-workspace' exists to shout about, and it
must keep shouting."
  (if (or zettel-workspace--log-canonicalizing-workspace
          (not (stringp ws))
          (not (file-name-absolute-p ws))
          (not (boundp 'zettel-workspace--workspaces))
          (not (fboundp 'zettel-workspace--ws-get)))
      ws
    (let ((zettel-workspace--log-canonicalizing-workspace t))
      (or (let ((canon (ignore-errors (zettel-workspace--path-canonical ws)))
                (found nil))
            (when canon
              (maphash
               (lambda (name plist)
                 (unless found
                   (let ((dir (plist-get plist :project-dir)))
                     (when (and (stringp dir)
                                (equal canon
                                       (ignore-errors
                                         (zettel-workspace--path-canonical dir)))
                                (zettel-workspace--ws-log-routable-p name))
                       (setq found name)))))
               zettel-workspace--workspaces))
            found)
          ws))))

(defvar zettel-workspace--unroutable-log-workspaces (make-hash-table :test #'equal)
  "Workspace names already reported as unable to own a durable log sink.")

(defconst zettel-workspace--global-log-scope :zettel-workspace-global-log-scope
  "Explicit workspace argument for a record that is genuinely central.")

(defconst zettel-workspace--central-log-scope-tag :zettel-workspace-central
  "Tag introducing an explicitly reasoned central log scope.")

(defconst zettel-workspace--context-log-scope-tag :zettel-workspace-context
  "Tag introducing a reasoned context-derived log scope.")

(defun zettel-workspace--reasoned-log-scope-reason (scope tag)
  "Return SCOPE's nonempty reason when SCOPE is a well-formed TAG marker.
A reasoned marker is the quoted two-element list `(TAG REASON)'.  The reason
lives at the call site so source review and the static logging audit can tell
an intentional central record from omitted workspace attribution."
  (when (and (consp scope)
             (eq (car scope) tag)
             (consp (cdr scope))
             (null (cddr scope))
             (stringp (cadr scope))
             (not (string-empty-p (cadr scope))))
    (cadr scope)))

(defun zettel-workspace--central-log-scope-reason (scope)
  "Return SCOPE's reason when SCOPE explicitly requires the central sink."
  (zettel-workspace--reasoned-log-scope-reason
   scope zettel-workspace--central-log-scope-tag))

(defun zettel-workspace--context-log-scope-reason (scope)
  "Return SCOPE's reason when SCOPE derives workspace context when available.
The marker's reason explains why the same site is genuinely central when no
request edge, owning buffer, or current workspace supplies an identity."
  (zettel-workspace--reasoned-log-scope-reason
   scope zettel-workspace--context-log-scope-tag))

(defun zettel-workspace--capture-log-scope (scope)
  "Resolve SCOPE now and return a durable scope for an asynchronous callback.
The returned value is either the concrete workspace name or a reasoned central
marker.  Callers capture before registering callbacks so later process filters,
sentinels, and timers cannot inherit whichever buffer happens to be current
when Emacs eventually dispatches them.

This helper deliberately emits no record: it is part of the logging boundary,
and logging its own resolution would recurse through the same boundary."
  (let ((routing (zettel-workspace--resolve-log-workspace
                  scope "elisp.core.capture-log-scope")))
    (cond
     ((plist-get routing :workspace) (plist-get routing :workspace))
     ((plist-get routing :central)
      (list zettel-workspace--central-log-scope-tag (plist-get routing :central)))
     (t
      (error "zettel cannot capture log scope: offender=%S reason=%s"
             (plist-get routing :offender)
             (plist-get routing :reason))))))

(defvar zettel-workspace--log-context-workspace nil
  "Dynamically bound workspace for records emitted below an asynchronous edge.")

(defvar zettel-workspace--log-context-request-id nil
  "Dynamically bound request identifier for records below a request edge.")

(defvar zettel-workspace--log-request-sequence 0
  "Process-local sequence used to mint Emacs request correlation ids.")

(defun zettel-workspace--next-log-request-id ()
  "Return a fresh process-local request correlation id."
  (format "emacs-%d-%d-%d"
          (emacs-pid)
          (truncate (* 1000000 (float-time)))
          (cl-incf zettel-workspace--log-request-sequence)))

(defconst zettel-workspace--central-log-format-prefixes
  '(("Loading Zettel" . "module bootstrap precedes every workspace")
    ("{module}.el loaded" . "module loading is process-wide")
    ("FAILED to load" . "module loading is process-wide")
    ("early-git-string:" . "module version discovery is process-wide")
    ("version command:" . "the loaded module version is process-wide")
    ("version:" . "the loaded module version is process-wide")
    ("workspace-notes popup rule" . "module UI registration is process-wide")
    ("prevent-select: installed" . "module UI registration is process-wide")
    ("Loaded with" . "module loading is process-wide")
    ("Loaded Zettel" . "module loading is process-wide")
    ("  " . "indented module-load diagnostics are process-wide")
    ("cold-start:" . "module startup policy is process-wide")
    ("register-timer:" . "the timer registry is process-wide")
    ("cancel-all-timers:" . "module reload clears the process-wide timer registry")
    ("assert-heartbeat-armed:" . "the process-wide heartbeat owns all workspaces")
    ("cancel-timer-key:" . "the timer registry is process-wide")
    ("data-dir:" . "the process data directory is shared")
    ("workspace-prefix:" . "workspace naming policy is process-wide")
    ("async-command:" . "the generic async subprocess boundary has no workspace")
    ("capture-process-output:" . "the generic subprocess boundary has no workspace")
    ("kill-process-safely:" . "generic process cleanup has no workspace")
    ("deferred-quit:" . "generic control-flow diagnostics have no workspace")
    ("assert-main-thread:" . "generic thread guards have no workspace")
    ("print-git-branch:" . "branch display can run outside a workspace")
    ("restore-focus:" . "focus restoration spans perspectives")
    ("tabline-advice:" . "tab rendering spans every workspace")
    ("migrate-legacy-state:" . "state migration is process-wide")
    ("elisp.daemon." . "the resident daemon lifecycle spans workspaces")
    ("elisp.link." . "the primary daemon link spans workspaces")
    ("elisp.connect." . "an unscoped transport exchange is process-wide")
    ("elisp.commands.change-spec" . "macro expansion has no runtime workspace")
    ("elisp.commands.add-project" . "project registration precedes workspace creation")
    ("elisp.host." . "host registration and selection span workspace lifecycles")
    ("elisp.input.no-workspace" . "the record reports that no workspace exists")
    ("elisp.input.attach-outside-composer" . "the record reports a non-workspace buffer")
    ("elisp.notes.dir:" . "the notes directory is shared storage")
    ("elisp.notes.file: rejected" . "the record reports that no valid workspace was supplied")
    ("elisp.notes.open: rejected" . "the record reports that no current workspace exists")
    ("elisp.notes.popup-predicate" . "popup classification is process-wide")
    ("elisp.popup." . "the generic popup utility is path-scoped")
    ("elisp.status.tab-color: unknown" . "the shared status palette is not workspace-specific")
    ("elisp.verbs." . "workspace-management verbs can precede workspace creation")
    ("elisp.worktree." . "generic worktree utilities are path-scoped")
    ("elisp.rpc." . "an unscoped RPC exchange is process-wide")
    ("elisp.wire." . "an unscoped codec operation has no workspace")
    ("elisp.roster." . "the roster stream is a whole-process view")
    ("frontend-register:" . "frontend registration is process-wide")
    ("find-file-workspace:" . "file routing precedes workspace selection")
    ("interaction-record:" . "interaction capture spans workspaces")
    ("interaction-replay:" . "interaction replay spans workspaces")
    ("elisp.core." . "logging controls and routing are process-wide")
    ("read-sexp-file:" . "shared state-file IO has no workspace")
    ("read-sexp-file-if-exists:" . "shared state-file IO has no workspace")
    ("write-sexp-file:" . "shared state-file IO has no workspace")
    ("migrate-saved-state:" . "saved-state migration spans workspaces")
    ("history-load:" . "history loading precedes workspace restoration")
    ("history-file" . "history storage is process-wide")
    ("autosave:" . "the autosave scheduler spans every workspace")
    ("autosave-workspace-buffers:" . "the autosave sweep spans every workspace")
    ("WARN: autosave" . "the autosave sweep spans every workspace")
    ("state-load:" . "state loading precedes workspace restoration")
    ("state-save:" . "the saved workspace registry is process-wide")
    ("state-file" . "workspace registry storage is process-wide")
    ("after-persp-activated:" . "foreign perspective activation has no agent workspace")
    ("before-persp-deactivate:" . "perspective deactivation can precede workspace selection")
    ("on-window-change" . "frame-wide window reconciliation can run without an agent workspace")
    ("sync-panels" . "frame-wide orphan-panel reconciliation spans workspaces")
    ("frontend webview adopt-hook failed" . "the frontend hook resolves no safe workspace")
    ("instantiation-to-plist:" . "pure instantiation conversion has no workspace")
    ("elisp.services." . "service discovery and launch are process-wide")
    ("services-" . "service discovery and launch are process-wide")
    ("invalid launchctl verb " . "service control is process-wide")
    ("launchd service " . "service control is process-wide")
    ("shim service build completed " . "service build validation is process-wide")
    ("select-notification-backend:" . "notification backend selection is process-wide")
    ("select-notification-backend " . "notification backend selection is process-wide")
    ("prompt-summary: attach-all" . "the attach-all command spans workspaces")
    ("prompt-summary: kickoff skipped reason=no-workspace"
     . "the record reports that no workspace was supplied")
    ("elisp.webview-recovery." . "webview recovery spans workspaces")
    ("elisp.page-unload." . "a page-unload pass spans workspaces")
    ("ws-rewrite-source-back-refs:" . "source-reference migration spans workspaces")
    ("ws-put:" . "workspace registry validation can precede sink ownership")
    ("ws-persp-identity:" . "the record reports a non-workspace perspective")
    ("ws-registered-names:" . "workspace registry enumeration spans workspaces")
    ("ws-switch-project-display:" . "project display can precede activation")
    ("ws-tabline-names:" . "tab rendering spans every workspace")
    ("window--ensure-layout:" . "the record reports that no workspace exists")
    ("{label} error" . "module loader error reporting is process-wide"))
  "Reasoned allowlist of format prefixes that may use the central log sink.
Explicit or dynamically bound workspace scope always wins.  A nil-workspace
site not covered here must resolve through its buffer or current workspace;
otherwise the record is a routing invariant violation.")

(defun zettel-workspace--central-log-reason (fmt)
  "Return the reason FMT is genuinely central, or nil when it is workspace-owned."
  (when (stringp fmt)
    (cl-loop for (prefix . reason) in zettel-workspace--central-log-format-prefixes
             when (string-prefix-p prefix fmt)
             return reason)))

(defun zettel-workspace--with-log-context (workspace request-id function)
  "Call FUNCTION with WORKSPACE and REQUEST-ID available to nested log calls."
  (let ((zettel-workspace--log-context-workspace workspace)
        (zettel-workspace--log-context-request-id request-id))
    (funcall function)))

(defun zettel-workspace--note-unroutable-log-workspace (ws)
  "Display a user-visible warning that WS cannot own a durable log sink."
  (unless (gethash ws zettel-workspace--unroutable-log-workspaces)
    (puthash ws t zettel-workspace--unroutable-log-workspaces)
    (let ((dir (and (fboundp 'zettel-workspace--ws-get)
                    (zettel-workspace--ws-get ws :project-dir))))
      (display-warning
       'zettel-workspace
       (format "log routing failed for workspace %S (registered-dir=%s); the original record was not written"
               ws
               (cond ((not (stringp dir)) "unregistered")
                     ((file-directory-p dir) dir)
                     (t (format "%s [MISSING]" dir))))
       :error))))

(defvar zettel-workspace--departed-log-workspaces (make-hash-table :test #'equal)
  "Names of workspaces whose departure THIS EDITOR ordered.

A workspace does not leave all at once.  The editor asks for the finish,
the daemon removes the worktree and answers, and only then are the tab, the
streams, the buffers and finally the registry row taken down.  Records go on
being written for the whole of that window — a roster reconcile, a stream
cancellation, a panel switch — and each of them is attributed to a workspace
whose registered directory is ALREADY gone from disk.

Read from the registration alone, that is indistinguishable from a registry
row that outlived its worktree, and it was read that way: on 2026-09-13 the
delete in realtest 5 raised the `stale-registration' popup for
`workspace-d4841171eaf540f4' 49ms before its own tab teardown, and a link
teardown raised another for `scratch-repo' half an hour after that workspace
had left the roster.  Both popups named a workspace the user had already
forgotten, and neither named anything the user could act on.

So the ORDER IS REMEMBERED.  A directory that is missing BECAUSE the editor
asked for the workspace to go is an ordinary consequence of that order; a
directory that is missing with NO order behind it is the stale row worth
interrupting for.  The name is forgotten again the moment a workspace
registers a directory under it, so a recreated workspace starts from the
same clean slate as a fresh one.")

(defun zettel-workspace--log-note-workspace-departing (ws)
  "Remember that this editor ordered WS's departure.
Called where the departure is ORDERED and again where it is CARRIED OUT:
the destructive verb's answer can be preceded by records the daemon's own
worktree removal has already made unroutable."
  (when (stringp ws)
    (puthash ws t zettel-workspace--departed-log-workspaces)))

(defun zettel-workspace--log-forget-workspace-departure (ws)
  "Forget an order to depart that WS did not obey.
A REFUSED destructive verb leaves the workspace standing with its worktree
intact, so the order must not go on excusing a directory that later goes
missing on its own."
  (when (stringp ws)
    (remhash ws zettel-workspace--departed-log-workspaces)))

(defun zettel-workspace--log-note-workspace-registered (ws)
  "Forget WS's departure and its spent fallback claim: the name is live again.
A name is reusable, and a workspace registering a directory under one is a
new workspace whatever became of the last: it is owed the same single
announcement, and the same popup, as any other."
  (when (stringp ws)
    (remhash ws zettel-workspace--departed-log-workspaces)
    (remhash ws zettel-workspace--unroutable-log-workspaces)))

(defun zettel-workspace--log-workspace-departing-p (ws)
  "Return non-nil when this editor has ordered WS's departure."
  (and (stringp ws)
       (gethash ws zettel-workspace--departed-log-workspaces)
       t))

(declare-function zettel-workspace-roster-row-for-ws "zettel-workspace-roster" (ws))
(declare-function zettel-workspace-roster-row-status "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-finished-p "zettel-workspace-roster" (row))
(declare-function zettel-workspace-roster-row-merged-at "zettel-workspace-roster" (row))
(declare-function zettel-workspace-host--live-composer-arm "zettel-workspace-host" (ws))

(defun zettel-workspace--log-workspace-merge-departing-p (ws)
  "Return non-nil when the daemon has told this editor a merge is taking WS.
A merge that lands closes its workspace and removes its worktree, and it
may have been asked for anywhere -- this editor, the webapp's sidebar, an
agent's command file.  Its removal therefore reaches this editor as a
directory that is simply gone, ahead of the roster push that finishes the
row (measured 2026-10-06: worktree removed at .325, a record at .340 found
it gone, the finished row arrived at .383).  What the daemon HAS already
said by then is that the merge is under way: WS's roster row is `:merging'
or `:merged' from the merge's admission on, its host composer is
`:merging', and the finished row follows.  Any of those makes the missing
directory the merge's own work.  Read through roster.el and host.el only
when they are loaded; core.el is below both.

THE LANDING OUTLIVES THE STATUS ARM.  A workspace that finishes itself
stays open, its worktree already removed, until the deploy after its
landing closes it, and the session stand-down at the landing moves its
row\='s status on to `:dead' and `:inactive' within milliseconds.  The
row\='s when-column keeps the durable fact that its merge landed
\(`zettel-workspace-roster-row-merged-at'), so that counts too.  Regression,
2026-11-14: `filtered-workspace-recency-sort' landed at 11:49:28, its row
read `:inactive', and a page-unload record 40s later was announced as a
`stale-registration' WARN."
  (or (and (fboundp 'zettel-workspace-roster-row-for-ws)
           (let ((row (zettel-workspace-roster-row-for-ws ws)))
             (and row
                  (or (memq (zettel-workspace-roster-row-status row) '(:merging :merged))
                      (zettel-workspace-roster-row-finished-p row)
                      (and (fboundp 'zettel-workspace-roster-row-merged-at)
                           (zettel-workspace-roster-row-merged-at row)))
                  t)))
      (and (fboundp 'zettel-workspace-host--live-composer-arm)
           (eq (zettel-workspace-host--live-composer-arm ws) :merging))))

(defun zettel-workspace--log-workspace-detached-p (ws)
  "Return non-nil when WS's worktree is leaving, so its sink touches nothing in it.
WS is DETACHED once this editor ordered its departure
\(`zettel-workspace--log-workspace-departing-p') or the daemon reported a merge
taking it (`zettel-workspace--log-workspace-merge-departing-p').  A detached
workspace's records keep landing in its own target under
`zettel-workspace--emacs-log-target-directory', but its sink creates and
re-points nothing inside the worktree: re-making `.claude/emacs/emacs.log'
while `git worktree remove' deletes the tree put the link back into a
directory being emptied, and the removal failed with \"Directory not
empty\" on every landing (2026-10-25).  The daemon detaches its own sinks
the same way before it removes a worktree."
  (or (zettel-workspace--log-workspace-departing-p ws)
      (zettel-workspace--log-workspace-merge-departing-p ws)))

(defun zettel-workspace--central-log-fallback-class (ws)
  "Classify WHY WS's records fall back to the central sink.

FOUR DIFFERENT FACTS ARRIVE HERE, and conflating them is what put a popup in
front of the user for a condition that is not a defect:

  - `no-durable-home' — WS names no registered directory at all, or names a
    directory that still EXISTS but cannot host a sink of its own (a scratch
    or temporary path, a workspace still inside its registration window).
    Nothing is broken.  The workspace simply has nowhere of its own to write,
    its records are written centrally carrying its name, and the user has
    nothing to do about it.  ORDINARY.

  - `ordered-departure' — the editor ASKED for WS to go, and the directory
    went.  The trailing records of a departure the user themselves ordered
    are the ordinary sound of that departure finishing; see
    `zettel-workspace--departed-log-workspaces'.  ORDINARY.

  - `merge-departure' — a merge the daemon reported as under way for WS
    (`zettel-workspace--log-workspace-merge-departing-p') removed its worktree.
    The merge is a departure the user asked for, from wherever they asked.
    ORDINARY.

  - `stale-registration' — WS IS registered, the directory it is registered
    AT IS GONE, and NOTHING ASKED FOR IT TO GO.  That is a registry row that
    outlived its worktree: a real inconsistency in durable state, which
    writing centrally hides rather than repairs.  It is the one case worth
    interrupting for.

The departure is checked FIRST, because it explains the missing directory
that would otherwise read as the anomaly.  All three are facts about WS
rather than about whichever record happened to meet it."
  (let ((dir (and (fboundp 'zettel-workspace--ws-get)
                  (zettel-workspace--ws-get ws :project-dir))))
    (cond
     ((zettel-workspace--log-workspace-departing-p ws) 'ordered-departure)
     ((zettel-workspace--log-workspace-merge-departing-p ws) 'merge-departure)
     ((and (stringp dir) (not (file-directory-p dir))) 'stale-registration)
     (t 'no-durable-home))))

(declare-function zettel-workspace-stale-sink-confirm "stale-sink" (ws dir))

(defun zettel-workspace--claim-central-log-fallback (ws)
  "Claim the ONE announcement that WS's records go to the central sink.

Returns WS's `zettel-workspace--central-log-fallback-class' exactly once per WS
and
nil thereafter.  The condition belongs to the WORKSPACE rather than to the
record that met it: announcing it per record is what turned a single tab
render into a screenful of identical lines.

THE USER-VISIBLE WARNING IS RAISED ONLY FOR A `stale-registration' THE
DAEMON CONFIRMS.  A workspace that simply owns no durable sink, and a
workspace whose departure the editor itself ordered, are ORDINARY conditions
and get no popup at all — each is recorded, once, and that is the whole of
it.  A REGISTERED directory that is MISSING with nothing in Emacs having
asked for it to go is usually the daemon's own landing or close removing the
worktree before its roster push said so, so the daemon is asked
(`zettel-workspace-stale-sink-confirm'), and it warns, with the popup, only when
the daemon answers that the workspace is still open (owner ruling,
2026-11-16).

The record itself is built and written by `zettel-workspace--emit-log-record',
the
one builder and writer of records, which is also the only place that can do
so without re-entering the ladder it runs inside."
  (unless (gethash ws zettel-workspace--unroutable-log-workspaces)
    (puthash ws t zettel-workspace--unroutable-log-workspaces)
    (let ((class (zettel-workspace--central-log-fallback-class ws)))
      (when (eq class 'stale-registration)
        (zettel-workspace-stale-sink-confirm ws (zettel-workspace--ws-get ws :project-dir)))
      class)))

(defvar zettel-workspace--log-preregistration-workspace nil
  "Name of the workspace currently inside its own registration window.

A workspace is CREATED before it is REGISTERED, and the code doing the
creating legitimately logs throughout: the announcement arriving, the
payload validating, the conflict checks that must all pass BEFORE the
single `puthash' that commits the bookkeeping.  Every one of those
records is correctly attributed to a workspace that does not own a sink
yet, so every one of them reached
`zettel-workspace--note-unroutable-log-workspace' and made a normal creation
warn about its own normal prologue.

Registering earlier is not the fix here — unlike
`zettel-workspace--establish-workspace', which genuinely did register too late
and now registers first, the creation path's `puthash' IS the commit
point, and moving it ahead of the conflict checks would publish a
half-materialized workspace to every observer.

So the window is DECLARED instead, by the one function that knows it is open,
and only for the one name it is opening.  Panel ownership uses this marker to
distinguish a workspace being created from a foreign perspective.  Logging is
deliberately stricter: a record emitted before registration has no durable
workspace sink and aborts rather than being rerouted.")

(defun zettel-workspace--preregistration-log-workspace-p (ws)
  "Return non-nil when WS is the workspace whose registration window is open."
  (and (stringp ws)
       (stringp zettel-workspace--log-preregistration-workspace)
       (equal ws zettel-workspace--log-preregistration-workspace)))

(defun zettel-workspace--log-sink-workspace (ws)
  "Return the registered sink workspace for explicit WS.
Nil and `zettel-workspace--global-log-scope' name the central sink.  A pseudo
perspective is central by definition.  Every other unroutable non-nil value is
an invariant violation and signals; it is never rewritten to the central sink."
  (cond
   ((or (null ws) (eq ws zettel-workspace--global-log-scope)) nil)
   ((zettel-workspace--ws-log-routable-p ws) ws)
   ;; WS may be the registry's other spelling of a live workspace — its
   ;; worktree path rather than its name.  Reduce both spellings to the
   ;; registry's key here, before the absence is treated as an anomaly, so a
   ;; registered workspace is never unroutable under its alternate spelling.
   ((let ((canonical (zettel-workspace--log-canonical-workspace ws)))
      (and (not (equal canonical ws))
           (zettel-workspace--ws-log-routable-p canonical)
           canonical)))
   ((zettel-workspace--pseudo-workspace-name-p ws) nil)
   (t
    (error "zettel log routing invariant violated: workspace %S has no durable sink" ws))))

(defun zettel-workspace--log-scope-candidate (ws fmt)
  "Return the scope WS names for FMT before any sink is resolved.
The answer is `zettel-workspace--global-log-scope' for a central record, a
workspace name, or nil when nothing attributes the record at all.  Explicit
scope wins, followed by the dynamically bound request edge, the current
buffer's owner, the current workspace, and finally an explicit reasoned
context marker or the legacy reasoned central registry.

This is the ONE ordering both `zettel-workspace--resolve-log-workspace' and the
dropped-record fast path of `zettel-workspace--emit-log-record' read, so the
fast
path can never call a record central that routing would have attributed."
  (let ((context-central-reason (zettel-workspace--context-log-scope-reason ws)))
    (cond
     ((zettel-workspace--central-log-scope-reason ws) zettel-workspace--global-log-scope)
     ((eq ws zettel-workspace--global-log-scope) zettel-workspace--global-log-scope)
     ((and ws (not context-central-reason)) ws)
     (zettel-workspace--log-context-workspace zettel-workspace--log-context-workspace)
     ((zettel-workspace--buffer-owner (current-buffer)))
     ((and (fboundp 'zettel-workspace--ws-current-log-name)
           (zettel-workspace--ws-current-log-name)))
     (context-central-reason zettel-workspace--global-log-scope)
     ((zettel-workspace--central-log-reason fmt) zettel-workspace--global-log-scope)
     (t nil))))

(defun zettel-workspace--resolve-log-workspace (ws fmt)
  "Resolve WS for FMT to a sink workspace, central nil, or a routing error.
The return value is `(:workspace NAME)', `(:central REASON)', or a plist with
`:routing-error', `:offender', and `:reason'.  The scope is chosen by
`zettel-workspace--log-scope-candidate'."
  (let* ((explicit-central-reason
          (zettel-workspace--central-log-scope-reason ws))
         (context-central-reason
          (zettel-workspace--context-log-scope-reason ws))
         (candidate (zettel-workspace--log-scope-candidate ws fmt)))
    (cond
     ((eq candidate zettel-workspace--global-log-scope)
      (list :central (or explicit-central-reason
                         context-central-reason
                         (zettel-workspace--central-log-reason fmt)
                         "explicit central request context")))
     ((null candidate)
      (list :routing-error t :offender nil
            :reason "no explicit, request, buffer, or current-workspace scope"))
     ((zettel-workspace--pseudo-workspace-name-p candidate)
      (list :central "perspective is not an zettel workspace" :pseudo candidate))
     (t
      (condition-case err
          (list :workspace (zettel-workspace--log-sink-workspace candidate))
        ;; A NAMED WORKSPACE THAT OWNS NO SINK IS NOT A ROUTING FAILURE.
        ;; Resolving a workspace's sink is a TOTAL function: a workspace whose
        ;; own directory cannot host one — a scratch or temporary path, a
        ;; worktree that has been deleted, a directory that does not exist yet
        ;; — resolves to the CENTRAL sink with the workspace preserved on the
        ;; record as `unroutable_workspace'.  The condition is announced ONCE
        ;; per workspace; announcing it per RECORD is what turned one tab
        ;; render of one such workspace into 22 ERROR lines.
        ;;
        ;; A routing failure with NO offender is a different fact and keeps
        ;; its ERROR: nothing named the workspace at all, which is missing
        ;; attribution at the call site rather than an unavailable directory.
        (error (list :central "the workspace owns no durable log sink"
                     :unroutable candidate
                     :reason (error-message-string err))))))))

(defun zettel-workspace--workspace-log-identity (ws)
  "Return WS's registered canonical directory and stable workspace identity.
The logging boundary deliberately refuses to derive either value from ambient
state because a non-nil WS must identify one specific workspace sink.

Callers that cannot guarantee WS names a registered workspace must screen it
through `zettel-workspace--ws-log-routable-p' first and pass nil when it does
not."
  (let* ((dir (and (fboundp 'zettel-workspace--ws-get)
                   (zettel-workspace--ws-get ws :project-dir)))
         (canonical (and (stringp dir) (zettel-workspace--log-dir-truename dir))))
    (unless canonical
      (error "zettel log routing invariant violated: workspace %S has no registered project directory" ws))
    (list :project-dir canonical
          ;; The directory hash is what this runtime can always derive, so it
          ;; is what the sink is keyed and named by.  `:workspace-id' is the
          ;; daemon's, so it is nil until the roster push carries it here.
          :workspace-dir-hash (or (zettel-workspace--ws-dir-hash-cached ws)
                                  (error "zettel log routing invariant violated: workspace %S has no workspace directory hash" ws))
          :workspace-id (zettel-workspace--ws-daemon-log-id ws))))

(defun zettel-workspace--workspace-log-session-ids (ws)
  "Return WS's known session identifiers as a validated alist.
Each entry is (FIELD . VALUE) for a nonempty string VALUE; an unknown
identifier is omitted and any other value signals the identity invariant.
`zettel_session_id' is the daemon session echo token and
`claude_session_id' is the vendor conversation uuid."
  (let (fields)
    (dolist (field-value
             `(("zettel_session_id" . ,(zettel-workspace--ws-observed-zettel-session-id ws))
               ("claude_session_id" . ,(zettel-workspace--ws-observed-claude-session-id ws))))
      (let ((field (car field-value))
            (value (cdr field-value)))
        (cond
         ((null value))
         ((and (stringp value) (not (string-empty-p value)))
          (push (cons field value) fields))
         (t
          (error "zettel log routing invariant violated: workspace %S has invalid %s: %S"
                 ws field value)))))
    (nreverse fields)))

(defun zettel-workspace--log-context-request-id-checked ()
  "Return the bound request id, nil when none, signalling on an invalid one."
  (when zettel-workspace--log-context-request-id
    (unless (and (stringp zettel-workspace--log-context-request-id)
                 (not (string-empty-p zettel-workspace--log-context-request-id)))
      (error "zettel log identity invariant violated: invalid request_id=%S"
             zettel-workspace--log-context-request-id))
    zettel-workspace--log-context-request-id))

(defun zettel-workspace--log-check-identity (ws)
  "Signal exactly as `zettel-workspace--log-record' would for WS, building nothing.
A record that will be neither persisted nor shown is not built, but the
identity invariants its builder enforces still hold for it: a workspace
without a registered directory or directory hash, an invalid session id and
an invalid bound request id signal here just as they do while building."
  (when ws
    (zettel-workspace--workspace-log-identity ws)
    (zettel-workspace--workspace-log-session-ids ws))
  (zettel-workspace--log-context-request-id-checked))

(defun zettel-workspace--log-add-workspace-identity (record ws)
  "Add WS identity and its known session identifiers to JSON RECORD.
A nil WS adds nothing.  The session identifiers come from
`zettel-workspace--workspace-log-session-ids'."
  (when ws
    (let ((identity (zettel-workspace--workspace-log-identity ws))
          (context (gethash "context" record)))
      (puthash "workspace_dir" (plist-get identity :project-dir) record)
      ;; The daemon mints `workspace_id' and the roster push delivers it.  A
      ;; record written before that push OMITS the field rather than stamping
      ;; the directory hash in its place: a harvest groups by `workspace_id',
      ;; and a path-derived stand-in would split one workspace into two groups
      ;; and put the Emacs half in neither runtime's.  Absent, the record
      ;; still routes by `workspace_dir'.
      (when-let ((id (plist-get identity :workspace-id)))
        (puthash "workspace_id" id record))
      (when (hash-table-p context)
        (puthash "workspace_dir_hash" (plist-get identity :workspace-dir-hash)
                 context))
      (pcase-dolist (`(,field . ,value) (zettel-workspace--workspace-log-session-ids ws))
        (puthash field value record))))
  record)

(defun zettel-workspace--log-site-message (site values &optional tag)
  "Return SITE's message rendered from VALUES, headed by TAG when non-nil.
A SITE that is not a site is a caller bug (a hand-made `apply' of an
emitter): a backtrace is captured to *zettel-workspace-log-bug* the first time,
and the message says what was passed rather than signalling out of a log
call."
  (if (zettel-workspace-log-site-p site)
      (concat tag (zettel-workspace-log-site-render site values))
    (zettel-workspace--log-format-capture-bug site)
    (format "[BUG non-site=%S values=%S]" site values)))

(defun zettel-workspace--log-site-template-of (site)
  "Return SITE's template, or its printed form when SITE is not a site."
  (if (zettel-workspace-log-site-p site)
      (zettel-workspace-log-site-template site)
    (format "%S" site)))

(defun zettel-workspace--log-check-values (site values)
  "Signal when VALUES are not one per SITE's names, as rendering would.
The log macros match names to placeholders at expansion, so only a
hand-made `apply' of an emitter can pass the wrong count; a dropped record
is never rendered, so this keeps the check on every call at any level."
  (when (and (zettel-workspace-log-site-p site)
             (/= (length values) (length (zettel-workspace-log-site-names site))))
    (error "zettel log site %s (%S) takes %d value(s), got %d"
           (zettel-workspace-log-site-key-of site) (zettel-workspace-log-site-template site)
           (length (zettel-workspace-log-site-names site)) (length values)))
  nil)

(defun zettel-workspace--log-record (ws level verbosity site values
                                  &optional pseudo-ws tag unroutable-ws)
  "Serialize WS / LEVEL / VERBOSITY / SITE / VALUES as one JSONL record.
SITE is the log call's site (log-site.el) and VALUES its named values, in
SITE's name order.  The record's `message' is SITE's template rendered from
VALUES, headed by TAG (the severity display tag `WARNING: ' / `ERROR: ', or
nil), `site' and `template' name the call, and `context' holds each named
value under its name, as rendered -- so the text and the fields cannot
disagree.  `operation' is the site's own, untouched by TAG.

PSEUDO-WS, when non-nil, is the persp-mode pseudo-perspective the caller
attributed this record to (see `zettel-workspace--pseudo-workspace-name-p'). 
Such a
name owns no durable sink, so WS is nil and the record lands globally; the name
is preserved on the record as `pseudo_workspace' so the line still says which
perspective it is about.

UNROUTABLE-WS, when non-nil, is the workspace the caller attributed this
record to which is NOT a registered sink and not a pseudo perspective — an
invariant violation the routing-error record beside this one reports.  The
record still lands globally rather than being dropped, and the name is
preserved as `unroutable_workspace' for the same reason `pseudo_workspace'
is: the line must still say which workspace it is about."
  (let* ((site-p (zettel-workspace-log-site-p site))
         (message (zettel-workspace--log-site-message site values tag))
         (context (apply #'zettel-workspace--json-object
                         (and site-p (zettel-workspace-log-site-context-pairs site values))))
         (record (zettel-workspace--json-object
                  (cons "timestamp" (zettel-workspace--log-rfc3339-timestamp))
                  (cons "runtime" "emacs")
                  (cons "pid" (emacs-pid))
                  (cons "level" level)
                  (cons "verbosity" verbosity)
                  (cons "operation" (if site-p
                                        (zettel-workspace-log-site-record-operation site values)
                                      "zettel.log"))
                  (cons "message" message)
                  (cons "site" (if site-p (zettel-workspace-log-site-key-of site) ""))
                  (cons "template" (zettel-workspace--log-site-template-of site))
                  (cons "context" context))))
    (zettel-workspace--log-add-workspace-identity record ws)
    (when-let ((request-id (zettel-workspace--log-context-request-id-checked)))
      (puthash "request_id" request-id record))
    (when pseudo-ws
      (puthash "pseudo_workspace" pseudo-ws record))
    (when unroutable-ws
      (puthash "unroutable_workspace" unroutable-ws record))
    (zettel-workspace--log-record-bounded record)))

;; A RECORD IS BOUNDED AT ITS WRITER.  One error recorded a whole undecodable
;; roster push, 1.4MB (2026-10-30), and the log reader once dropped a whole
;; generation over a record past its 16MB line cap (todo 2026-11-10).  No
;; record needs that: the largest healthy one measured on 2026-11-16 was
;; 11.7KB in the central log, so the bound is a little over five times it.  A
;; record past the bound is written cut, at ERROR, naming its full size, so
;; the caller that wrote it is found and fixed rather than silently clipped.
(defcustom zettel-workspace-log-record-max-bytes (* 64 1024)
  "Maximum bytes of one serialized Emacs log record.
A record past it is written with its message and named values cut, raised to
ERROR, and its full size recorded as `context.oversize_bytes'."
  :type 'integer
  :group 'zettel-workspace)

(defconst zettel-workspace--log-oversize-excerpt-chars 2048
  "Characters of an oversized record's message and of each named value kept.")

(defun zettel-workspace--log-excerpt (text &optional chars)
  "Answer TEXT cut to CHARS characters, marked with how many were left out.
CHARS defaults to `zettel-workspace--log-oversize-excerpt-chars'.  Every place a
record carries an excerpt of something too long to record whole cuts it here,
so one marker says the same thing wherever it is read."
  (let ((chars (or chars zettel-workspace--log-oversize-excerpt-chars)))
    (if (<= (length text) chars)
        text
      (format "%s [%d more characters not logged]" (substring text 0 chars) (- (length text) chars)))))

(defun zettel-workspace--log-record-bounded (record)
  "Serialize RECORD, cutting it when it passes
`zettel-workspace-log-record-max-bytes'.
A record within the bound is serialized as is.  One past it has its message
and each named value in its context cut (`zettel-workspace--log-excerpt'), its
level raised to \"error\", and `oversize_bytes' set in its context to the
full size.  A cut record still past the bound is an invariant breach and
signals."
  (let* ((line (json-serialize record))
         (bytes (string-bytes line)))
    (if (<= bytes zettel-workspace-log-record-max-bytes)
        line
      (let ((context (gethash "context" record)))
        (puthash "level" "error" record)
        (puthash "message" (zettel-workspace--log-excerpt (gethash "message" record)) record)
        (maphash (lambda (name value)
                   (when (stringp value)
                     (puthash name (zettel-workspace--log-excerpt value) context)))
                 context)
        (puthash "oversize_bytes" bytes context)
        (let ((cut (json-serialize record)))
          (when (> (string-bytes cut) zettel-workspace-log-record-max-bytes)
            (error "zettel log record still %d bytes after cutting its message and values (operation %s)"
                   (string-bytes cut) (gethash "operation" record)))
          cut)))))

(defun zettel-workspace--workspace-emacs-log-path (project-dir)
  "Return the canonical `emacs.log' symlink path below PROJECT-DIR."
  (expand-file-name ".claude/emacs/emacs.log" project-dir))

(defun zettel-workspace--ensure-real-log-directory (path)
  "Ensure PATH is a real directory without following a hostile symlink."
  ;; A trailing slash makes Emacs resolve a symlink before `file-symlink-p'
  ;; sees it, so normalize before every safety check.
  (let ((component (directory-file-name path)))
    (when (file-symlink-p component)
      (error "zettel log routing invariant violated: directory component is a symlink: %s" component))
    (cond
     ((file-exists-p component)
      (unless (file-directory-p component)
        (error "zettel log routing invariant violated: directory component is not a directory: %s" component)))
     (t
      (make-directory component)))
    ;; Recheck after creation because the path is workspace-controlled.
    (when (or (file-symlink-p component) (not (file-directory-p component)))
      (error "zettel log routing invariant violated: unsafe directory component: %s" component))
    component))

(defun zettel-workspace--install-workspace-log-link (canonical target)
  "Atomically point CANONICAL at TARGET, replacing whatever link is there.
CANONICAL's directory is proven real before anything is created, so a
hostile parent leaves no artifact behind.  Reserving a temporary name
first gives a collision-proof link name; removing that reservation
immediately before a non-overwriting `make-symbolic-link' makes an
interloper cause failure rather than silent reuse, and `rename-file'
makes the canonical-link replacement atomic.

Never logs: this runs inside the file sink (see
`zettel-workspace--do-log-to-file'), so the logging ladder would re-enter it."
  (let ((canonical-dir (file-name-directory canonical))
        (link-tmp nil))
    (zettel-workspace--ensure-real-log-directory canonical-dir)
    (when (file-directory-p canonical)
      (error "zettel log routing invariant violated: canonical log path is a directory: %s" canonical))
    (unwind-protect
        (progn
          (setq link-tmp (make-temp-file
                          (expand-file-name ".emacs.log-link-" canonical-dir)))
          (delete-file link-tmp)
          (make-symbolic-link target link-tmp)
          (rename-file link-tmp canonical t)
          (setq link-tmp nil)
          target)
      (when (and link-tmp
                 (or (file-exists-p link-tmp) (file-symlink-p link-tmp)))
        (delete-file link-tmp)))))

(defun zettel-workspace--workspace-log-link-current-p (canonical target)
  "Return non-nil when CANONICAL is a symlink naming TARGET."
  (equal (file-symlink-p canonical) target))

(defun zettel-workspace--emacs-log-target-directory ()
  "Return zettel's own durable directory for Emacs log targets.
`~/.claude-emacs/logs/' — a STABLE directory, the same one the daemon keeps
its targets in, never the OS temporary root.  A durable log a person is
asked to read must not live where the operating system may sweep it, must
not move with a per-launcher TMPDIR, and must not accumulate one orphan per
Emacs instance in a directory nothing owns.  Creates nothing."
  (file-name-as-directory (zettel-workspace--global-state-file "logs")))

(defun zettel-workspace--emacs-log-owned-target-p (path)
  "Return non-nil when PATH is a target THIS MODULE could have minted.
Two shapes qualify: a file directly inside
`zettel-workspace--emacs-log-target-directory', which is where targets are
minted
now, and a file whose basename carries
`zettel-workspace--emacs-log-target-prefix', which is what every target minted
into the OS temporary root before this change looks like.  The second shape
is why MIGRATION IS BY REUSE: nothing is renamed or copied, the old target
keeps being appended to for as long as a canonical link names it, and only
a genuinely new target gets the durable-directory name."
  (and (stringp path)
       (file-name-absolute-p path)
       (or (equal (directory-file-name (file-name-directory path))
                  (directory-file-name (zettel-workspace--emacs-log-target-directory)))
           (string-prefix-p zettel-workspace--emacs-log-target-prefix
                            (file-name-nondirectory path)))))

(defun zettel-workspace--emacs-log-standing-target (canonical)
  "Return the target CANONICAL already names and may be appended to, else nil.
A NEW EMACS INSTANCE JOINS THE FILE THE LAST ONE WROTE.  Minting a fresh
target per instance and retargeting the link cost realtest 1 its whole
verdict on 2026-09-11: the harvest had resolved the link before the instance
under test started, so every record proving the tabs were drawn went to a
file no reader was looking at, and 22,112 orphaned targets had piled up in
the temporary root behind the same behaviour.

The three things that make a target ours are all checked.  CANONICAL must be
a SYMLINK — a regular file or foreign symlink the workspace put there is
displaced, never written to — it must name a regular file this module could
have minted (`zettel-workspace--emacs-log-owned-target-p'), and that file must
be
under the cap, because a target at the cap is a generation to roll rather
than one to join.  Anything else answers nil, which is the caller's signal
to mint.

Never logs: this runs inside the file sink."
  (let ((dest (file-symlink-p canonical)))
    (and (stringp dest)
         (zettel-workspace--emacs-log-owned-target-p dest)
         (file-regular-p dest)
         (not (file-symlink-p dest))
         (< (or (file-attribute-size (file-attributes dest)) 0)
            zettel-workspace-log-size-cap-bytes)
         dest)))

(defun zettel-workspace--emacs-log-mint-target (identity)
  "Create and return a fresh durable log target for IDENTITY.
THE NAME CARRIES THE DAEMON-MINTED 16-hex `workspace_id' when the roster
push has delivered it, the same identity every runtime's records carry and
the same naming the daemon's own targets use.  Before that push the
directory hash names the target instead: the workspace still needs a sink,
and the hash is the only identity this runtime can always derive.

Never logs: this runs inside the file sink."
  (let* ((dir (zettel-workspace--emacs-log-target-directory))
         (id (or (plist-get identity :workspace-id)
                 (plist-get identity :workspace-dir-hash))))
    (unless (and (stringp id) (not (string-empty-p id)))
      (error "zettel log routing invariant violated: no identity to name a log target: %S"
             identity))
    (make-directory dir t)
    (zettel-workspace--ensure-real-log-directory dir)
    (let ((target (make-temp-file
                   (expand-file-name (format "zettel-%s-emacs-" id) dir)
                   nil ".log")))
      target)))

(defvar zettel-workspace--pending-sink-opened nil
  "Sink-open decisions awaiting their INFO record.
The decision is made inside the file sink, where the logging ladder cannot
be re-entered, so the record is emitted from an idle timer once the target
is installed and logging about it no longer recurses.")

(defun zettel-workspace--flush-sink-opened-records ()
  "Emit the INFO record for every pending sink-open decision.
Mirrors the daemon's `daemon.dlog.sink_opened' shape: which target was
opened and whether it was the workspace's STANDING target or one this
instance MINTED.  A reader that meets an old temporary-root target beside a
newer durable one can tell from the log which is which."
  (let ((pending (prog1 zettel-workspace--pending-sink-opened
                   (setq zettel-workspace--pending-sink-opened nil))))
    (dolist (entry (nreverse pending))
      (let ((ws (plist-get entry :ws)))
        ;; The sink was installed for this workspace a moment ago, so it is
        ;; routable; one that ended in between (a short-lived workspace, such
        ;; as a question intake, can end inside the idle timer's latency)
        ;; still gets its decision recorded, centrally and at INFO, naming the
        ;; workspace: a workspace ending is no fault.
        (if (zettel-workspace--ws-log-routable-p ws)
            (zettel-workspace--info
             ws
             "elisp.core.sink-opened: sink={sink} target={target} target_origin={target_origin} id_scheme={id_scheme}"
             :sink "emacs.log"
             :target (plist-get entry :target)
             :target_origin (plist-get entry :origin)
             :id_scheme (plist-get entry :id-scheme))
          (zettel-workspace--info
           '(:zettel-workspace-central "the sink-open decision outlived its workspace, which ended before it was recorded")
           "elisp.core.sink-opened-after-workspace-ended: workspace={workspace} sink={sink} target={target} target_origin={target_origin} id_scheme={id_scheme}"
           :workspace (prin1-to-string ws) :sink "emacs.log"
           :target (plist-get entry :target)
           :target_origin (plist-get entry :origin)
           :id_scheme (plist-get entry :id-scheme)))))))

(defun zettel-workspace--note-sink-opened (ws target origin identity)
  "Queue the INFO record for WS's sink open of TARGET with ORIGIN.
Never logs directly: the caller is the file sink."
  (push (list :ws ws :target target :origin origin
              :id-scheme (if (plist-get identity :workspace-id)
                             "daemon_minted_workspace_id"
                           "workspace_dir_hash"))
        zettel-workspace--pending-sink-opened)
  (run-with-idle-timer 0 nil #'zettel-workspace--flush-sink-opened-records))

(defun zettel-workspace--workspace-emacs-log-target (ws)
  "Return WS's runtime-owned external target and atomically install its link.
WS must have a registered project directory.  Workspace-controlled paths are
never opened for writing: the durable target lives in
`zettel-workspace--emacs-log-target-directory' and the workspace path is only an
atomic symlink.

On the first open of this runtime the workspace's STANDING target is joined
when the canonical link names one
(`zettel-workspace--emacs-log-standing-target');
a new target is minted only when there is none, it is not ours, or it is at
the cap.

The registry is keyed by WS's IDENTITY rather than by WS, so every name
that resolves to one directory shares that directory's single target and
its single canonical link — see `zettel-workspace--workspace-log-targets' for
the day of invisible records that keying by name cost."
  (let* ((identity (zettel-workspace--workspace-log-identity ws))
         (key (zettel-workspace--workspace-log-target-key identity))
         (cached (gethash key zettel-workspace--workspace-log-targets))
         (reopened nil))
    ;; AN OWNED TARGET IS A FILE AN EXTERNAL ACTOR CAN DELETE (the daemon's
    ;; storage sweep did on 2026-11-29), so its disappearance is an expected
    ;; condition, not an invariant: raising here failed every RPC push that
    ;; logged.  The registry entry is dropped and the target is opened again
    ;; below; the sink-opened record (origin `reopened_after_target_removed')
    ;; says so once, through the canonical helper.
    (when (and cached (not (file-regular-p (plist-get cached :target))))
      (remhash key zettel-workspace--workspace-log-targets)
      (setq cached nil
            reopened t))
    (if cached
        (let ((target (plist-get cached :target)))
          (unless (and (equal (plist-get cached :project-dir) (plist-get identity :project-dir))
                       (equal (plist-get cached :workspace-dir-hash)
                              (plist-get identity :workspace-dir-hash)))
            (error "zettel log routing invariant violated: workspace %S retained a target after identity rebinding" ws))
          ;; THE LINK IS PART OF THE OWNERSHIP, not a one-time side effect of
          ;; minting the target.  Everything that reads a workspace's records
          ;; -- an operator, the log reader, the integration harness -- reaches
          ;; them ONLY through the canonical path, so a link that stops naming
          ;; the owned target makes every record written afterwards invisible
          ;; while the sink reports success.  Anything can unseat it: another
          ;; Emacs runtime registering the same directory, a `.claude' tree
          ;; restored from a backup, a stray `rm'.  Re-establishing it on the
          ;; reuse path is what makes "written" and "findable" the same fact.
          (unless (or (zettel-workspace--log-workspace-detached-p ws)
                      (zettel-workspace--workspace-log-link-current-p
                       (zettel-workspace--workspace-emacs-log-path
                        (plist-get identity :project-dir))
                       target))
            (zettel-workspace--install-workspace-log-link
             (zettel-workspace--workspace-emacs-log-path (plist-get identity :project-dir))
             target))
          target)
      (let* ((project-dir (plist-get identity :project-dir))
             (canonical (zettel-workspace--workspace-emacs-log-path project-dir)))
        (if (zettel-workspace--log-workspace-detached-p ws)
            ;; A DETACHED WORKSPACE'S FIRST RECORD opens a sink that writes only
            ;; under the state root: the standing target the link already names
            ;; is joined (reading the link creates nothing), else a target is
            ;; minted with no link (`zettel-workspace--log-workspace-detached-p').
            (let ((target (or (zettel-workspace--emacs-log-standing-target canonical)
                              (zettel-workspace--emacs-log-mint-target identity))))
              (puthash key (append (list :target target) identity)
                       zettel-workspace--workspace-log-targets)
              (zettel-workspace--note-sink-opened
               ws target (if reopened "reopened_after_target_removed" "detached_workspace")
               identity)
              target)
          ;; The workspace path stays untrusted across runtimes: the standing
          ;; target is joined ONLY when the canonical path is a symlink naming a
          ;; regular file this module could have minted and under the cap, so a
          ;; regular file or foreign symlink a workspace plants there is still
          ;; displaced rather than written into.
          (zettel-workspace--ensure-real-log-directory (expand-file-name ".claude" project-dir))
          (zettel-workspace--ensure-real-log-directory (file-name-directory canonical))
          (when (file-directory-p canonical)
            (error "zettel log routing invariant violated: canonical log path is a directory: %s" canonical))
          ;; Target creation happens only after both workspace-controlled
          ;; directory components are proven real, so a hostile parent leaves no
          ;; runtime-owned temporary artifact behind.
          (let ((standing (zettel-workspace--emacs-log-standing-target canonical)))
            (if standing
                ;; THE STANDING TARGET IS JOINED, NOT DISPLACED: the link keeps
                ;; naming the file the previous instance wrote, so one file spans
                ;; instances, a reader that resolved the link before this
                ;; instance started still reads this instance's records, and a
                ;; bounce loop cannot evict history by restarting.
                (progn
                  (puthash key (append (list :target standing) identity)
                           zettel-workspace--workspace-log-targets)
                  (zettel-workspace--note-sink-opened ws standing "standing_canonical_link" identity)
                  standing)
              (let ((target (zettel-workspace--emacs-log-mint-target identity))
                    (installed nil))
                (unwind-protect
                    (progn
                      (zettel-workspace--install-workspace-log-link canonical target)
                      (puthash key (append (list :target target) identity)
                               zettel-workspace--workspace-log-targets)
                      (setq installed t)
                      (zettel-workspace--note-sink-opened
                       ws target (if reopened "reopened_after_target_removed" "minted_target")
                       identity)
                      target)
                  (unless installed
                    (when (file-exists-p target)
                      (delete-file target))))))))))))

;;; Log retention sweep

(defcustom zettel-workspace-log-retention-seconds (* 3 86400)
  "How long after its last write an Emacs log file is kept: three days.
It is the same retention every zettel runtime keeps its logs by
\(`DefaultRetention' in zettel/logging), so nothing zettel logs
outlives a few days anywhere.  Emacs opens each file per write, so a file
removed here is simply created afresh by the next record written to it."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-sweep-max-files 200
  "Most Emacs log files one sweep tick deletes.
The sweep runs in the editor's own process, so it is BOUNDED rather than
exhaustive: 22,112 orphans had accumulated in the temporary root by
2026-09-11, and unlinking them all in one tick would stall the command loop.
Whatever one tick does not reach, the next hourly tick does."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-sweep-interval-seconds 3600
  "Seconds between log retention sweeps after the first."
  :type 'integer
  :group 'zettel-workspace)

(defcustom zettel-workspace-log-sweep-idle-seconds 30
  "Idle seconds before the startup log retention sweep runs.
The first sweep is scheduled on an IDLE timer rather than run from the
startup hook: the hook runs before the first redisplay, and a sweep that
unlinks files there would hold the frame off screen to tidy a directory."
  :type 'integer
  :group 'zettel-workspace)

(defun zettel-workspace--emacs-log-file-re ()
  "Return the regexp matching a basename only Emacs writes, generations included.
Three shapes: a target minted into the OS temporary root before the durable
directory (`zettel-emacs-*'), a durable workspace target
\(`zettel-<id>-emacs-*'), and the central sink and its warnings file,
under whatever name `zettel-workspace-log-file-name' gives it.  A target's
warnings file (`zettel-workspace--log-warnings-path') matches its target's
shape.  The daemon's targets share the durable directory and NEVER match:
the daemon ages its own."
  (concat "\\`\\(" (regexp-quote zettel-workspace--emacs-log-target-prefix) ".*\\.log"
          "\\|zettel-[0-9a-f]+-emacs-.*\\.log"
          "\\|" (regexp-quote (file-name-nondirectory
                               (expand-file-name zettel-workspace-log-file-name)))
          "\\|" (regexp-quote (file-name-nondirectory
                               (zettel-workspace--log-warnings-path
                                (expand-file-name zettel-workspace-log-file-name))))
          "\\)\\(\\.[0-9]+\\)?\\'"))

(defvar zettel-workspace-roster-view)
(defvar zettel-workspace-roster-update-functions)
(defvar zettel-workspace-roster--stream-conn)
(declare-function zettel-workspace-roster-walk "roster")
(declare-function zettel-workspace-roster-row-ref "roster")
(declare-function zettel-workspace-roster-merged-entries "roster" (conn on-entries on-failure))

(defun zettel-workspace--roster-workspace-dirs ()
  "Return every workspace directory the last roster push names, FINISHED included.
Nil before the first push.  A finished workspace has no tab and no entry in
`zettel-workspace--workspaces', so the roster is the only thing in this runtime
that still names its directory -- and with it the canonical link that names
its log target.  A MERGED workspace is in no roster stream: its directory
is on the merged pages (`zettel-workspace--merged-workspace-dirs')."
  (when (and (boundp 'zettel-workspace-roster-view) zettel-workspace-roster-view
             (fboundp 'zettel-workspace-roster-walk))
    (zettel-workspace--entry-dirs (zettel-workspace-roster-walk zettel-workspace-roster-view))))

(defun zettel-workspace--log-sweep-directories ()
  "Return every directory Emacs log files live in, without duplicates.
The durable target directory, the central sink's directory when customized
elsewhere, and the OS temporary root that held targets minted before the
durable directory existed."
  (delete-dups
   (mapcar (lambda (dir) (file-name-as-directory (expand-file-name dir)))
           (list (zettel-workspace--emacs-log-target-directory)
                 (file-name-directory (expand-file-name zettel-workspace-log-file-name))
                 temporary-file-directory))))

(defun zettel-workspace--sweep-expired-log-files (&optional directories)
  "Delete every Emacs log file in DIRECTORIES past the retention, bounded.
DIRECTORIES defaults to `zettel-workspace--log-sweep-directories'.  A file is
deleted when its basename is one only Emacs writes
(`zettel-workspace--emacs-log-file-re'), it is a regular file rather than a
symlink, and its last write is older than
`zettel-workspace-log-retention-seconds'.
Whether a canonical link or this runtime still names it does not matter: the
next record written to a deleted target creates it again, and a canonical
link left naming nothing is retired on the next roster push
(`zettel-workspace--retire-dangling-emacs-log-links').  At most
`zettel-workspace-log-sweep-max-files' are deleted per call.

Returns a plist of the counts it records."
  (let ((cutoff (- (float-time) zettel-workspace-log-retention-seconds))
        (owned (zettel-workspace--emacs-log-file-re))
        (examined 0) (deleted 0) (kept-young 0) (failed 0) (remaining 0))
    (dolist (dir (or directories (zettel-workspace--log-sweep-directories)))
      (dolist (name (and (file-directory-p dir)
                         (directory-files dir nil owned t)))
        (let ((path (expand-file-name name dir)))
          (cond
           ((>= deleted zettel-workspace-log-sweep-max-files)
            (setq remaining (1+ remaining)))
           (t
            (setq examined (1+ examined))
            (let ((attrs (file-attributes path)))
              (cond
               ((or (null attrs)
                    (file-symlink-p path)
                    (> (float-time (file-attribute-modification-time attrs)) cutoff))
                (setq kept-young (1+ kept-young)))
               (t
                (condition-case err
                    (progn (delete-file path)
                           (setq deleted (1+ deleted)))
                  (error
                   (setq failed (1+ failed))
                   (zettel-workspace--warn
                    '(:zettel-workspace-central "the log retention sweep spans workspaces")
                    "elisp.core.log-sweep-delete-failed: path={path} error={error}" :path path :error (prin1-to-string err))))))))))))
    (zettel-workspace--info
     '(:zettel-workspace-central "the log retention sweep spans workspaces")
     "elisp.core.log-sweep: retention_seconds={retention_seconds} examined={examined} deleted={deleted} kept_young={kept_young} failed={failed} remaining={remaining}"
     :retention_seconds zettel-workspace-log-retention-seconds :examined examined :deleted deleted :kept_young kept-young :failed failed :remaining remaining)
    (list :examined examined :deleted deleted :kept-young kept-young
          :failed failed :remaining remaining)))

(defvar zettel-workspace--log-sweep-timer nil
  "The repeating timer that runs the log retention sweep, or nil.")

(defun zettel-workspace-schedule-log-retention-sweep ()
  "Arm the log retention sweep: once when Emacs is first idle, then hourly.
Re-arming cancels the repeating timer an earlier call armed, so a reload
never leaves two sweeps running."
  (when (timerp zettel-workspace--log-sweep-timer)
    (cancel-timer zettel-workspace--log-sweep-timer))
  (run-with-idle-timer zettel-workspace-log-sweep-idle-seconds nil
                       #'zettel-workspace--sweep-expired-log-files)
  (setq zettel-workspace--log-sweep-timer
        (run-with-timer zettel-workspace-log-sweep-interval-seconds
                        zettel-workspace-log-sweep-interval-seconds
                        #'zettel-workspace--sweep-expired-log-files))
  (zettel-workspace--info
   '(:zettel-workspace-central "the log retention sweep spans workspaces")
   "elisp.core.log-sweep-scheduled: idle={idle} interval={interval} max_files={max_files} retention_seconds={retention_seconds}"
   :idle zettel-workspace-log-sweep-idle-seconds
   :interval zettel-workspace-log-sweep-interval-seconds
   :max_files zettel-workspace-log-sweep-max-files
   :retention_seconds zettel-workspace-log-retention-seconds)
  zettel-workspace--log-sweep-timer)


;;; Dangling canonical links

(defvar zettel-workspace--dangling-log-links-checked (make-hash-table :test #'equal)
  "Workspace directories whose canonical `emacs.log' link this runtime checked.
The check is once per directory per runtime: a link this module later
re-points always names a target it just created.")

(defun zettel-workspace--entry-dirs (entries)
  "Return the non-empty workspace directories of walk ENTRIES, in order."
  (let (dirs)
    (dolist (entry entries)
      (let ((dir (plist-get (zettel-workspace-roster-row-ref (plist-get entry :row)) :dir)))
        (when (and (stringp dir) (not (string-empty-p dir)))
          (push dir dirs))))
    (nreverse dirs)))

(defun zettel-workspace--merged-workspace-dirs (conn on-dirs on-failure)
  "Hand ON-DIRS every MERGED workspace's directory, read on CONN.
Every merged page is read, in one asynchronous request answered from one
merged set (`zettel-workspace-roster-merged-entries'), so no merged
workspace\='s directory is dropped and no push waits on the pages.
ON-FAILURE receives the failure, which the roster recorded at ERROR
first."
  (zettel-workspace-roster-merged-entries
   conn
   (lambda (entries) (funcall on-dirs (zettel-workspace--entry-dirs entries)))
   on-failure))

(defvar zettel-workspace--merged-log-links-token nil
  "The merged set whose directories\=' links were last asked for, or nil.
A `RosterMergedRevision' revision: the merged pages are read again only
when the set changes, and a read that failed clears it so the next push
asks again.")

(defun zettel-workspace--retire-dangling-merged-log-links (roster)
  "Retire the dangling links of the merged workspaces ROSTER\='s summary names.
Read once per merged set (`zettel-workspace--merged-log-links-token'), on the
connection the roster stream rides.  With no such connection nothing is
asked and the token is left, so the next push asks."
  (let ((token (plist-get (plist-get (plist-get roster :recently-merged) :merged-revision)
                          :revision))
        (conn (and (boundp 'zettel-workspace-roster--stream-conn) zettel-workspace-roster--stream-conn)))
    (when (and token conn (not (equal token zettel-workspace--merged-log-links-token)))
      (setq zettel-workspace--merged-log-links-token token)
      (zettel-workspace--merged-workspace-dirs
       conn
       (lambda (dirs)
         (zettel-workspace--log '(:zettel-workspace-central "the roster names workspaces this runtime may hold no sink for")
                          "elisp.core.merged-log-dirs: token={token} dirs={dirs}" :token token :dirs (length dirs))
         (zettel-workspace--retire-dangling-emacs-log-links-in dirs))
       (lambda (failure)
         (when (equal zettel-workspace--merged-log-links-token token)
           (setq zettel-workspace--merged-log-links-token nil))
         ;; The failure itself was recorded at ERROR by the roster; this
         ;; says only what the retention does about it.
         (zettel-workspace--info '(:zettel-workspace-central "the roster names workspaces this runtime may hold no sink for")
                           "elisp.core.merged-log-dirs-retry-next-push: token={token} failure={failure}" :token token :failure (prin1-to-string failure)))))))

(defun zettel-workspace--retire-dangling-emacs-log-links (roster)
  "Remove every roster workspace's canonical `emacs.log' link that names no file.
A link whose target is gone names records that no longer exist anywhere, and
every reader that resolves it -- an operator, the log reader, the realtest
harvest -- meets a path to nothing.  Only a link naming a target THIS module
could have minted (`zettel-workspace--emacs-log-owned-target-p') is removed: a
foreign link is the workspace's, not ours.  The next record the workspace
writes mints a fresh target and a fresh link, exactly as a first open does.

Registered on `zettel-workspace-roster-update-functions', because the roster is
the
one place a FINISHED workspace's directory is still named.  A MERGED
workspace='s is named on the merged pages, read when ROSTER='s merged set
changes (`zettel-workspace--retire-dangling-merged-log-links')."
  (zettel-workspace--retire-dangling-emacs-log-links-in (zettel-workspace--roster-workspace-dirs))
  (zettel-workspace--retire-dangling-merged-log-links roster))

(defun zettel-workspace--retire-dangling-emacs-log-links-in (dirs)
  "Remove the canonical `emacs.log' link of each of DIRS that names no file.
Each directory is checked once per runtime
\(`zettel-workspace--dangling-log-links-checked')."
  (dolist (dir dirs)
    (unless (gethash dir zettel-workspace--dangling-log-links-checked)
      (puthash dir t zettel-workspace--dangling-log-links-checked)
      (let* ((canonical (zettel-workspace--workspace-emacs-log-path dir))
             (dest (file-symlink-p canonical)))
        (when (and (stringp dest)
                   (not (file-exists-p canonical))
                   (zettel-workspace--emacs-log-owned-target-p dest))
          (condition-case err
              (progn
                (delete-file canonical)
                (zettel-workspace--info
                 '(:zettel-workspace-central "the roster names workspaces this runtime may hold no sink for")
                 "elisp.core.log-link-retired: dir={dir} link={link} gone_target={gone_target}"
                 :dir dir :link canonical :gone_target dest))
            (file-error
             (zettel-workspace--warn
              '(:zettel-workspace-central "the roster names workspaces this runtime may hold no sink for")
              "elisp.core.log-link-retire-failed: dir={dir} link={link} error={error}"
              :dir dir :link canonical :error (prin1-to-string err)))))))))

(add-hook 'zettel-workspace-roster-update-functions #'zettel-workspace--retire-dangling-emacs-log-links)

(defun zettel-workspace--secure-log-file-mode (path)
  "Require PATH to be a regular file and force its permissions to 0600.
This helper intentionally does not log: it runs inside the logfile sink, so
using the logging ladder here would recurse."
  (unless (file-regular-p path)
    (error "zettel-workspace--secure-log-file-mode: not a regular file: %s" path))
  (unless (= (logand (file-modes path) #o777) #o600)
    (set-file-modes path #o600)))

(defun zettel-workspace--log-generation-path (path generation)
  "Return PATH's positive integer GENERATION filename."
  (unless (and (integerp generation) (> generation 0))
    (error "zettel: log generation must be a positive integer, got %S" generation))
  (format "%s.%d" path generation))

(defun zettel-workspace--log-rotate-generations (path)
  "Move PATH to `.1' and retain exactly `zettel-workspace-log-generation-count'."
  (when (< zettel-workspace-log-generation-count 1)
    (error "zettel: log generation count must be positive, got %S"
           zettel-workspace-log-generation-count))
  (let ((oldest (zettel-workspace--log-generation-path
                 path zettel-workspace-log-generation-count)))
    (when (file-exists-p oldest)
      (delete-file oldest)))
  (cl-loop for generation downfrom (1- zettel-workspace-log-generation-count) to 1
           for from = (zettel-workspace--log-generation-path path generation)
           for to = (zettel-workspace--log-generation-path path (1+ generation))
           when (file-exists-p from)
           do (rename-file from to))
  (when (file-exists-p path)
    (rename-file path (zettel-workspace--log-generation-path path 1))))

(defun zettel-workspace--log-rotate-before-write (path bytes)
  "Rotate PATH when appending BYTES would cross the configured size cap."
  (unless (> zettel-workspace-log-size-cap-bytes 0)
    (error "zettel: log size cap must be positive, got %S"
           zettel-workspace-log-size-cap-bytes))
  (let* ((attrs (file-attributes path))
         (size (if attrs (file-attribute-size attrs) 0)))
    (when (and (> size 0)
               (> (+ size bytes) zettel-workspace-log-size-cap-bytes))
      (zettel-workspace--log-rotate-generations path))))

(defun zettel-workspace--log-warnings-level-p (level)
  "Return non-nil when a record at LEVEL belongs in its log's warnings file.
Every runtime writes its warn and error records ONLY to a warnings file
beside its log, and the rest only to the log, so a reader of warnings
opens the small warnings files alone (proto/vocab/log-warnings-sink.json).
An unknown LEVEL is a call-site bug and signals."
  (pcase level
    ((or "warn" "error") t)
    ((or "debug" "info") nil)
    (_ (error "zettel: invalid log level %S" level))))

(defun zettel-workspace--log-warnings-path (path)
  "Return the warnings file of the log at PATH.
`.warn' goes before a final `.log', or `.warn.log' is appended to a path
with no such extension (proto/vocab/log-warnings-sink.json)."
  (if (string-suffix-p ".log" path)
      (concat (substring path 0 (- (length ".log"))) ".warn.log")
    (concat path ".warn.log")))

(defun zettel-workspace--log-warnings-target (log-path ws)
  "Return the warnings file of LOG-PATH, WS's target or the central sink.
For a workspace that is not detached, its canonical `emacs.warn.log'
link is (re)pointed at that file, as `emacs.log' names LOG-PATH.

Never logs: this runs inside the file sink (see
`zettel-workspace--do-log-to-file'), so the logging ladder would re-enter it."
  (let ((warnings (zettel-workspace--log-warnings-path log-path)))
    (when (and ws (not (zettel-workspace--log-workspace-detached-p ws)))
      (let ((canonical (zettel-workspace--log-warnings-path
                        (zettel-workspace--workspace-emacs-log-path
                         (plist-get (zettel-workspace--workspace-log-identity ws) :project-dir)))))
        (unless (zettel-workspace--workspace-log-link-current-p canonical warnings)
          (zettel-workspace--install-workspace-log-link canonical warnings))))
    warnings))

(defun zettel-workspace--do-log-to-file (text level &optional ws)
  "Append TEXT, a record at LEVEL, as a line to its logfile.
Does nothing unless `zettel-workspace-log-to-file' is non-nil.  A warn or error
record goes ONLY to the log's warnings file
\(`zettel-workspace--log-warnings-level-p'), every other only to the log.
Sink failures, including rotation failures, emit the emergency diagnostic and
signal an error; persistence must never silently degrade.
The size check runs before every append so a record is never split across
generations."
  (when zettel-workspace-log-to-file
    (let* ((log-path (if ws
                         (zettel-workspace--workspace-emacs-log-target ws)
                       (zettel-workspace--logfile-path)))
           (path (if (zettel-workspace--log-warnings-level-p level)
                     (zettel-workspace--log-warnings-target log-path ws)
                   log-path)))
      (condition-case err
          (let* ((line (concat text "\n"))
                 (bytes (string-bytes (encode-coding-string line 'utf-8 t))))
            (zettel-workspace--log-rotate-before-write path bytes)
            (let ((new-file (not (file-exists-p path))))
              (write-region line nil path t 'silent)
              (when new-file
                (zettel-workspace--secure-log-file-mode path))))
        (error
         ;; Sink failure cannot enter its own failed sink.  This emergency
         ;; message is therefore the sole permitted alternate output channel.
         (message "[zettel] LOG SINK FAILURE path=%s error=%S" path err)
         (error "zettel log sink failure for %s: %S" path err))))))

(defun zettel-workspace--build-log-text (ws message)
  "Build the displayed log line for WS from the record's rendered MESSAGE.
Shared by every display path of `zettel-workspace--emit-log-record' so the
*Messages* line and the signalled text always agree."
  (format "%s [zettel] %s%s"
          (format-time-string "%H:%M:%S.%3N")
          message
          (zettel-workspace--format-ws-metadata ws)))

(defconst zettel-workspace--workspace-log-buffer-suffix "-log"
  "Suffix used for the workspace-owned live log buffer.")

(defvar zettel-workspace--workspace-log-buffer-enabled t
  "Non-nil when workspace-scoped log lines should populate live buffers.
Production leaves this enabled.  The pure-Elisp batch harness binds it nil so
unrelated tests that assert exact buffer or perspective effects do not acquire
a logging side effect; the dedicated workspace-log tests bind it back to t.")

(defvar zettel-workspace--log-sink-reentrant nil
  "Non-nil while the logging ladder is resolving its own sink.
Helpers the sink itself calls consult this to stay silent.  Without it the
de-instrumentation below holds for one level only: this function does not
log, but the buffer it resolves is named by `zettel-workspace--buffer-name',
which
does — so every workspace-scoped record produced a SECOND record announcing
the name of the buffer it was about to be appended to.  That doubling is
what made `buffer-name: suffix=-log' the third-largest operation in the log
at 71,425 records, and it scales with ALL workspace-scoped logging, not with
any one noisy caller.")

(defun zettel-workspace--workspace-log-buffer (ws)
  "Return WS's workspace-owned live zettel log buffer.
The buffer is created through `zettel-workspace--create-buffer', which sets its
permanent-local owner and attaches it through workspace.el's perspective
boundary.  Its contents are an in-memory view only; the durable logfile
remains the authoritative persisted record.  Buffer resolution is itself part
of the sink, so it suppresses the buffer-name diagnostic that would recurse
or require routing before this in-memory sink exists."
  (let ((zettel-workspace--log-sink-reentrant t))
    (zettel-workspace--create-buffer ws zettel-workspace--workspace-log-buffer-suffix)))

(defun zettel-workspace--append-workspace-log (ws text)
  "Append the exact formatted log TEXT to WS's live log buffer.
Only a non-nil WS is workspace-scoped.  This helper deliberately does not
log its own buffer creation or append work: it runs for every log entry, and
instrumenting it through the logging ladder would recurse indefinitely.  The
`zettel-workspace--log-sink-reentrant' binding extends that intent to the
helpers
it calls, which would otherwise reinstate the instrumentation it avoids."
  (when (and zettel-workspace--workspace-log-buffer-enabled ws)
    (with-current-buffer (let ((zettel-workspace--log-sink-reentrant t))
                           (zettel-workspace--workspace-log-buffer ws))
      (let ((inhibit-read-only t))
        (save-excursion
          (save-restriction
            (widen)
            (goto-char (point-max))
            (insert text "\n")))))))

(defconst zettel-workspace--log-level-rank
  '(("verbose" . 0) ("debug" . 1) ("info" . 2) ("warn" . 3) ("error" . 4))
  "Rank of each rung of the logging ladder, least to most severe.
`verbose' is a rung here even though it travels as a VERBOSITY rather than
a level: on the durable sink the two axes collapse into one ordering, and
a threshold is only useful if every record can be placed on it.")

(defun zettel-workspace--log-record-rank (level verbosity)
  "Rank LEVEL and VERBOSITY on the workspace-buffer display ladder.
The durable sink deliberately ranks only by LEVEL; see
`zettel-workspace--log-record-persists-p'."
  (or (cdr (assoc (if (equal verbosity "verbose") "verbose" level)
                  zettel-workspace--log-level-rank))
      (error "zettel: unknown log level=%S verbosity=%S" level verbosity)))

(defun zettel-workspace--log-record-clears-p (level verbosity threshold)
  "Whether a LEVEL / VERBOSITY record ranks at or above THRESHOLD."
  (>= (zettel-workspace--log-record-rank level verbosity)
      (zettel-workspace--log-record-rank (symbol-name threshold) nil)))

(defun zettel-workspace--log-record-persists-p (level verbosity)
  "Whether a LEVEL / VERBOSITY record clears `zettel-workspace-log-file-level'.
A level window that is over is ended here first
\(`zettel-workspace--log-level-tick')."
  (ignore verbosity)
  (zettel-workspace--log-level-tick)
  (>= (zettel-workspace--log-record-rank level "normal")
      (zettel-workspace--log-record-rank (symbol-name zettel-workspace-log-file-level)
                                   "normal")))

(defconst zettel-workspace--log-level-window-scope
  '(:zettel-workspace-central "process-wide logging and utility state")
  "The scope of every level window record.")

(defun zettel-workspace--log-level-tick ()
  "End the durable log level's window when it is over.
The level reverts to `info' and the revert is recorded at info.  The window
is cleared before the record is written, so that record cannot end it again."
  (when (and zettel-workspace--log-level-expires-at
             (>= (funcall zettel-workspace--log-level-clock) zettel-workspace--log-level-expires-at))
    (let ((from zettel-workspace-log-file-level)
          (until zettel-workspace--log-level-expires-at))
      (setq zettel-workspace-log-file-level 'info
            zettel-workspace--log-level-expires-at nil)
      (zettel-workspace--info zettel-workspace--log-level-window-scope
                        "elisp.core.log-level-window: log level {from} window ended at {until}; reverted to info outcome=window_ended"
                        :from from :until (format-time-string "%FT%T%z" (seconds-to-time until))))))

(defun zettel-workspace--note-log-level-selection (selection)
  "Record at info that SELECTION started at `info' though another level was asked.
Silent for the default and for an honored window."
  (pcase (plist-get selection :outcome)
    ((and outcome (or 'no_expiry 'expired 'beyond_window))
     (zettel-workspace--info zettel-workspace--log-level-window-scope
                       "elisp.core.log-level-window: log level {requested} ignored; starting at info outcome={outcome} requested-until={requested_until}"
                       :requested (prin1-to-string (plist-get selection :requested)) :outcome outcome
                       :requested_until (prin1-to-string (plist-get selection :requested-until))))))

(defun zettel-workspace--set-log-level-window (level)
  "Make LEVEL the durable level: a window of the longest length unless `info'.
Return when the window ends, nil for `info'."
  (setq zettel-workspace-log-file-level level
        zettel-workspace--log-level-expires-at
        (unless (eq level 'info)
          (+ (funcall zettel-workspace--log-level-clock) zettel-workspace--log-level-window-seconds))))

(defun zettel-workspace--log-record-displays-p (level verbosity)
  "Whether a LEVEL / VERBOSITY record clears `zettel-workspace-log-buffer-level'."
  (zettel-workspace--log-record-clears-p level verbosity zettel-workspace-log-buffer-level))

(defun zettel-workspace--log-tree-departing-p (ws err)
  "Non-nil when ERR is a path of WS's own tree going missing under a record.
A worktree's removal deletes its root last, so while it runs the root still
stands and the workspace still routes, but re-making its `.claude/emacs'
link fails with `file-missing' naming a path below that root: on
2026-10-23 every roster push during a merge's removal signalled so and was
dropped whole.  ERR's last datum is the file it names; a missing file
anywhere else (the runtime-owned target) is not this fact."
  (let ((root (zettel-workspace--ws-get ws :project-dir))
        (file (car (last err))))
    (and (eq (car err) 'file-missing)
         (stringp root)
         (stringp file)
         (string-prefix-p (file-name-as-directory (expand-file-name root))
                          (expand-file-name file)))))

(cl-defun zettel-workspace--emit-log-record
    (ws level verbosity site values &key tag message-mode fatal)
  "Build, route, persist, and present one log record.
Every logging rung's emitter (log-site.el) calls this function directly.
SITE is the log call's site and VALUES its named values.  MESSAGE-MODE is
nil, `quiet', `echo' or `backend'.  FATAL signals after persistence.  TAG
heads the recorded and displayed message (`WARNING: ', `ERROR: '); the
site's template, key and operation are untouched by it.

A ROUTING FAILURE IS NOT THE CALLER'S ERROR TO HANDLE.  Logging is called
from everywhere, including from the middle of loops whose remaining
iterations matter; a rung that signalled into its caller turned one
workspace with a deleted worktree into a whole roster push aborting on its
first row and zero tabs drawn.  FATAL is the one exception: it is a
control-flow act, not a rung, and still signals.

TWO DIFFERENT FACTS REACH THIS FUNCTION UNROUTED, and they are recorded
differently:

  - A NAMED WORKSPACE THAT OWNS NO DURABLE SINK falls back to the central
    sink, and `zettel-workspace--central-log-fallback-class' says which of the
two
    facts that is.  A workspace with no durable home of its own — an
    unregistered name, or a registered scratch path — is an ORDINARY
    outcome, recorded once at INFO and silently, and so is a workspace
    whose departure this editor ordered.  A workspace registered at a
    directory that is GONE with nothing having asked for it to go is a
    stale registry row, recorded once at WARN and keeping its
    user-visible popup.  Either way the record is
    written to the global sink carrying `unroutable_workspace', so the
    line still says which workspace it is about, and nothing that merely
    renders or sweeps such a workspace may fail or spam because of it: a
    single tab render used to write 22 ERROR lines this way.

  - NO WORKSPACE AT ALL is missing attribution at the call site, which no
    directory can supply.  It keeps its `log-routing-error' line at ERROR
    beside the rerouted original.

A RECORD NOBODY WILL SEE COSTS NEARLY NOTHING.  A record that will not be
persisted (`zettel-workspace-log-file-level' or `zettel-workspace-log-to-file'
drops
it), echoes no message, is not FATAL and whose scope is certainly central
(`zettel-workspace--log-scope-candidate' answers
`zettel-workspace--global-log-scope',
so routing cannot fail or name a workspace) returns nil before anything is
routed or built.  Measured 2026-10-08: the wire codec's dropped debug lines
cost ~0.1-0.18 ms each and dominated a workspace switch.

A dropped record that names a WORKSPACE, or names nothing at all, is still
routed in full, because routing it is error-handling coverage: a missing
attribution still records its `log-routing-error' and a sinkless workspace
still announces its central fallback.  Its identity invariants are still
checked (`zettel-workspace--log-check-identity'); only the JSON record, the
formatted message and the display text are not built."
  (when (and (not fatal)
             (not message-mode)
             (zettel-workspace-log-site-p site)
             (not (and zettel-workspace-log-to-file
                       (zettel-workspace--log-record-persists-p level verbosity)))
             (eq (zettel-workspace--log-scope-candidate
                  ws (zettel-workspace-log-site-template site))
                 zettel-workspace--global-log-scope))
    (cl-return-from zettel-workspace--emit-log-record nil))
  (cl-flet
      ;; Record, once per workspace, that its records go to the central sink,
      ;; at INFO whatever the class: a stale registry row is a WARN only once
      ;; the daemon confirms the workspace is still open, which
      ;; `zettel-workspace-stale-sink-confirm' records itself.  A local function so
      ;; the one builder and the one writer stay this function's own.
      ((announce-central-fallback (unroutable reason)
         (when-let* ((class (zettel-workspace--claim-central-log-fallback unroutable))
                     (fallback-level "info"))
           (when (and zettel-workspace-log-to-file
                      (zettel-workspace--log-record-persists-p fallback-level "normal"))
             (zettel-workspace--do-log-to-file
              (let ((fallback (zettel-workspace--log-msg
                               "elisp.core.log-central-fallback workspace={workspace} class={class} operation={operation} level={level} written={written} reason={reason}"
                               :workspace (prin1-to-string unroutable)
                               :class class
                               :operation (if (zettel-workspace-log-site-p site)
                                              (zettel-workspace-log-site-record-operation site values)
                                            (zettel-workspace--log-operation
                                             (zettel-workspace--log-site-template-of site)))
                               :level level
                               :written (if (and zettel-workspace-log-to-file
                                                 (zettel-workspace--log-record-persists-p
                                                  level verbosity))
                                            "t"
                                          "nil")
                               :reason reason)))
                (zettel-workspace--log-record nil fallback-level "normal"
                                        (car fallback) (cdr fallback)
                                        nil nil unroutable))
              fallback-level nil)))))
    (let* ((zettel-workspace--log-dir-confirmed (list :confirmed))
           (template (zettel-workspace--log-site-template-of site))
           (routing (zettel-workspace--resolve-log-workspace ws template))
           (routing-error (plist-get routing :routing-error))
           (sink-ws (plist-get routing :workspace))
           (pseudo-ws (plist-get routing :pseudo))
           (unroutable-ws (plist-get routing :unroutable)))
      ;; THE LEVEL FOLLOWS THE CLASS, and the record is still built and written
      ;; here rather than handed to a rung: `zettel-workspace--emit-log-record' is the
      ;; one builder and the one writer, and re-entering a rung from inside it
      ;; would break that and strip the `unroutable_workspace' stamp this record
      ;; exists to carry.  Every class is recorded at INFO: a stale registry
      ;; row is a WARN only once the daemon confirms it (stale-sink.el).
      (when unroutable-ws
	(announce-central-fallback unroutable-ws (plist-get routing :reason)))
      (if routing-error
          (let* ((offender (plist-get routing :offender))
		 (reason (plist-get routing :reason))
		 (route (zettel-workspace--log-msg
                         "elisp.core.log-routing-error workspace={workspace} reason={reason} original-operation={original_operation}"
                         :workspace (prin1-to-string offender)
                         :reason reason
                         :original_operation (zettel-workspace--log-operation template)))
		 (record (zettel-workspace--log-record nil "error" "normal"
						 (car route) (cdr route)))
		 (original (zettel-workspace--log-record nil level verbosity site values
                                                   nil tag offender))
		 (text (zettel-workspace--build-log-text
                        nil (zettel-workspace--log-site-message site values tag))))
            (when zettel-workspace-log-to-file
              (zettel-workspace--do-log-to-file record "error" nil))
            (zettel-workspace--note-unroutable-log-workspace offender)
            (when (and zettel-workspace-log-to-file
                       (zettel-workspace--log-record-persists-p level verbosity))
              (zettel-workspace--do-log-to-file original level nil))
            (unless fatal
              (pcase message-mode
		('quiet (zettel-workspace--emit-message text nil))
		('echo (zettel-workspace--emit-message text t))
		('backend
		 (zettel-workspace--emit-message
                  (concat "zettel: " (zettel-workspace--log-site-message site values)) t))))
            (when fatal
              (error "%s" text))
            original)
	(let* ((to-file (and zettel-workspace-log-to-file
                             (zettel-workspace--log-record-persists-p level verbosity)))
               (to-buffer (and zettel-workspace--workspace-log-buffer-enabled sink-ws
				(zettel-workspace--log-record-displays-p level verbosity)))
               ;; A record nobody will read is routed and its identity checked,
               ;; but never built: see the docstring.
               (build (or to-file to-buffer message-mode fatal))
               (record nil))
          ;; THE DIRECTORY CAN GO BETWEEN ROUTING AND WRITING.  A worktree a
          ;; merge or a plain `rm' removes is removed by another process, so a
          ;; workspace routed to its own sink a moment ago may own none by the
          ;; time its identity is stamped or its link re-made.  That is the same
          ;; fact routing would have found a moment later, so the record takes
          ;; the same central fallback rather than signalling into its caller.
          ;; So does a path of the workspace's own tree going missing while its
          ;; root still stands: a removal deletes the root LAST, so for the
          ;; whole of it the root is routable and its `.claude' is not
          ;; (`zettel-workspace--log-tree-departing-p').  Any other failure while the
          ;; workspace is still routable is not that fact and is signalled
          ;; unchanged.
          (condition-case err
              (if (not build)
                  (progn
                    (zettel-workspace--log-check-identity sink-ws)
                    (zettel-workspace--log-check-values site values))
		(setq record (zettel-workspace--log-record sink-ws level verbosity site values
                                                     pseudo-ws tag unroutable-ws))
		(when to-file
                  (zettel-workspace--do-log-to-file record level sink-ws)))
            (error
             (unless (and sink-ws
                          (or (zettel-workspace--log-tree-departing-p sink-ws err)
                              (not (let ((zettel-workspace--log-dir-confirmed nil))
                                     (zettel-workspace--ws-log-routable-p sink-ws)))))
               (signal (car err) (cdr err)))
             (announce-central-fallback sink-ws (error-message-string err))
             (if (not build)
                 (progn
                   (zettel-workspace--log-check-identity nil)
                   (zettel-workspace--log-check-values site values))
               (setq record (zettel-workspace--log-record nil level verbosity site values
                                                    nil tag sink-ws))
               (when to-file
                 (zettel-workspace--do-log-to-file record level nil)))
             (setq sink-ws nil
                   to-buffer nil)))
          (let ((text (and (or message-mode fatal)
                           (zettel-workspace--build-log-text
                            sink-ws (zettel-workspace--log-site-message site values tag)))))
            (when to-buffer
              (zettel-workspace--append-workspace-log sink-ws record))
            (unless fatal
              (pcase message-mode
		('quiet (zettel-workspace--emit-message text nil))
		('echo (zettel-workspace--emit-message text t))
		('backend
		 (zettel-workspace--emit-message
                  (concat "zettel: " (zettel-workspace--log-site-message site values)) t))))
            (when fatal
              (error "%s" text))
            record))))))

;;;; ---- Echo-area (modeline) severity gate ----
;;
;; Zettel has two distinct log sinks and they are NOT the same channel:
;;
;;   1. The QUIET sink — the log file plus the *Messages* buffer.  Everything
;;      goes here.  It is free, durable, greppable, and nobody has to look at
;;      it unless they are debugging.
;;
;;   2. The LOUD sink — the echo area / modeline.  This is the highest-
;;      sensitivity channel we have: it interrupts the user and covers the
;;      minibuffer.  It is reserved for GENUINE FATAL conditions alone — the
;;      ones the user (or an agent watching the modeline for them) MUST act
;;      on immediately.  Nothing on the LADDER reaches it: a fatal condition
;;      is SIGNALLED (`zettel-workspace--fatal', which Emacs always displays), and
;;      signalling is a control-flow act, not a log level.  Every ladder
;;      level — `zettel-workspace--error' included — stays on the quiet sink and
;;      NEVER flashes in the modeline; the records remain durable and
;;      greppable for whoever needs them.
;;
;; `zettel-workspace--emit-message' is the single chokepoint that decides which
;; sink a line reaches.  Binding `inhibit-message' suppresses the echo-area
;; display while STILL logging the line to *Messages' — that is exactly the
;; bifurcation we want, and it means quieting a line never costs us the log.
;; Every ladder level below emits QUIETLY through it; the modeline is left
;; to `error' signalling alone.
;;
;; Pick a level, do not reach for `message' directly:
;;
;;   `zettel-workspace--log-verbose'  hot-path chatter   file at debug, terminal verbose
;;   `zettel-workspace--log'          debug chatter      file at debug, quiet
;;   `zettel-workspace--info'         background notice  file + *Messages*, quiet
;;   `zettel-workspace--warn'         recorded warning   file + *Messages*, quiet
;;   `zettel-workspace--error'        recorded error     file + *Messages*, quiet
;;
;; Aborting is not a rung: `zettel-workspace--fatal' records at the `error' level
;; and then SIGNALS, for a refusal or a broken precondition the caller must
;; not continue past.
;;
;; A bare `message' remains correct for one case only: synchronous feedback
;; from an interactive command the user just ran ("Copied: <ref>").  Async,
;; background, progress, and lifecycle chatter must never reach the echo area.

(defun zettel-workspace--emit-message (text &optional echo)
  "Emit TEXT via `message', reaching the echo area only when ECHO is non-nil.
With ECHO nil, `inhibit-message' is bound so TEXT still lands in the
*Messages* buffer (and, via the caller, the log file) but never flashes
in the echo area / modeline.  This is the single chokepoint separating
zettel's quiet sink from its loud one."
  (let ((inhibit-message (not echo)))
    (message "%s" text)))

;;;; Decisions, recorded when they change.
;;
;; A HOT PATH RE-DECIDES THE SAME THING ON EVERY PASS: every roster push walks
;; every row, every redisplay resolves every tab's state, every pass asks the
;; frontend registry about every workspace.  Recording each re-decision made
;; logging the bulk of a workspace switch's cost (3,437 records for two
;; switches, measured 2026-10-12), almost all of them repeating the record
;; before.  A decision is recorded when it CHANGES: the first time it is made
;; under its key, and whenever it comes out differently.  Nothing is lost: the
;; log still holds every distinct decision, in order, per key.

(defvar zettel-workspace--log-decisions (make-hash-table :test 'equal)
  "KEY -> the decision last recorded under KEY (`zettel-workspace--log-decision').")

(defun zettel-workspace--log-decision-claim (key decision)
  "Claim KEY's DECISION for recording: non-nil when it differs from KEY's last.
KEY names what is decided (a symbol and its subject, compared with `equal');
DECISION is the outcome.  The `zettel-workspace--log-decision' macro records
only
a claimed decision."
  (unless (equal (gethash key zettel-workspace--log-decisions :undecided) decision)
    (puthash key decision zettel-workspace--log-decisions)
    t))

(defconst zettel-workspace--warn-once-capacity 4096
  "Maximum process-local warning fingerprints retained by
`zettel-workspace--warn-once'.")

(defvar zettel-workspace--warn-once-fingerprints (make-hash-table :test 'equal)
  "Process-local set of warning fingerprints already emitted.")

(defvar zettel-workspace--warn-once-order nil
  "FIFO order for `zettel-workspace--warn-once-fingerprints'.")

(defun zettel-workspace--warn-once-claim (ws fingerprint)
  "Claim FINGERPRINT for one warning about WS: non-nil when not yet emitted.
FINGERPRINT must be a nonempty stable string naming the causal diagnostic
identity.  The process-local FIFO cache is bounded by
`zettel-workspace--warn-once-capacity'; eviction makes a later observation
eligible
to emit again rather than allowing unbounded diagnostic state.  The
`zettel-workspace--warn-once' macro emits only a claimed warning."
  (unless (and (stringp fingerprint) (not (string-empty-p fingerprint)))
    (zettel-workspace--log ws "warn-once: rejected fingerprint={fingerprint} reason=empty-or-nonstring"
                     :fingerprint (prin1-to-string fingerprint))
    (error "zettel-workspace--warn-once: fingerprint must be a nonempty string"))
  (unless (gethash fingerprint zettel-workspace--warn-once-fingerprints)
    (when (= (hash-table-count zettel-workspace--warn-once-fingerprints)
             zettel-workspace--warn-once-capacity)
      (remhash (car zettel-workspace--warn-once-order) zettel-workspace--warn-once-fingerprints)
      (setq zettel-workspace--warn-once-order (cdr zettel-workspace--warn-once-order)))
    (puthash fingerprint t zettel-workspace--warn-once-fingerprints)
    (setq zettel-workspace--warn-once-order
          (append zettel-workspace--warn-once-order (list fingerprint)))
    t))

(defvar zettel-workspace--log-transition-states (make-hash-table :test 'equal)
  "Last observed diagnostic state keyed by caller-owned transition key.")

;;;; ---- Runtime log-verbosity controls ----
;;
;; The three knobs a reader reaches for mid-investigation, as ordinary
;; commands.  They live here, beside the variables they set, rather than in
;; keybindings.el: `zettel-debug' governs *Messages* visibility and
;; `zettel-workspace-log-file-level' governs durable volume, and both are defined
;; above.  keybindings.el only binds them (SPC j D / L / V).

(defun zettel-workspace-toggle-debug (&optional verbose)
  "Toggle debug logging VISIBILITY in *Messages*.
Without a prefix argument: cycle nil -> t -> nil.  With a prefix argument
\(\\[universal-argument]): cycle nil -> verbose -> nil.  Verbose
additionally SHOWS the hot-path rung (timer ticks, window changes, and the
rest of `zettel-workspace--log-verbose').

This changes NOTHING about what is written to the log file, and turning it
off will not shrink one — that is `zettel-workspace-set-log-file-level'."
  (interactive "P")
  (setq zettel-debug
        (if verbose
            (if (eq zettel-debug 'verbose) nil 'verbose)
          (if zettel-debug nil t)))
  (let ((label (pcase zettel-debug
                 ('nil "OFF")
                 ('t "ON")
                 ('verbose "ON (verbose)")
                 (_ (zettel-workspace--fatal
                     '(:zettel-workspace-central "process-wide logging and utility state")
                     "elisp.core.toggle-debug: zettel-debug has unexpected value={value}"
                     :value (prin1-to-string zettel-debug))))))
    ;; Emitted through `message' unconditionally: this is synchronous feedback
    ;; from a command the user just ran, and it must be visible in exactly the
    ;; case where the ladder has just been turned OFF.
    (message "[zettel] debug logging: %s" label)
    ;; The turn-OFF record cannot ride `--info' honestly once visibility is
    ;; gone from *Messages*, but the durable sink still wants the boundary.
    (zettel-workspace--log-at (if zettel-debug 'info 'debug)
                        '(:zettel-workspace-central "process-wide logging and utility state")
                        "elisp.core.toggle-debug: visibility={visibility}" :visibility label)))

(defun zettel-workspace-set-log-file-level (level)
  "Set `zettel-workspace-log-file-level' to LEVEL.
This is the control for LOG FILE volume, which `zettel-debug' has
never governed.  A level other than `info' is a window: it reverts to
`info' by itself after `zettel-workspace--log-level-window-seconds', and the
revert is recorded at info.  It takes effect on the very next record — no
restart and no reload — so a log can be turned down while it is actively
being flooded and back up before a reproduction is captured."
  (interactive
   (list (intern
          (completing-read
           (format "Durable log level (currently %s): " zettel-workspace-log-file-level)
           '("debug" "info" "warn" "error")
           nil t nil nil (symbol-name zettel-workspace-log-file-level)))))
  (unless (memq level '(debug info warn error))
    (zettel-workspace--error
     '(:zettel-workspace-central "process-wide logging and utility state")
     "elisp.core.set-log-file-level: rejected level={level} reason=not-a-log-level" :level (prin1-to-string level))
    (error "zettel: %S is not a log level; expected one of debug info warn error"
           level))
  ;; A level other than info is a window: it reverts to info by itself
  ;; (`zettel-workspace--log-level-tick').
  (zettel-workspace--set-log-level-window level)
  ;; Announced through the durable sink as well as the echo area: the record
  ;; saying the threshold moved is itself the boundary a later reader needs to
  ;; explain why the surrounding volume changed.
  (zettel-workspace--info '(:zettel-workspace-central "process-wide logging and utility state") "elisp.core.set-log-file-level: durable log level now {level}" :level level)
  (message "[zettel] durable log level: %s" level)
  level)

(defun zettel-workspace-toggle-verbose-to-disk ()
  "Toggle whether the verbose rung is written to the LOG FILE.
Verbose records carry debug level, so this flips
`zettel-workspace-log-file-level'
between `debug' and `info'.  Debug is a window: it reverts to `info' by
itself after `zettel-workspace--log-level-window-seconds'.

Affects the FILE only.  The per-workspace log buffers follow
`zettel-workspace-log-buffer-level' and *Messages* follows `zettel-debug'."
  (interactive)
  (zettel-workspace--set-log-level-window
   (if (eq zettel-workspace-log-file-level 'debug) 'info 'debug))
  (let ((on (eq zettel-workspace-log-file-level 'debug)))
    (zettel-workspace--info '(:zettel-workspace-central "process-wide logging and utility state") "elisp.core.toggle-verbose-to-disk: verbose-to-file={verbose_to_file}"
                      :verbose_to_file (if on "ON" "OFF"))
    (message "[zettel] verbose logging to disk: %s%s"
             (if on "ON" "OFF")
             (if on "" " (warnings and errors still recorded)"))
    zettel-workspace-log-file-level))

;; The level this load started at, stated now that logging exists: a level
;; asked for and not honored (no window, an ended one, one too long) is said
;; at info, once per load.
(zettel-workspace--note-log-level-selection zettel-workspace--log-level-startup-selection)

;;;; ---- Quit deferral around asynchronous critical sections ----------------
;;
;; A process filter, a process sentinel and a timer callback all run at
;; whatever moment the event loop chooses, INCLUDING the moment the user is
;; holding `C-g'.  Emacs runs them with quitting ENABLED, so the quit lands
;; wherever the callback happens to be — halfway through draining a batch of
;; UDS frames, between registering a pending command and writing its frame,
;; between spawning a build and recording the request that owns it.  The
;; observed symptom is the `error in process filter: Quit' line in
;; *Messages*; the observed damage is the half-mutated bookkeeping the
;; callback was in the middle of writing.
;;
;; The fix is the standard one and it is STRUCTURAL rather than probabilistic:
;; the critical section runs under `inhibit-quit', so a `C-g' arriving inside
;; it cannot interrupt it at all.  Emacs records the request in `quit-flag'
;; and leaves it there; the flag survives the binding and the command loop
;; acts on it at its next quit checkpoint.  So the user's quit is DEFERRED to
;; a boundary where nothing is half-written, and never LOST.
;;
;; This is deliberately NOT a swallowed quit: `zettel-workspace--with-deferred-quit'
;; never clears `quit-flag', and it records the deferral through the module's
;; canonical log so a quit that looks ignored is explainable from the log
;; alone.
;;
;; WHAT THIS GUARD IS FOR, AND WHAT IT IS NOT FOR.  An earlier revision of this
;; commentary blamed the 2026-09-12 sweep's "a real `C-g' did not dismiss the
;; prompt" finding on this deferral, on the reasoning that `handle_interrupt'
;; throws into `read_char' when Emacs is idle and can only arm `quit-flag' when
;; it is busy, so a quit armed inside one of this module's callbacks is taken
;; INSIDE that callback and never reaches the standing minibuffer.  That
;; reasoning is wrong on this platform, and reading Emacs 30.2's own source is
;; what settles it:
;;
;;   - `handle_interrupt' (src/keyboard.c) guards its call to
;;     `quit_throw_to_read_char' with `#ifndef HAVE_NS'.  On the macOS build
;;     this module runs on it NEVER throws into the read.  Busy or idle, all a
;;     `C-g' ever does at first is arm `quit-flag'.
;;
;;   - The flag is then taken by `kbd_buffer_get_event''s own wait loop, which
;;     throws to `read_char', and `read_char' RETURNS the quit character as an
;;     event and records it.  So on this build a `C-g' that reaches Emacs while
;;     a prompt stands is dispatched as the `C-g' key and shows up in
;;     `(recent-keys)'.
;;
;;   - Emacs already binds `inhibit-quit' to t around process filters
;;     (`read_and_dispose_of_process_output'), process sentinels
;;     (`exec_sentinel') and timer callbacks (`timer_check_2') — the three
;;     contexts named above.  An armed flag is therefore not consumed inside
;;     them, and the `error in process filter: Quit' line this section opens
;;     with is not something a quit arriving during a filter can produce.
;;
;; The 2026-09-12 sweep was read as key DELIVERY -- a synthetic `C-g' that
;; never entered Emacs's input at all, on the evidence that the same runs lost
;; other posted keys (`(recent-keys)' came back missing a `<tab>' and several
;; `<escape>'s).  That reading did not survive 2026-09-13.  The harness fixed
;; its own probe interference and the failure persisted UNCHANGED, while
;; ordinary keys posted the identical way arrived 5 of 5; and the four prompts
;; that refused were all in runs carrying a pending pre-creation, i.e. runs
;; where the focus edge that precedes every keypress ran a GUARDED section.
;; What was eating the chord was this module's own delivery timer -- see THE
;; DELIVERY HALF IS GONE below, which carries the Emacs source that proves the
;; abort it attempted could not take.  e2e/realtest/minibuffer.go carries the
;; sweep evidence.
;;
;; So this guard earns its place on ATOMICITY, not on quit delivery: a section
;; that must not be left half-written runs whole, the quit is left armed for
;; the command loop, and the deferral is recorded so a quit that looks ignored
;; is explainable from the log alone.
;;
;; THE DELIVERY HALF IS GONE, and its removal is the 2026-09-13 fix.  An
;; earlier revision handed a still-armed flag to a zero-delay timer that
;; CLEARED `quit-flag' and then aborted the standing minibuffer itself.  Both
;; halves of that are wrong on this build, and Emacs's own source is what
;; settles it:
;;
;;   - `abort-minibuffers' (src/minibuf.c) reads `this_minibuffer_depth' of
;;     the CURRENT BUFFER and signals `error "Not in a minibuffer"' when the
;;     current buffer is not one.  A timer callback's current buffer is
;;     whatever `timer-event-handler' preserved with `save-current-buffer' --
;;     the workspace buffer the user was in, never the minibuffer -- so the
;;     abort could not take.
;;
;;   - `timer-event-handler' runs the callback inside
;;     `condition-case-unless-debug ... (error (message ...))', so that
;;     `error' became a *Messages* line nobody reads rather than a failure.
;;
;; The flag had already been taken down before either of those.  Net effect:
;; the user's `C-g' was DROPPED -- not honoured, not re-armed, and not even
;; recorded in `(recent-keys)', because our timer consumed the flag before
;; `kbd_buffer_get_event' could turn it into the `C-g' EVENT a standing
;; prompt is bound to abort on.  That is exactly the realtest 5-8 finding:
;; two posted quits in a row against "Initial prompt: ", "Add project
;; directory: ", "Priority: " and "Open workspace: ", prompt still up, chord
;; absent from `(recent-keys)', every time -- and it only happened in runs
;; where a freshly created workspace left a pre-creation PENDING, so the
;; focus edge that precedes every keypress ran the guarded drain tick.
;;
;; THE INVARIANT, stated once and enforced in one place: A QUIT THE USER
;; PRESSED DURING A DEFERRED-QUIT SECTION IS DEFERRED, NEVER DROPPED.  It is
;; the hand-off at the END of the section that has to honour it, and the
;; right hand-off depends on whether a prompt is standing.
;;
;; LEAVING THE FLAG ARMED IS NOT ENOUGH WHEN A MINIBUFFER IS UP, and the
;; 2026-09-13 sweep after the delivery half came out is what proves it.  Three
;; of the four prompts still lost the chord; the one that did NOT -- "Open
;; workspace: ", pressed right after a close, with no pre-creation pending and
;; therefore no guarded section on the focus edge -- arrived and was recorded.
;; The reason is that a guarded section on the focus-in path does not return
;; to `read_char'.  It returns into MORE LISP: the rest of the focus hook
;; runner, the timer that follows, whatever else the edge set off.  The first
;; QUIT check in any of that takes the armed flag and signals `quit' THERE.
;; Inside a standing minibuffer's recursive command loop that quit is caught
;; and printed as a plain `Quit' -- the prompt stays up, and no `C-g' EVENT is
;; ever recorded, because the flag never survived to `read_char''s idle wait.
;;
;; SO A QUIT OWED TO A STANDING PROMPT IS REQUEUED AS THE KEY IT WAS.  The
;; flag comes down and the terminal's quit character (read from
;; `current-input-mode', never hardcoded) goes onto `unread-command-events'.
;; The minibuffer's own binding then reads it as an ordinary key: it is
;; recorded in `(recent-keys)', `abort-minibuffers' runs from the minibuffer
;; itself where its `this_minibuffer_depth' check passes, and the prompt is
;; dismissed exactly as a natively read `C-g' dismisses it.  This is a
;; TRANSLATION of the quit, not a delivery of it: the same user intent, put
;; back into the input stream at the one place that can act on it.
;;
;; WITH NO MINIBUFFER STANDING the flag stays armed, unchanged.  There is no
;; recursive command loop to swallow it, the ordinary command loop is exactly
;; who should take it, and `unread-command-events' would only guess at which
;; keymap ought to see a `C-g' the user aimed at nothing in particular.
;;
;; A deferral also arms an AUDIT: a zero-delay timer that re-reads the flag.
;; It records which hand-off was taken, and if it finds a quit STILL owed with
;; a prompt standing -- a prompt that went up between the section ending and
;; the timer firing -- it requeues it on the same terms.  It never drops one.

(defmacro zettel-workspace--with-deferred-quit (context &rest body)
  "Run BODY with quitting inhibited, deferring any `C-g' that arrives.
CONTEXT is a string naming the critical section, used only for the
canonical log records written when a quit was in fact deferred.

Returns BODY's value.  A quit requested while BODY ran is handed off as
BODY returns, by `zettel-workspace--deferred-quit-hand-off': REQUEUED as the
quit character on `unread-command-events' when a minibuffer is standing,
so the prompt's own binding dismisses it and records the key; left armed
in `quit-flag' for the command loop when none is.  Either way the quit is
honoured somewhere the user can see, and an audit is armed so the
deferral and its outcome are both on the record.  See the commentary
above for why the armed flag alone is not enough at a prompt.

Intended for process filters, process sentinels and timer callbacks,
whose run moments the user cannot see and therefore cannot avoid quitting
into.  It is NOT a general error guard: an error signalled by BODY
propagates exactly as it did before."
  (declare (indent 1) (debug (form body)))
  (let ((result (make-symbol "result")))
    `(let ((inhibit-quit t))
       (let ((,result (progn ,@body)))
         (when quit-flag
           (zettel-workspace--deferred-quit-arrived ,context)
           (zettel-workspace--deferred-quit-hand-off ,context)
           (zettel-workspace--deferred-quit-arm-audit ,context))
         ,result))))

(defun zettel-workspace--deferred-quit-arrived (context)
  "Record that a quit arrived inside CONTEXT and is being handed off.
A function, not part of `zettel-workspace--with-deferred-quit''s expansion, so
the record is one site wherever the macro is used."
  (zettel-workspace--log
   '(:zettel-workspace-central "process-wide logging and utility state")
   "deferred-quit: C-g arrived inside {context} — deferred, handing it off"
   :context context))

(defun zettel-workspace--deferred-quit-char ()
  "Return the terminal's quit character, as `read-event' would yield it.
Read from `current-input-mode' rather than hardcoded: a user who moved
their quit character away from `C-g' must get the key they actually
pressed put back, not the one this module assumed."
  (or (nth 3 (current-input-mode)) ?\C-g))

(defun zettel-workspace--deferred-quit-hand-off (context)
  "Honour the quit deferred out of CONTEXT, returning the path taken.

`requeued' -- A MINIBUFFER IS STANDING, so `quit-flag' comes down and the
quit character goes onto `unread-command-events'.  The prompt's own
binding reads it as the key it was: recorded in `(recent-keys)', and
`abort-minibuffers' runs from inside the minibuffer where its
`this_minibuffer_depth' check passes.  Leaving the flag armed instead is
what lost three of four prompts on 2026-09-13 -- the focus-in path this
guard runs on returns into more lisp, not into `read_char', and the first
QUIT check there signals a `quit' the recursive command loop prints as
`Quit' with the prompt still up.

`armed' -- NO MINIBUFFER, so the flag is left exactly as it was and the
command loop takes it.  Nothing is queued: there is no prompt whose
keymap a requeued `C-g' belongs to.

Called with `inhibit-quit' bound -- by the guard, and by
`timer-event-handler' for the audit -- so taking the flag down here
cannot itself be interrupted.  It never signals."
  (if (active-minibuffer-window)
      (let ((quit-char (zettel-workspace--deferred-quit-char)))
        (setq quit-flag nil)
        (push quit-char unread-command-events)
        (zettel-workspace--log
         '(:zettel-workspace-central "process-wide logging and utility state")
         "deferred-quit: requeued the quit deferred out of {context} as key {key} for the standing minibuffer"
         :context context :key (single-key-description quit-char))
        'requeued)
    (zettel-workspace--log
     '(:zettel-workspace-central "process-wide logging and utility state")
     "deferred-quit: the quit deferred out of {context} is still armed for the command loop (minibuffer=none)"
     :context context)
    'armed))

(defun zettel-workspace--deferred-quit-arm-audit (context)
  "Arm the audit of a quit deferred out of CONTEXT.

A ZERO-DELAY TIMER, because the audit's question is what happened to the
quit after control left the guarded section, and a timer is the earliest
Lisp context that runs after it: Emacs runs its timers from the very
input wait a deferred quit is owed to.

This function itself touches nothing -- `quit-flag' and
`unread-command-events' are exactly as the hand-off left them when it
returns.  The audit it arms may hand a still-owed quit off again, which
is honouring it, never dropping it."
  (run-at-time 0 nil #'zettel-workspace--deferred-quit-audit context))

(defun zettel-workspace--deferred-quit-audit (context)
  "Settle what became of the quit deferred out of CONTEXT.

A quit ALREADY HONOURED is recorded and left alone: re-signalling it here
would abort a second, innocent thing.  A quit STILL OWED goes through
`zettel-workspace--deferred-quit-hand-off' again, on the same terms as at the
end of the section, because a prompt can go up in the moment between the
section ending and this timer firing -- and a quit owed to a prompt that
now stands must be requeued as a key rather than left for a checkpoint
that will print `Quit' and leave the prompt up.

IT NEVER SIGNALS.  It runs from a timer, and `timer-event-handler'
reduces a signalled `error' to a *Messages* line -- which is how an
earlier revision's failure to abort went unseen -- so it reports through
the canonical log and honours the quit by handing it off, never by
raising it here."
  (if quit-flag
      (zettel-workspace--deferred-quit-hand-off context)
    (zettel-workspace--log
     '(:zettel-workspace-central "process-wide logging and utility state")
     "deferred-quit: the quit deferred out of {context} was honoured before the audit ran"
     :context context)))

;;;; ---- User-facing copy: how long ago ----

(defun zettel-workspace-format-age (at-ms now-ms)
  "Render the span from AT-MS to NOW-MS, both epoch milliseconds, as a short age.
One coarse unit and the word `ago': seconds under a minute, then minutes,
hours and days (\"30s ago\", \"10m ago\", \"2h ago\", \"3d ago\").  An
instant after NOW-MS -- two clocks a moment apart -- reads as no time at
all rather than a negative age.  THE ONE AGE FORMAT every completion line
showing how long ago something happened draws with, so two lists side by
side never spell the same span two ways."
  (let ((seconds (max 0 (/ (- now-ms at-ms) 1000))))
    (cond
     ((< seconds 60) (format "%ds ago" seconds))
     ((< seconds 3600) (format "%dm ago" (/ seconds 60)))
     ((< seconds 86400) (format "%dh ago" (/ seconds 3600)))
     (t (format "%dd ago" (/ seconds 86400))))))

;;;; ---- User-facing copy: a count of something ----

(defun zettel-workspace-plural-noun (n one &optional many)
  "Return ONE when N is 1, else MANY, which defaults to ONE with an \"s\".
THE ONE way Emacs words a count's noun, so no message spells the
singular-or-s rule for itself and gets it wrong (\"1 agents\", \"0 agent\")."
  (if (eql n 1) one (or many (concat one "s"))))

(defun zettel-workspace-count-noun (n one &optional many)
  "Return N followed by its noun: \"1 agent\", \"3 agents\", \"0 agents\".
ONE and MANY are as `zettel-workspace-plural-noun' takes them."
  (format "%d %s" n (zettel-workspace-plural-noun n one many)))

;;;; ---- User-facing copy: the annotation column ----

(defun zettel-workspace-display-width (string)
  "Return STRING's drawn width in character columns.
A STRING carrying no `display' property is measured by `string-width'
\(exact for mono and wide glyphs).  One carrying a `display' property (an
image drawn in a character's place) is measured in pixels by
`string-pixel-width' and converted to columns by `frame-char-width',
rounded UP so the estimate never under-reserves: its characters say
nothing about how wide the picture draws.  THE ONE MEASURE of drawn text
every column budget uses, the tab bar's packer and the completion
lists' annotation column alike."
  (if (text-property-not-all 0 (length string) 'display nil string)
      (ceiling (string-pixel-width string) (max 1 (frame-char-width)))
    (string-width string)))

(defun zettel-workspace-annotation-column (names gap)
  "Return the column a completion line's annotations start at.
GAP columns past the widest of NAMES, measured by
`zettel-workspace-display-width', so every line's annotations line up whatever
names the list offers, a name drawn after an image included.  THE ONE
MEASURE every completion list that aligns a column past its names uses."
  (+ gap (apply #'max 0 (mapcar #'zettel-workspace-display-width names))))

(defun zettel-workspace-name-glyph-height (glyph &optional frame)
  "Return the face height GLYPH, a name's glyph, is drawn at in FRAME, or nil.
An emoji's font is taller than the text's at the same size: measured
2026-11-18 on the owner's Emacs, Menlo at 13px stands 15px high (ascent 12,
descent 3) and Apple Color Emoji at 13px 21px (16 and 5), so an unscaled
thumbs up stretches its line and reads larger than the name beside it.
The answer is the ratio of the two heights, read from the fonts FRAME
actually draws the text and GLYPH in (`internal-char-font'), so the glyph
stands exactly as high as the name's line at any font size and on any
host.  A frame with no fonts (a terminal, batch) draws GLYPH as one more
character cell, so it answers nil."
  (with-selected-frame (or frame (selected-frame))
    (let ((text (car-safe (internal-char-font nil ?a)))
          (emoji (car-safe (internal-char-font nil (aref glyph 0)))))
      (when (and (fontp text 'font-object) (fontp emoji 'font-object))
        (let ((text-info (query-font text))
              (emoji-info (query-font emoji)))
          (/ (float (+ (aref text-info 4) (aref text-info 5)))
             (+ (aref emoji-info 4) (aref emoji-info 5))))))))

;;;; ---- Completion reads that tune ivy ----

(defun zettel-workspace--completing-read-under-ivy (alist entry prompt table)
  "Read a match from TABLE at PROMPT, ENTRY heading ivy's ALIST for the read.
ALIST is the symbol of one of ivy's per-caller alists
\(`ivy-sort-matches-functions-alist', `ivy-format-functions-alist'), and
ENTRY becomes its `t' entry, ahead of ivy's own, for this read alone.
Every other UI reads a plain `completing-read'.  Binding the variable
before ivy defines it would leave it void once the read returns, so its
being bound is the test."
  (if (boundp alist)
      (cl-progv (list alist) (list (cons (cons t entry) (symbol-value alist)))
        (completing-read prompt table nil t))
    (completing-read prompt table nil t)))

;;;; ---- User-facing copy: the one thing the minibuffer is allowed to say ----
;;
;; THE MINIBUFFER CARRIES USER COPY, NEVER EVIDENCE.  A wrapped Go error
;; chain reaching the echo area verbatim — package prefixes, workspace and
;; session and request identifiers, a protobuf enum name — is unreadable, and
;; worse, it makes a BY-DESIGN refusal (a prompt sent to a workspace queued
;; for a merge) look like a broken workspace.
;;
;; So the split is mechanical rather than per-call-site judgment:
;;
;;   `zettel-workspace--user-message'    ONE short present-tense sentence to the
;;                                 echo area, plus BOTH that sentence and its
;;                                 verbose counterpart to the canonical
;;                                 per-workspace log through `zettel-workspace--log'.
;;   `zettel-workspace--user-copy-for-error'  turns a daemon nack / error string
;;                                 into that sentence.
;;
;; The verbose text is never dropped — it is routed.  The log file carries the
;; user line AND the chain, adjacent, so correlating what the user read with
;; what actually failed needs no second source.

(defconst zettel-workspace--user-message-prefix "zettel: "
  "Prefix every echo-area line from `zettel-workspace--user-message' carries.
Matches the convention the module's existing minibuffer messages already
use, so a routed line is indistinguishable from the ones it replaces.")

(defconst zettel-workspace--user-copy-patterns
  '(("RENDER_STATE_MERGE_QUEUED"
     . "%s refused — this workspace is queued for a merge; wait for the merge to finish or interrupt it")
    ("RENDER_STATE_MERGE_RUNNING"
     . "%s refused — a merge is running in this workspace; wait for it to finish or interrupt it")
    ("merge exclusivity lease"
     . "%s refused — a merge run owns this session; wait for the merge to finish or interrupt it")
    ("merge lease"
     . "%s refused — a merge run owns this session; wait for the merge to finish or interrupt it")
    ("superseded by the current workspace generation"
     . "%s superseded — a newer connection owns this workspace; the view will resync")
    ("reconnect_superseded"
     . "%s superseded — the reconnect was overtaken; the view will resync")
    ("has no live session controller"
     . "%s refused — this workspace is not live; start or wake it first")
    ("no live session"
     . "%s refused — this workspace is not live; start or wake it first")
    ("has no transcript"
     . "%s refused — the conversation being resumed has no transcript on disk")
    ("not settled"
     . "%s refused — a turn is still in flight; wait for it to finish or interrupt it"))
  "Ordered (SUBSTRING . COPY) table `zettel-workspace--user-copy-for-error'
consults.
SUBSTRING is matched literally and case-insensitively against the daemon's
error text.  COPY is a format string taking exactly one `%s', the verb
naming the command that was attempted, so one entry serves every command
that can earn the same refusal.

ORDER IS LOAD-BEARING: the first match wins, so a more specific substring
must precede any substring it contains.")

(defun zettel-workspace--user-copy-for-error (error-text verb)
  "Return one short user-facing sentence for ERROR-TEXT about VERB.

ERROR-TEXT is the daemon's raw account — a wrapped Go error chain, a nack
string, anything.  It is READ here and never returned: the sentence this
produces is the only thing a caller may put in the echo area, and the raw
text belongs in the `:detail' of `zettel-workspace--user-message'.

VERB names the command that was attempted (\"prompt\", \"compact\",
\"merge\").  A nil or empty VERB degrades to \"the command\" rather than
producing a sentence with a hole in it.

An UNRECOGNIZED error yields the generic sentence, which still names the
verb and points at the log.  It never quotes ERROR-TEXT: an error nobody
has written copy for is exactly the one whose raw form is least readable."
  (let* ((verb (if (and (stringp verb) (not (string-empty-p verb)))
                   verb
                 "the command"))
         (copy (and (stringp error-text)
                    (not (string-empty-p error-text))
                    (let ((case-fold-search t))
                      (cl-loop for (pattern . template) in zettel-workspace--user-copy-patterns
                               when (string-match-p (regexp-quote pattern) error-text)
                               return template)))))
    (format (or copy "%s failed — see the workspace log for detail") verb)))

(cl-defun zettel-workspace--user-message (ws fmt args &key detail)
  "Echo one line of user-facing copy for WS and file it, with DETAIL, in the log.

FMT and ARGS are the USER COPY: one short present-tense sentence saying
what happened and, when it is knowable, what to do about it.  ARGS is a
LIST of format arguments (nil when FMT needs none), matching the
`(ws fmt args)' shape the internal logging helpers already use.

DETAIL is the verbose counterpart — the raw error chain, the identifiers,
the state names.  It NEVER reaches the echo area; it is written to the
same canonical log the user line goes to, so the file carries both and
correlation is trivial.  nil DETAIL files only the user line.

Routing follows `zettel-workspace--log': workspace-owned when WS names a
workspace, global otherwise.  Returns the echoed text."
  (let* ((copy (cond
                ((not (stringp fmt))
                 ;; A non-string FMT is a caller bug.  Capture it the way the
                 ;; logging ladder does rather than signalling from a
                 ;; presentation helper, and still say something.
                 (zettel-workspace--log-format-capture-bug fmt)
                 (format "%S" fmt))
                (args (apply #'format fmt args))
                (t fmt)))
         (text (if (string-prefix-p zettel-workspace--user-message-prefix copy)
                   copy
                 (concat zettel-workspace--user-message-prefix copy))))
    (zettel-workspace--log ws "user-message: {text}" :text text)
    (when (and (stringp detail) (not (string-empty-p detail)))
      (zettel-workspace--log ws "user-message-detail: {detail}" :detail detail))
    (zettel-workspace--emit-message text t)
    text))

(defconst zettel-workspace--backend-output-tail-lines 5
  "Nonblank captured lines a backend-initiation echo line may carry.")

(defconst zettel-workspace--backend-output-tail-limit 400
  "Maximum characters a backend-initiation echo tail may occupy.")

(defconst zettel-workspace--backend-output-tail-scan-limit 65536
  "Trailing characters of OUTPUT `zettel-workspace--backend-output-tail' will scan.

A hard bound on the work the helper can be ASKED to do, not a tuning
preference.  `split-string' with a trim regexp indexes a multibyte
string once per field and each index costs a scan, so splitting a
multi-megabyte capture is effectively quadratic: a `*zettel*'
capture grown to tens of megabytes pinned Emacs at 99% CPU for over ten
minutes inside a server-filter eval, where quit is inhibited and the
whole frame therefore froze.

Bounding the INPUT is what makes that unrepresentable rather than
unlikely.  The helper keeps at most
`zettel-workspace--backend-output-tail-lines' lines capped at
`zettel-workspace--backend-output-tail-limit' characters, so every character
before this suffix was already destined to be discarded — the result is
unchanged for any capture a caller realistically holds, and the
pathological one now costs one bounded scan.")

(defun zettel-workspace--backend-output-tail-suffix (text)
  "Return the trailing `zettel-workspace--backend-output-tail-scan-limit' of TEXT.

Returns TEXT itself when it already fits, so the common case allocates
nothing.  The cut is deliberately NOT aligned to a line boundary:
aligning would make the result depend on whether truncation happened,
whereas an unaligned cut makes `zettel-workspace--backend-output-tail' of a
string equal to `zettel-workspace--backend-output-tail' of its bounded suffix.
A leading fragment can only ever survive when the kept lines already
exceed the character cap, which truncates it anyway."
  (if (<= (length text) zettel-workspace--backend-output-tail-scan-limit)
      text
    (substring text (- (length text) zettel-workspace--backend-output-tail-scan-limit))))

(defun zettel-workspace--backend-output-tail (output &optional lines)
  "Return the last LINES nonblank lines of OUTPUT as one echo-safe string.

The FULL captured output always goes to the durable structured record;
this is only the fragment a one-line minibuffer failure can carry, so it
is deliberately lossy and never the sole record of anything.  Returns
\"<no output>\" when OUTPUT carries nothing, so an empty capture is
reported as an empty capture rather than as an absent field.

Only the trailing `zettel-workspace--backend-output-tail-scan-limit'
characters are examined — see that constant for why an unbounded input
is a freeze rather than merely a slow call."
  (let* ((text (zettel-workspace--backend-output-tail-suffix
                (if (stringp output) output "")))
         (kept (last (split-string text "\n" t "[ \t\r]+")
                     (or lines zettel-workspace--backend-output-tail-lines)))
         (joined (string-join kept " / ")))
    (cond
     ((string-empty-p joined) "<no output>")
     ((> (length joined) zettel-workspace--backend-output-tail-limit)
      (concat "…" (substring joined
                             (- (length joined)
                                zettel-workspace--backend-output-tail-limit))))
     (t joined))))

(defun zettel-workspace--minibuffer-busy-p ()
  "Return non-nil when the user is currently working in the minibuffer.

A STARTUP PHASE MUST NOT TYPE OVER THE USER.  The echo area and the
minibuffer are the same screen real estate, so a background phase line
arriving while a `find-file' prompt or an `M-x' completion is up either
covers what the user is reading or shoves their own prompt aside.  The
phase is still WORTH RECORDING at that moment -- it just is not worth
interrupting for -- so callers route it to the quiet sink instead of
dropping it."
  (or (> (minibuffer-depth) 0)
      (and (minibufferp) t)))

(defun zettel-workspace--call-recording-error (ws operation fn)
  "Call FN; record an error it signals for WS under OPERATION, then re-signal it.
A TIMER CALLBACK\='s ERROR NEVER REACHES THE LOG ON ITS OWN:
`timer-event-handler' turns it into a *Messages* line nobody reads, which
is how a switch whose activation died on \"Attempt to delete main window\"
left only a composer on screen with nothing in the log to say why
\(2026-11-20).  So an zettel timer entry point runs its body through
here: the error is recorded through `zettel-workspace--error' as
\"OPERATION-failed ws=WS cause=ERR\", and then signalled again unchanged,
so the failure stays as loud as it was.  Answers FN\='s value."
  (condition-case err
      (funcall fn)
    (error
     (zettel-workspace--error ws "{operation}-failed ws={ws} cause={cause}"
                       :operation operation :ws ws :cause (prin1-to-string err))
     (signal (car err) (cdr err)))))

(defun zettel-workspace--assert-main-thread (what)
  "Signal an error when called off the main thread; no-op (nil) on main.
WHAT names the guarded operation in the log line and error text.

Guards main-thread-only operations against the AGENTS.md `ns_select_1'
worker-thread trap: anything that reaches `accept-process-output' /
`[NSApp run]' (e.g. the blocking frontend UDS waits — readiness, the
command awaits) deadlocks Emacs when run on a worker thread, and an
indirect call chain can smuggle such an operation onto a worker without
any call site noticing \(the 2026-07-18 freeze arrived via merge worker
-> config reload -> watcher re-arm -> notification drain -> the
then-synchronous frontend HTTP call).  Signaling here converts
the would-be hard deadlock into an ordinary error that the caller's
failure handling surfaces."
  (unless (eq (current-thread) main-thread)
    (zettel-workspace--fatal
     '(:zettel-workspace-central "the main-thread guard runs below any workspace's attribution")
     "assert-main-thread: REFUSING {what} off the main thread (thread={thread}) — ns_select_1 worker-thread trap, see AGENTS.md"
     :what what :thread (thread-name (current-thread)))))

;;; Git and workspace identity

(defun zettel-workspace--dir-has-git-p (d)
  "Return non-nil if directory D contains a .git directory or file."
  (let ((git (expand-file-name ".git" d)))
    (or (file-directory-p git) (file-regular-p git))))

;;;; ---- Thread-safe process teardown and waiting ----
;;
;; `delete-process' — and `kill-buffer' on a buffer that still owns a live
;; process, which calls it implicitly — can trigger a REDISPLAY
;; (`delete-process' -> status update -> `redisplay_preserve_echo_area' ->
;; `gui_consider_frame_title').  On the macOS NS build redisplay calls into
;; AppKit (`-[NSWindow setTitle:]'), which is main-thread-only: from a
;; worker thread it raises an uncaught ObjC exception, which `abort's Emacs
;; into its fatal-signal handler.  The worker then sits suspended in that
;; handler STILL HOLDING the global Lisp lock, and the main thread
;; deadlocks forever on the next form it evaluates.
;;
;; The same family reaches Emacs through `accept-process-output', which on
;; macOS routes into `ns_select_1' + `[NSApp run]' — also main-thread-only.
;; So a worker thread may neither busy-wait on a process nor tear one down
;; directly; both go through the wrappers below.

(defun zettel-workspace--defer-to-main-thread (thunk)
  "Schedule zero-arg THUNK to run on the main thread on the next event-loop tick.
Safe to call from any thread, including the main thread itself.

A tick of delay even when already on the main thread is intentional: it
keeps the call semantics uniform across contexts, so a regression caused
by a direct call from a worker cannot hide behind \"works on the main
thread, fails on a worker\"."
  (run-at-time 0 nil thunk))

(defun zettel-workspace--kill-process-safely (proc)
  "Delete PROC on the MAIN thread, whatever thread this is called from.
See this section's preamble: `delete-process' can redisplay, and redisplay
off the main thread aborts Emacs on macOS.  A no-op for a nil or already
dead PROC.  Returns non-nil when a deletion was performed or scheduled."
  (when (process-live-p proc)
    (if (eq (current-thread) main-thread)
        (progn (delete-process proc) t)
      (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                       "kill-process-safely: deferring delete-process {process} to main thread"
                       :process (ignore-errors (process-name proc)))
      (zettel-workspace--defer-to-main-thread
       (lambda () (when (process-live-p proc) (delete-process proc))))
      t)))

(defun zettel-workspace--wait-for-process-exit--main (proc timeout-seconds log-tag log-ws)
  "Main-thread wait for PROC, bounded by TIMEOUT-SECONDS.
Busy-waits via `accept-process-output', which is legal on the main thread.
LOG-TAG and LOG-WS, when both non-nil, name the completion log line."
  (let* ((started-at (float-time))
         (deadline (+ started-at timeout-seconds))
         (timed-out nil))
    (while (and (process-live-p proc) (not timed-out))
      (accept-process-output proc 0.2 nil t)
      (when (> (float-time) deadline)
        (setq timed-out t)
        (zettel-workspace--kill-process-safely proc)))
    (let ((status (if timed-out 'timeout (process-exit-status proc))))
      (when (and log-tag log-ws)
        (zettel-workspace--log log-ws
                         "{log_tag}: process exited status={status} elapsed={elapsed}s (main-thread wait)"
                         :log_tag log-tag :status (prin1-to-string status) :elapsed (format "%.1f" (- (float-time) started-at))))
      status)))

(defun zettel-workspace--wait-for-process-exit--worker (proc timeout-seconds log-tag log-ws)
  "Worker-thread wait for PROC, bounded by TIMEOUT-SECONDS.
Blocks on a condition variable signalled by a process sentinel and by a
timeout timer.  Does NOT call `accept-process-output', which would route
through `ns_select_1' and trap the worker in main-thread-only AppKit code
on macOS.  LOG-TAG and LOG-WS, when both non-nil, name the completion log
line."
  (let* ((started-at (float-time))
         (mutex (make-mutex
                 (format "zettel-workspace-await-%s"
                         (or (ignore-errors (process-name proc)) "proc"))))
         (condvar (make-condition-variable mutex))
         (done nil)
         (status nil)
         (timeout-timer nil))
    (set-process-sentinel
     proc
     (lambda (p _event)
       (when (memq (process-status p) '(exit signal))
         (with-mutex mutex
           (unless done
             (setq done t)
             (setq status (process-exit-status p))
             (condition-notify condvar))))))
    ;; Close the install race: a fast child can exit BEFORE the sentinel
    ;; above is installed, in which case Emacs has already consumed the
    ;; status-change notification and the sentinel never fires — the wait
    ;; would then burn the full TIMEOUT-SECONDS for a long-dead process.
    ;; Sample the status once after installing the sentinel; the `done'
    ;; guard keeps a concurrently-firing sentinel from double-completing.
    (when (memq (process-status proc) '(exit signal))
      (with-mutex mutex
        (unless done
          (setq done t)
          (setq status (process-exit-status proc)))))
    (unless done
      (setq timeout-timer
            (run-at-time
             timeout-seconds nil
             (lambda ()
               (with-mutex mutex
                 (unless done
                   (setq done t)
                   (setq status 'timeout)
                   (ignore-errors (zettel-workspace--kill-process-safely proc))
                   (condition-notify condvar)))))))
    (unwind-protect
        (with-mutex mutex
          (while (not done)
            (condition-wait condvar)))
      (when (timerp timeout-timer) (cancel-timer timeout-timer)))
    (when (and log-tag log-ws)
      (zettel-workspace--log log-ws
                       "{log_tag}: process exited status={status} elapsed={elapsed}s (worker-thread wait)"
                       :log_tag log-tag :status (prin1-to-string status) :elapsed (format "%.1f" (- (float-time) started-at))))
    status))

(defun zettel-workspace--wait-for-process-exit (proc timeout-seconds &optional log-tag log-ws)
  "Synchronously block until PROC exits or TIMEOUT-SECONDS elapses.
Returns the process exit status (an integer) on clean exit, or the symbol
`timeout' when the deadline elapses — on which PROC is deleted as a side
effect.

Dispatches by calling thread to avoid the macOS worker-thread hazard
described in this section's preamble.  LOG-TAG and LOG-WS, when both
non-nil, are used to emit a single completion log line at the end of the
wait."
  (if (eq (current-thread) main-thread)
      (zettel-workspace--wait-for-process-exit--main proc timeout-seconds log-tag log-ws)
    (zettel-workspace--wait-for-process-exit--worker proc timeout-seconds log-tag log-ws)))

(defun zettel-workspace--capture-process-output (program args &optional suppress-stderr timeout)
  "Run PROGRAM with ARGS, capture stdout, return its trimmed contents.
Internal helper used by the per-binary capturing wrappers below
\(`zettel-workspace--git-string', `zettel-workspace--git-string-quiet',
`zettel-workspace--gh-string-quiet').  Not registered as an external
boundary in its own right because tests mock the per-binary wrappers,
which sit one layer above it.

Worker-thread safe: routes the wait through
`zettel-workspace--wait-for-process-exit', so on macOS this does NOT trap
in `ns_select_1' + `[NSApp run]' when called from a non-main thread
\(unlike `shell-command-to-string', which always does — that was the
historical hang source for the merge worker).  See AGENTS.md
`ns_select_1 worker-thread trap'.

SUPPRESS-STDERR controls stderr handling:
- nil (default): stderr is merged into the same buffer as stdout
  (matches `shell-command-to-string''s default).
- non-nil: stderr is captured to a separate throwaway buffer and
  discarded (matches the `2>/dev/null' piping that the legacy
  `--git-string-quiet' / `--gh-string-quiet' relied on).

TIMEOUT defaults to 60 seconds.  On expiry the process is killed and
an empty string is returned — no exception is signalled.  This
matches the silent-failure contract that the quiet variants rely on:
init-time callers that may run outside a git repository must not
explode."
  (let* ((timeout (or timeout 60))
         (stdout-buf (generate-new-buffer
                      (format " *zettel-capture-%s*" program)))
         (stderr-buf (when suppress-stderr
                       (generate-new-buffer
                        (format " *zettel-capture-%s-stderr*"
                                program)))))
    (unwind-protect
        ;; Both branches MUST spawn on a PIPE, never a pty.  The
        ;; merged-stderr branch used `start-process' with the default
        ;; `process-connection-type' (a pty), so children that behave
        ;; differently on a terminal misbehaved here — `git log' saw a
        ;; tty, spawned its pager, and hung until TIMEOUT on every
        ;; call.  Those 60s stalls froze the UI whenever the caller was
        ;; a main-thread timer, and their timeout path fed the
        ;; worker-thread `kill-buffer' deadlock (2026-07-18 freezes).
        (let ((proc (if suppress-stderr
                        (make-process ;; ALLOW-EXTERNAL-BOUNDARY
                         :name (format "zettel-capture-%s" program)
                         :command (cons program args)
                         :buffer stdout-buf
                         :stderr stderr-buf
                         :connection-type 'pipe
                         :noquery t)
                      (make-process ;; ALLOW-EXTERNAL-BOUNDARY
                       :name (format "zettel-capture-%s" program)
                       :command (cons program args)
                       :buffer stdout-buf
                       :connection-type 'pipe
                       :noquery t))))
          (zettel-workspace--log-verbose
           '(:zettel-workspace-central "process-wide logging and utility state")
           "capture-process-output: spawned program={program} args={args} suppress-stderr={suppress_stderr} timeout={timeout}"
           :program program :args (prin1-to-string args) :suppress_stderr suppress-stderr :timeout timeout)
          (set-process-query-on-exit-flag proc nil)
          ;; Install a no-op sentinel BEFORE waiting.  Left alone, the
          ;; process keeps Emacs's `internal-default-process-sentinel',
          ;; which appends a human-readable "Process NAME finished" line
          ;; into the very buffer this helper reads back as command output.
          ;; On the main-thread wait path (`accept-process-output') that
          ;; default sentinel fires before the buffer is read, folding the
          ;; status line into the returned string — that is what poisoned a
          ;; cached `:branch-name' into a multi-line, unusable git ref.  The
          ;; worker-thread wait installs its own sentinel and is already
          ;; immune; `#'ignore' covers the main-thread path the same way.
          (set-process-sentinel proc #'ignore)
          (let ((status (zettel-workspace--wait-for-process-exit
                         proc timeout nil nil)))
            (cond
             ((eq status 'timeout)
              ;; A timeout here means a child outlived its budget and was
              ;; killed; the silent "" return otherwise erases all trace
              ;; of it.  Log so post-mortems can see WHICH command stalled
              ;; (the per-call cherry-pick-base stalls were invisible
              ;; until this line existed).
              (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                                "capture-process-output: TIMEOUT after {timeout}s {program} {args}"
                                :timeout timeout :program program :args (prin1-to-string args))
              "")
             (t
              (with-current-buffer stdout-buf
                (let ((output (string-trim
                               (buffer-substring-no-properties
                                (point-min) (point-max)))))
                  (zettel-workspace--log-verbose
                   '(:zettel-workspace-central "process-wide logging and utility state")
                   "capture-process-output: completed program={program} args={args} status={status} output-length={output_length}"
                   :program program :args (prin1-to-string args) :status (prin1-to-string status) :output_length (length output))
                  output))))))
      ;; Buffer cleanup MUST be thread-safe: on the timeout path the
      ;; child can still be alive (its `delete-process' was deferred to
      ;; the main thread by `zettel-workspace--kill-process-safely'), and a
      ;; bare `kill-buffer' on a process-owning buffer from the merge
      ;; worker implicitly `delete-process'es -> redisplays -> AppKit
      ;; `setTitle' off-main -> abort with the global Lisp lock held —
      ;; the 2026-07-18 hard deadlock.  The `fboundp' fallback only
      ;; fires during module load (worktree.el, which owns the safe
      ;; wrapper, loads after core.el) — always on the main thread,
      ;; where a bare kill is legal.
      (dolist (buf (list stdout-buf stderr-buf))
        (when (buffer-live-p buf)
          (if (fboundp 'zettel-workspace--kill-buffer-safely)
              (zettel-workspace--kill-buffer-safely buf)
            (kill-buffer buf)))))))

(defun zettel-workspace--git-string (&rest args)
  "Run a synchronous git command and return its trimmed output.
ARGS are the git subcommand and arguments.
Note: stderr is included in the output (Emacs default).  Use
`zettel-workspace--git-string-quiet' when errors should be silently swallowed.

Routes through `zettel-workspace--capture-process-output' so this is safe
to call from worker threads on macOS — `shell-command-to-string'
would trap in `ns_select_1' + `[NSApp run]'.  See AGENTS.md
`ns_select_1 worker-thread trap'."
  (zettel-workspace--capture-process-output "git" args nil))

(defun zettel-workspace--git-string-quiet (&rest args)
  "Like `zettel-workspace--git-string' but suppress stderr.
Returns an empty string when git fails, rather than error text.
Suitable for init-time calls that may run outside a git repository.

Routes through `zettel-workspace--capture-process-output' for worker-thread
safety on macOS; see `zettel-workspace--git-string'."
  (zettel-workspace--capture-process-output "git" args t))

(defun zettel-workspace--gh-string-quiet (&rest args)
  "Run a synchronous `gh' command and return its trimmed stdout.
Stderr is suppressed.  ARGS are the `gh' subcommand and arguments.
Returns an empty string when `gh' fails (no PR for branch, not
authenticated, etc.).  The wrapper IS the external boundary for the
GitHub CLI: tests must mock this function via `cl-letf' rather than
invoke real `gh' (see AGENTS.md \"No External Processes or External
State in Tests\").

Routes through `zettel-workspace--capture-process-output' for worker-thread
safety on macOS; see `zettel-workspace--git-string'."
  (zettel-workspace--capture-process-output "gh" args t))

(defun zettel-workspace--async-command (label dir command callback &optional input)
  "Run COMMAND asynchronously in DIR and call CALLBACK on completion.
COMMAND is the program followed by its arguments.  LABEL is used to
name the process and its output buffer.  CALLBACK is called as
`(CALLBACK ok output)' where OK is non-nil when the program exited with
status 0 and OUTPUT is its stdout and stderr, merged.

INPUT, when given, is the program's whole stdin, UTF-8: it is written
through a pipe, never a pty (a pty's line discipline caps a line's
length), and followed by end of file.  The output is read as UTF-8 too.

THE ONE async spawn for a program that is not git (git has
`zettel-workspace--async-git', whose callers need its workspace-scoped log).
This IS the external-boundary wrapper: tests must mock it, or the
per-program wrapper above it, via `cl-letf' rather than spawn the real
program (see AGENTS.md \"No External Processes or External State in
Tests\")."
  (let* ((buf (generate-new-buffer (format " *zettel-%s*" label)))
         (default-directory (file-name-as-directory dir))
         (proc (let ((process-connection-type (and (null input) process-connection-type)))
                 (apply #'start-process  ;; ALLOW-EXTERNAL-BOUNDARY
                        (format "zettel-%s" label)
                        buf
                        command))))
    (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                      "async-command: spawned label={label} dir={dir} command={command} input-length={input_length}"
                      :label label :dir default-directory :command (prin1-to-string command) :input_length (and input (length input)))
    (set-process-query-on-exit-flag proc nil)
    (set-process-sentinel
     proc
     (lambda (p event)
       (zettel-workspace--async-command-handle-completion label callback p event)))
    (when input
      (set-process-coding-system proc 'utf-8 'utf-8)
      (process-send-string proc input)
      (process-send-eof proc))
    proc))

(defun zettel-workspace--async-command-handle-completion (label callback process event)
  "Handle one async-command PROCESS sentinel EVENT for LABEL and CALLBACK.
Only terminal events invoke CALLBACK.  Both successful and abnormal exits are
terminal: callers must receive `ok=nil' for a failed command rather than
silently waiting forever.  This helper owns the completion branch separately
from the external spawn boundary, so its pure Elisp behavior is directly
testable with process fixtures."
  (if (process-live-p process)
      (zettel-workspace--log-verbose '(:zettel-workspace-central "process-wide logging and utility state")
                                "async-command: nonterminal-sentinel label={label} event={event}"
                                :label label :event (prin1-to-string event))
    (let* ((buffer (process-buffer process))
           (output (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (buffer-substring-no-properties
                        (point-min) (point-max)))))
           (status (process-exit-status process))
           (ok (zerop status))
           (safe-output (or output "")))
      (when (buffer-live-p buffer)
        ;; Sentinels may be serviced while a worker is waiting on the same
        ;; command, so teardown must retain worktree.el's thread-safe path.
        ;; `async-command' can only run after the full module load, whose order
        ;; defines `zettel-workspace--kill-buffer-safely' before a caller can spawn.
        (zettel-workspace--kill-buffer-safely buffer))
      (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state")
                        "async-command: completed label={label} status={status} ok={ok} event={event} output-length={output_length}"
                        :label label :status status :ok ok :event (prin1-to-string event) :output_length (length safe-output))
      (funcall callback ok safe-output))))

(defun zettel-workspace--async-gh (label dir args callback)
  "Run `gh ARGS' asynchronously in DIR and call CALLBACK on completion.
LABEL, DIR and CALLBACK are those of `zettel-workspace--async-command', which
runs it.  Registered as an external boundary of its own, so a test of a
`gh' caller mocks the `gh' call it means."
  (zettel-workspace--async-command label dir (cons "gh" args) callback))

(defun zettel-workspace--signal-process (pid sig)
  "Send signal SIG to process PID (an external-state mutation).
This IS the external-boundary wrapper for `signal-process': tests must
mock this function via `cl-letf' rather than signal a real OS process
\(see AGENTS.md \"No External Processes or External State in Tests\")."
  (signal-process pid sig)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun zettel-workspace--executable-find (program)
  "Return the absolute path of PROGRAM on PATH, or nil when it is absent.
A PATH lookup is external state, so it is a boundary of its own and is
registered in `zettel-workspace--external-boundary-functions': a test decides
which programs the host has rather than inheriting the host's real PATH.
THE ONE PATH LOOKUP every module makes for a program it runs (the
clipboard readers, the composer's spellchecker)."
  (executable-find program)) ;; ALLOW-EXTERNAL-BOUNDARY

(defun zettel-workspace--make-process-git (name args sentinel)
  "Async git via `make-process'.
NAME is the process name (a string); ARGS is the git subcommand
argument list (no leading \"git\"); SENTINEL is the process sentinel.
Returns the live process so the caller can record / kill / inspect it.

This IS the external-boundary wrapper for `make-process'-style async
git invocations — distinct from `zettel-workspace--async-git', which uses
the older `start-process' API with a process-PUT callback.  Tests must
mock this function via `cl-letf' rather than spawn real git (see
AGENTS.md \"No External Processes or External State in Tests\").

`:connection-type \\='pipe' / `:noquery t' / `:buffer nil' are baked in
because every existing caller wants the same shape; if a future
caller needs different keywords, extend the signature rather than
introducing a sibling raw `make-process' site."
  (make-process ;; ALLOW-EXTERNAL-BOUNDARY
   :name name
   :command (cons "git" args)
   :connection-type 'pipe
   :noquery t
   :buffer nil
   :sentinel sentinel))

;;;; --- External-boundary registry -----------------------------------------
;;
;; Every function that wraps an external process or external-state side
;; effect MUST be listed here.  The test harness (`test-helpers.el')
;; installs unmocked-call guards on every entry at load time so any test
;; that fails to `cl-letf' over the wrapper fails LOUDLY rather than
;; silently shelling out to the real binary.
;;
;; **There is no automated backstop for missing wrappers.**  If you add
;; a raw `(shell-command-to-string ...)' / `(call-process ...)' /
;; `(start-process ...)' to production code without extracting it into
;; a wrapper, NOTHING — not the test harness, not the pre-commit hook,
;; not the registry — will catch you.  The agent's diligence on every
;; diff IS the enforcement.  Audit every change for raw subprocess
;; calls before committing; see AGENTS.md "No External Processes or
;; External State in Tests" for the explicit per-diff checklist.
;;
;; When adding a new wrapper:
;;   1. Define it in core.el (or the closest production file) — body
;;      must do nothing but invoke the external thing.
;;   2. Add its symbol here in the SAME commit.
;;   3. Update AGENTS.md "No External Processes or External State in
;;      Tests" if a new naming-convention class is introduced.

(defvar zettel-workspace--external-boundary-functions
  '(zettel-workspace--git-string
    zettel-workspace--git-string-quiet
    zettel-workspace--async-git
    zettel-workspace--gh-string-quiet
    zettel-workspace--early-git-string
    zettel-workspace--make-process-git
    zettel-workspace--async-gh
    zettel-workspace--async-command
    zettel-workspace--signal-process
    zettel-workspace--frontend-run-build-script
    zettel-workspace--frontend-file-mtime
    zettel-workspace--frontend-source-files
    zettel-workspace--frontend-artifact-exists-p
    zettel-workspace--frontend-probe-boot-claim
    zettel-workspace--frontend-spawn-daemon
    zettel-workspace--frontend-run-log-tail
    zettel-workspace--frontend-stdio-log-tail
    zettel-workspace--elisp-reload-load-file
    zettel-workspace--frontend-make-webview-buffer
    zettel-workspace--frontend-webview-execute-script-value
    zettel-workspace--frontend-webview-live-widget
    zettel-workspace--frontend-owned-widget
    zettel-workspace--frontend-widget-size
    zettel-workspace--frontend-resize-widget
    zettel-workspace--frontend-webview-reload-widget
    zettel-workspace--frontend-webview-navigate-widget
    zettel-workspace--frontend-webview-uri
    zettel-workspace--frontend-attach-hidden
    zettel-workspace--frontend-webview-process-id
    zettel-workspace--frontend-widget-view-window
    zettel-workspace--frontend-delete-dead-views
    zettel-workspace--image-call-process
    zettel-workspace--image-clipboard-selection
    zettel-workspace--executable-find
    zettel-workspace--spell-flyspell-on
    zettel-workspace--spell-run-hunspell
    zettel-workspace--prompt-summary-run
    zettel-workspace-connect--open-socket)
  "Symbols of every external-process or external-state-mutation wrapper.
Each MUST be mocked by tests that reach it via production code.  The
test harness installs guards so unmocked invocations fail loudly.

Maintainer rule: when adding a new external-boundary wrapper, you
MUST register it here in the same commit that introduces it.  There
is no static lint backstop — the agent's audit of every diff for
raw subprocess calls is the only enforcement.")

;; Lazily-populated debug accessor.  Originally a `defvar' whose default
;; value shelled out to git at module load time — that real-git call
;; fired during every test-suite run and violated AGENTS.md "No
;; External Processes or External State in Tests" before any test had
;; a chance to install a mock.  Now `nil' until first request via
;; `zettel-workspace-print-git-branch', which caches the result.
(defvar zettel-workspace-git-branch nil
  "Cached git branch active when `zettel-workspace-print-git-branch' was first
called.
Populated lazily on first call; remains nil until then.  Do not rely
on this being set at load time.")

(defun zettel-workspace-print-git-branch ()
  "Print the git branch that was active when zettel config was loaded.
Lazily computes and caches the value on first invocation."
  (interactive)
  (let ((cache-hit (not (null zettel-workspace-git-branch))))
    (unless zettel-workspace-git-branch
      (setq zettel-workspace-git-branch
            (zettel-workspace--git-string-quiet "rev-parse" "--abbrev-ref" "HEAD")))
    (zettel-workspace--log '(:zettel-workspace-central "process-wide logging and utility state") "print-git-branch: cache-hit={cache_hit} branch={branch}"
                      :cache_hit cache-hit :branch (prin1-to-string zettel-workspace-git-branch)))
  (message "zettel loaded on branch: %s" zettel-workspace-git-branch))

(defvar zettel-workspace--path-canonical-cache nil
  "A `let'-bound memo table for `zettel-workspace--path-canonical', or nil.

nil — the default everywhere — means NO memoization: every call asks the
filesystem, which is the only honest answer for a path that may have moved
since it was last resolved.

A caller that is about to resolve the SAME handful of paths hundreds of
times inside one uninterruptible operation binds a fresh hash table here
for exactly the length of that operation.  `file-truename' is a syscall per
path component, and resolving a daemon path to a workspace name scans every
live workspace and canonicalizes each one's `:project-dir'
(`zettel-workspace--ws-dir-owner'), so a connect snapshot that resolves R
records
against W workspaces costs R*W of them.

The table is per-operation and never global: a retained cache would outlive
the no-yield guarantee that makes it correct and start answering with a
path's history instead of its state.")

(defun zettel-workspace--path-canonical (path)
  "Return a canonical, stable string for PATH suitable for hashing.
Expands tildes and symlinks via `file-truename', then strips any
trailing slash via `directory-file-name' so that the same directory
always produces the same hash.

Memoized through `zettel-workspace--path-canonical-cache' when a caller has
bound
one; see that variable for the scope a memo is valid in."
  (if (null zettel-workspace--path-canonical-cache)
      (directory-file-name (file-truename path))
    (or (gethash path zettel-workspace--path-canonical-cache)
        (puthash path (directory-file-name (file-truename path))
                 zettel-workspace--path-canonical-cache))))

(defun zettel-workspace--workspace-dir-hash ()
  "Return the directory hash of the current workspace, or nil.
The hash is md5hex of the canonical project root from the workspace hashmap,
truncated to `zettel-workspace-workspace-dir-hash-length'.  It identifies a
DIRECTORY, not a workspace: a record's `workspace_id' is the daemon-minted
id (`zettel-workspace--ws-daemon-log-id').
Returns nil when no workspace has a registered `:project-dir' — callers are
expected to only invoke this from contexts where a workspace is active."
  (let* ((ws (zettel-workspace--ws-current-name))
         (root (ignore-errors (zettel-workspace--ws-dir ws)))
         (hash (when root
               (substring (md5 (zettel-workspace--path-canonical root))
                          0 zettel-workspace-workspace-dir-hash-length))))
    (zettel-workspace--log-verbose ws "workspace-dir-hash: ws={ws} root={root} hash={hash}" :ws ws :root root :hash hash)
    hash))

;;; Workspace state management
;;
;; The `zettel-workspace--workspaces' hash table, its accessors
;; (`--ws-get'/`--ws-put'/`--ws-del'), the liveness predicates
;; (`--ws-live-p'/`--live-ws-names'), and the runtime-keys constant
;; were extracted into `workspace.el' during the render-state
;; unification refactor.  `workspace.el' is now the sole owner of
;; that hash and exposes the wrapper API every other file uses; see
;; AGENTS.md ("Workspace state encapsulation") for the contract.
;;
;; Two helpers in this file (`--ws-dir-hash-cached' and
;; `--format-ws-metadata' above) still `gethash' / `puthash' on the
;; var directly.  They are core logging primitives — wrapping them
;; via `--ws-get'/`--ws-put' would create a logging-to-workspace
;; cycle because `--ws-put' itself calls `--do-log' on stub-create.
;; Treat these as part of the encapsulation boundary (they live
;; immediately upstream of the wrapper API rather than downstream).

(declare-function zettel-workspace-host--live "host" (ws))
(declare-function zettel-workspace-host-session-id "host" (ws))

(defun zettel-workspace--ws-observed-zettel-session-id (ws)
  "Return the daemon session id in WS's latest host push, or nil.
The id is read at record construction time and never persisted as Emacs state.
Nil is valid before a host push and for a workspace with no session."
  (when (fboundp 'zettel-workspace-host-session-id)
    (zettel-workspace-host-session-id ws)))

(defun zettel-workspace--ws-observed-claude-session-id (ws)
  "Return the vendor conversation uuid WS's session is CURRENTLY on, or nil.

FOR OBSERVABILITY ONLY, and read straight off the last `HostWorkspace'
the daemon pushed rather than from anything Emacs remembers.  Emacs holds
no durable copy of this value and must never acquire one: a persisted
vendor uuid made Emacs a second authority on which conversation a workspace
owns, and when its copy went stale five workspaces opened fresh
conversations over intact transcripts.  The daemon owns that question now.

The value is `HostSessionLive.claude.session_id', which the host stream
already decodes and `host.el' already stores; it is UNSET while no vendor
conversation exists yet, which the oneof allows on exactly this message.

Nil is a normal answer — before the first pushed frame, for a workspace
whose session is not live, and for one whose vendor conversation has not
started.  An unattributed log record is ACCEPTED by the daemon; a
misattributed one is what gets rejected, so guessing here would be strictly
worse than saying nothing.

Never enters the logger: JSON record construction calls this while the
logging stack is already active, and instrumenting it would recursively
construct another workspace record."
  (when (fboundp 'zettel-workspace-host--live)
    (let ((vendor (plist-get (zettel-workspace-host--live ws) :vendor-info)))
      (when (eq (plist-get vendor :arm) :claude)
        (let ((id (plist-get (plist-get vendor :value) :session-id)))
          ;; An EMPTY id is the vendor naming nothing, so it is answered as the
          ;; "not yet" it is.  Anything else is handed on unexamined: a
          ;; malformed identity is the record builder's invariant violation to
          ;; raise, and screening it here would hide it.
          (if (equal id "") nil id))))))

(defvar-local zettel-workspace--owning-workspace nil
  "Workspace name that owns this agent session.
Set when the user sends a message; used to correctly target workspace
state changes regardless of which persp the buffer drifts into.")
(put 'zettel-workspace--owning-workspace 'permanent-local t)

(defun zettel-workspace--buffer-owner (buf)
  "Return the workspace name that owns BUF, or nil.
Reads the permanent-local `zettel-workspace--owning-workspace'.  Returns nil
for a nil or dead BUF, so callers need not guard liveness themselves."
  (and (buffer-live-p buf)
       (buffer-local-value 'zettel-workspace--owning-workspace buf)))

(defun zettel-workspace--foreign-owned-buffer-p (buf ws)
  "Return non-nil if BUF is an agent buffer owned by a workspace other than WS.
A buffer is foreign-owned when its owner (see `zettel-workspace--buffer-owner')
is a non-nil name unequal to WS.  Buffers with no owner (nil) — e.g. magit,
file, or other non-agent buffers that persp-mode swept into a perspective
or window — are NOT foreign and stay eligible for teardown.  Guards against
persp-mode drifting another workspace's live agent panel into this persp,
which would otherwise kill that workspace's session along with WS's own."
  (let ((owner (zettel-workspace--buffer-owner buf)))
    (and owner (not (equal owner ws)))))

;;; Buffer naming and predicates

;; The input buffer uses the "agent-panel-input-" prefix to distinguish
;; it from other Zettel utility buffers (e.g. *zettel-workspace-dump*,
;; *zettel-workspace-log-bug*).  The webview buffer lives in its own
;; "agent-frontend-" namespace (see `zettel-workspace--frontend-buffer-re'
;; below).  Each workspace also has an in-memory "-log" buffer, whose
;; ownership is set through `zettel-workspace--create-buffer'.

(defconst zettel-workspace--input-buffer-re
  "^\\*agent-panel-input-[[:alnum:]_-]+\\( [^*]*\\)?\\*$"
  "Regexp matching agent input buffer names.
For example, *agent-panel-input-my-workspace*.

The OPTIONAL trailing segment is the workspace's display title
\(`zettel-workspace-host-display-title'), which host.el appends to the name
when the daemon pushes `naming' — titles name the buffers (fanout §7).
It is separated by a space, which the workspace-identity segment can
never contain, so the identity stays recoverable
\(`zettel-workspace--extract-panel-id') and a titled buffer is still an agent
panel everywhere the predicates ask.")

(defconst zettel-workspace--workspace-log-buffer-re "^\\*agent-panel-log-[[:alnum:]_-]+\\*$"
  "Regexp matching workspace-owned live log buffers.
For example, *agent-panel-log-my-workspace*.")

(defconst zettel-workspace--frontend-buffer-re "^\\*agent-frontend-[[:alnum:]_-]+\\*$"
  "Regexp matching gui webview buffer names (e.g. *agent-frontend-my-workspace*).
Mirrors `zettel-workspace-frontend-buffer-name-format'.  Kept as its own
namespace rather than folded into `zettel-workspace--input-buffer-re' because
the two buffers are named by entirely different schemes
\(\"agent-panel-input-\" vs \"agent-frontend-\"); predicates that need
both — `zettel-workspace--agent-panel-buffer-p' and
`zettel-workspace--agent-view-buffer-name-p' — OR the two regexes together
rather than matching either name against one shared pattern.")

(defun zettel-workspace--sanitize-ws-name (name)
  "Return NAME with unsafe characters replaced by underscores.
Keeps alphanumerics, hyphens, and underscores.  Returns nil for nil NAME."
  (when name
    (replace-regexp-in-string zettel-workspace-ws-name-allowed-chars-re "_" name)))

(defun zettel-workspace--buffer-name (&optional suffix ws)
  "Return a workspace-specific buffer name.
The result is like *agent-panel-WS* or *agent-panel-input-WS*.
SUFFIX, if provided, is inserted before the workspace name (e.g. \"-input\").
WS, if provided, is the workspace name; otherwise uses the current workspace.
Signals an error when the resolved workspace name is nil or empty — an
empty id produces a degenerate name like *agent-panel-input-*, which
fails to match `zettel-workspace--input-buffer-re' (it requires at least one
character after the \"-input-\" segment), causing `zettel-workspace--sync-panels'
to delete the input panel as orphaned."
  (let* ((ws-name (or ws (zettel-workspace--ws-current-name)))
         (safe (zettel-workspace--sanitize-ws-name ws-name)))
    (when (or (null safe) (string-empty-p safe))
      (zettel-workspace--log ws-name
                        "buffer-name: FAILED suffix={suffix} ws={ws} sanitized={sanitized} reason=empty-workspace-name"
                        :suffix (prin1-to-string suffix) :ws (prin1-to-string ws-name) :sanitized (prin1-to-string safe))
      (error "zettel-workspace--buffer-name: empty workspace name (ws=%S, +workspace-current-name=%S, sanitized=%S)"
             ws (zettel-workspace--ws-current-name) safe))
    (let ((name (format zettel-workspace-panel-buffer-name-format (or suffix "") safe)))
      ;; Silent when the log sink is resolving its own buffer: instrumenting
      ;; that path makes every workspace-scoped record emit a second record.
      (unless zettel-workspace--log-sink-reentrant
        (zettel-workspace--log-verbose ws-name "buffer-name: suffix={suffix} ws={ws} name={name}" :suffix suffix :ws ws-name :name name))
      name)))

(defun zettel-workspace--input-buffer-name (ws title)
  "Return WS's input buffer name carrying TITLE.
The canonical name (`zettel-workspace--buffer-name') with TITLE appended after
a space, so `zettel-workspace--input-buffer-re' still matches it and the
identity segment is still the first thing after the prefix.  TITLE equal
to WS is the daemon's not-yet-derived fallback and adds nothing, so it
yields the bare canonical name; asterisks are dropped from TITLE because
they are the name form's own delimiter.

The webview buffer is deliberately NOT titled this way: its name is a
LOOKUP KEY (`zettel-workspace--frontend-webview-buffer-name'), derived from the
workspace name by callers that never saw the title."
  (let ((base (zettel-workspace--buffer-name "-input" ws))
        (clean (and (stringp title)
                    (string-trim (replace-regexp-in-string "[*\n]" "" title)))))
    (if (or (null clean) (string-empty-p clean) (equal clean ws))
        base
      (concat (substring base 0 (1- (length base))) " " clean "*"))))

(defun zettel-workspace--create-buffer (ws &optional suffix)
  "Create a workspace-owned buffer for WS and return it.
SUFFIX is passed to `zettel-workspace--buffer-name' to select the buffer's
role: nil for the bare *agent-panel-WS* form, \"-input\" for the input
buffer (*agent-panel-input-WS*) — the input buffer is the only one any
current caller creates through this path.

Single entry point for every workspace-owned buffer.  Derives the
canonical name, sets `zettel-workspace--owning-workspace' buffer-locally
(permanent-local so it survives subsequent major-mode activation), and
registers the buffer with WS's perspective so it appears in
`+workspace-buffer-list' and related listings.

Idempotent — `get-buffer-create' returns an existing buffer of the
same name, and `persp-add-buffer' internally no-ops when the buffer is
already in the perspective.  Skips persp attachment when WS is nil or
no perspective named WS exists (e.g. early in session startup).

Do not instrument this helper through the logging ladder: the workspace
log sink calls it while servicing every workspace-scoped log line, so a
log here would recursively create and append log lines."
  (let ((buf (get-buffer-create (zettel-workspace--buffer-name suffix ws))))
    (with-current-buffer buf
      (setq-local zettel-workspace--owning-workspace ws))
    (when ws
      (when-let ((persp (zettel-workspace--ws-resolve-persp ws)))
        (zettel-workspace--ws-add-buffer buf persp nil)))
    buf))

(defun zettel-workspace--agent-panel-buffer-p (&optional buf)
  "Return non-nil if BUF (default: current buffer) is an zettel buffer.
Matches the input composer, webview, and workspace-owned live log buffer."
  (let ((name (buffer-name (or buf (current-buffer)))))
    (or (string-match-p zettel-workspace--input-buffer-re name)
        (string-match-p zettel-workspace--workspace-log-buffer-re name)
        (string-match-p zettel-workspace--frontend-buffer-re name))))

(defun zettel-workspace--agent-view-buffer-name-p (name)
  "Return non-nil when NAME is the buffer a workspace SHOWS its agent in.
Now that the vterm frontend is gone, that is simply the webview buffer —
the only place a workspace renders its agent — so this collapses to
`zettel-workspace--frontend-buffer-re' alone.  Kept as its own named predicate
(rather than inlining the regex at call sites) so callers ask the
semantic RENDERING question — \"where does the user watch this agent\"
— instead of matching a regex directly.

Takes a NAME rather than a buffer because both callers need it that way —
one walks live buffers, the other walks a saved `window-state-get' tree,
where buffers survive only as their names.  The input panel is excluded
for the same reason it always was: a saved layout holding only the input
panel is not a workspace showing its agent."
  (and (stringp name)
       (string-match-p zettel-workspace--frontend-buffer-re name)))

(defun zettel-workspace--agent-view-buffer-p (&optional buf)
  "Return non-nil if BUF (default: current buffer) is a workspace's agent view.
Buffer-shaped form of `zettel-workspace--agent-view-buffer-name-p'."
  (zettel-workspace--agent-view-buffer-name-p
   (buffer-name (or buf (current-buffer)))))

(defun zettel-workspace--agent-input-buffer-name-p (name)
  "Return non-nil when NAME is a workspace's agent INPUT composer buffer.
The companion of `zettel-workspace--agent-view-buffer-name-p': the two together
are the pair the owner calls a workspace's zettel PANELS (the webapp
panel and the input window), and the tab bar's full-vs-partial extent
asks for both.

Takes a NAME rather than a buffer for the same reason the view predicate
does — one caller walks live buffers, the other a saved
`window-state-get' tree, where buffers survive only as their names."
  (and (stringp name)
       (string-match-p zettel-workspace--input-buffer-re name)))

(defun zettel-workspace--agent-input-buffer-p (&optional buf)
  "Return non-nil if BUF (default: current buffer) is an agent input composer.
Buffer-shaped form of `zettel-workspace--agent-input-buffer-name-p'."
  (zettel-workspace--agent-input-buffer-name-p
   (buffer-name (or buf (current-buffer)))))

(defun zettel-workspace--non-user-buffer-p (buf)
  "Return non-nil if BUF is not a user-facing buffer.
Matches agent panel buffers, minibuffers, and dead/nil buffers.
BUF may be a buffer object or a name string."
  (let* ((b (if (stringp buf) (get-buffer buf) buf))
         (name (and b (buffer-name b))))
    (or (not name)
        (zettel-workspace--agent-panel-buffer-p b)
        (string-match-p "^ \\*Minibuf" name))))

;;; Buffer background color
;;
;; Moved here from the now-deleted overlay.el, which otherwise existed
;; only for the vterm hide-overlay / font-scale / color-advice machinery.
;; This survives because `zettel-workspace-input-mode' (input.el) calls
;; `zettel-workspace--set-buffer-background' to tint the input composer, and
;; minibuffer-ground.el to tint the minibuffer and echo area alike.

(defun zettel-workspace--set-buffer-background (color)
  "Set default and fringe background to COLOR in the current buffer.
COLOR is any Emacs color spec, e.g. a #rrggbb hex string.  Return the
two remapping cookies, for `face-remap-remove-relative' to take back."
  (list (face-remap-add-relative 'default :background color)
        (face-remap-add-relative 'fringe :background color)))

(declare-function face-remap-remove-relative "face-remap" (cookie))

(defun zettel-workspace--ground-swap (scope event painted color paint)
  "Return the current buffer's (COLOR . COOKIES) record once painted COLOR.
PAINTED is the record of the buffer's last paint, or nil.  A buffer
already painted COLOR keeps PAINTED as it is and nothing is logged.
Otherwise PAINTED's remaps are taken back FIRST, so no paint ever stacks
on another, PAINT is called with COLOR to add the new remaps and return
their cookies, and EVENT is logged under SCOPE with the buffer, the new
color and the one it replaced.  The caller stores the returned record in
its own buffer-local variable: each painter owns its remaps alone."
  (if (equal (car painted) color)
      painted
    ;; EVENT heads the message as a named value: the template stays one
    ;; literal, so every paint is one site, told apart by its `event' field.
    (zettel-workspace--log scope "{event} buffer={buffer} color={color} from={from}"
                     :event event :buffer (buffer-name) :color color
                     :from (prin1-to-string (car painted)))
    (mapc #'face-remap-remove-relative (cdr painted))
    (cons color (funcall paint color))))

;;; Harness-injected (meta) prompt spans
;;
;; Some prompts Zettel sends carry text the USER never typed: the
;; autonomous-execution preamble, the one-shot wrap-up gate (worktree.el),
;; and the on-demand read-directive pointing at the metaprompt file
;; (input.el).  The agent must receive all of it verbatim, but a human
;; reading the conversation wants only their own words back.
;;
;; So each injected span is bracketed with inert HTML-comment markers at
;; the point it is composed.  The markers are the ONE source of truth for
;; "this text is harness-injected": the gui frontend (webapp) hides marked
;; spans from the user-turn bubble so the human only ever sees their own
;; words.

(defconst zettel-workspace--meta-open "<!--zettel:meta-->"
  "Opening marker bracketing a harness-injected span of a sent prompt.
Paired with `zettel-workspace--meta-close'.  Kept in sync with the webapp's
`META_OPEN' (webapp/src/meta.ts).")

(defconst zettel-workspace--meta-close "<!--/zettel:meta-->"
  "Closing marker bracketing a harness-injected span of a sent prompt.
Paired with `zettel-workspace--meta-open'.")

(defun zettel-workspace--meta-wrap (text)
  "Bracket TEXT as a harness-injected span with the meta markers.
TEXT reaches the agent verbatim; the markers only tell a frontend that
the span was injected rather than typed by the user."
  (concat zettel-workspace--meta-open text zettel-workspace--meta-close))

;;; Workspace helpers

(defun zettel-workspace--current-ws-p (ws)
  "Return non-nil when WS is the currently active workspace name.

NO WORKSPACE SELECTED IS AN ANSWER, NOT AN ERROR.
`zettel-workspace--ws-current-name' documents nil as a legal return — persp-mode
unloaded, or startup before the workspace system is ready — and nil is
simply not WS.  `string=' would signal `wrong-type-argument' on it, and
this predicate is read from the finish-edge reactions, where a signal
would abort the remaining reactions for that edge."
  (let ((current (zettel-workspace--ws-current-name)))
    (and (stringp ws) (stringp current) (string= ws current))))

;;;; ---- Heartbeat assertion ----
;;
;; `--cancel-all-timers' runs at the TOP of this file, and the timers it
;; clears are re-armed only by their owner files.  A hot-load of a set that
;; contains core.el but not all four owners therefore leaves the module with
;; no heartbeat at all: the 1Hz `zettel-workspace--update-all-workspace-states'
;; tick that repaints the tab bar is gone, and the tabs freeze.
;;
;; The assertion below closes that hole from the core side, so even a BARE
;; core.el load self-heals.  It is deliberately loud: a re-arm here means
;; something upstream stranded a timer, and that is worth a WARNING on the
;; record even though the state is repaired.

(defvar zettel-workspace--heartbeat-assert-deferral-timer nil
  "Idle timer holding a deferred `zettel-workspace--assert-heartbeat-armed' run, or
nil.
Set by `zettel-workspace--assert-heartbeat-armed-when-owners-load' when the
owner files have not been loaded yet.  Held OUTSIDE `zettel-workspace--timers'
on purpose: it must survive the very `--cancel-all-timers' whose fallout
it exists to check for.")

(defcustom zettel-workspace-heartbeat-assert-defer-delay 1.0
  "Idle seconds to wait before re-checking the timer contract on a cold load.
Only used when core.el is loaded before its timer owners, which is the
normal cold-boot order: config.el loads core.el first, then status.el
and autosave.el."
  :type 'number
  :group 'zettel-workspace)

(defun zettel-workspace--assert-heartbeat-armed ()
  "Verify every key in `zettel-workspace--required-timer-keys' has a live timer.

Any key found un-armed is re-armed by calling its owner's arm function,
and the strand is reported naming the key, the arm function, and whether
the re-arm took.  A key whose owner has not been loaded (its arm function
is not `fboundp') cannot be re-armed and is reported as unavailable rather
than silently passed over.

Severity splits on whether the condition PERSISTED.  A strand that heals
is self-correcting bookkeeping, not a fault, so `outcome=stranded' and
`outcome=rearmed' are recorded at `zettel-workspace--info': fully on the durable
record, with the same key and arm-fn detail, but without a `WARNING:' tag
that would train the reader to ignore warnings.  The two outcomes that
OUTLIVE the check — `outcome=rearm-failed' (the arm function ran and the
key is still un-armed) and `outcome=unavailable' (nothing can re-arm it at
all) — stay at `zettel-workspace--warn'.

Returns a plist:
  :armed        keys that were already armed
  :rearmed      keys that were stranded and are now armed again
  :failed       keys whose arm function ran but left the key un-armed
  :unavailable  keys whose owner file is not loaded
  :paused       keys the lid-closed quiet state paused
                (`zettel-workspace--quiet-paused-timer-keys'), left as they are

Quiet when every key is armed: the only output in that case is a verbose
log line."
  (let ((armed nil) (rearmed nil) (failed nil) (unavailable nil) (paused nil))
    (dolist (entry zettel-workspace--required-timer-keys)
      (let ((key (car entry))
            (arm-fn (cdr entry)))
        (cond
         ((zettel-workspace--timer-armed-p key)
          (push key armed))
         ((memq key zettel-workspace--quiet-paused-timer-keys)
          (push key paused))
         ((not (fboundp arm-fn))
          (push key unavailable)
          (zettel-workspace--warn
           '(:zettel-workspace-central "process-wide logging and utility state")
           "assert-heartbeat-armed: key={key} outcome=unavailable arm-fn={arm_fn} reason=owner-not-loaded"
           :key key :arm_fn arm-fn))
         (t
          (zettel-workspace--info
           '(:zettel-workspace-central "process-wide logging and utility state")
           "assert-heartbeat-armed: key={key} outcome=stranded arm-fn={arm_fn} action=re-arming"
           :key key :arm_fn arm-fn)
          (funcall arm-fn)
          (if (zettel-workspace--timer-armed-p key)
              (progn
                (push key rearmed)
                (zettel-workspace--info
                 '(:zettel-workspace-central "process-wide logging and utility state")
                 "assert-heartbeat-armed: key={key} outcome=rearmed arm-fn={arm_fn}" :key key :arm_fn arm-fn))
            (push key failed)
            (zettel-workspace--warn
             '(:zettel-workspace-central "process-wide logging and utility state")
             "assert-heartbeat-armed: key={key} outcome=rearm-failed arm-fn={arm_fn}"
             :key key :arm_fn arm-fn))))))
    (let ((result (list :armed (nreverse armed)
                        :rearmed (nreverse rearmed)
                        :failed (nreverse failed)
                        :unavailable (nreverse unavailable)
                        :paused (nreverse paused))))
      (zettel-workspace--log-verbose
       '(:zettel-workspace-central "process-wide logging and utility state")
       "assert-heartbeat-armed: armed={armed} rearmed={rearmed} failed={failed} unavailable={unavailable}"
       :armed (length (plist-get result :armed))
       :rearmed (length (plist-get result :rearmed))
       :failed (length (plist-get result :failed))
       :unavailable (length (plist-get result :unavailable)))
      result)))

(defun zettel-workspace--heartbeat-arm-functions-available-p ()
  "Return non-nil when every owner's arm function is defined.
False during a COLD load, where core.el is evaluated before the four
owner files that define the arm functions."
  (let ((all t))
    (dolist (entry zettel-workspace--required-timer-keys)
      (unless (fboundp (cdr entry))
        (setq all nil)))
    all))

(defun zettel-workspace--assert-heartbeat-armed-when-owners-load ()
  "Run the timer-contract assertion, deferring it if the owners are absent.

This is core.el's load-time entry point.  Two cases, and the distinction
is the whole point:

- Every arm function is already defined, which is what a hot-load of
  core.el into a RUNNING Emacs looks like.  The check runs immediately, so
  the bare core.el load repairs the heartbeat its own `--cancel-all-timers'
  just cleared.
- Some arm function is undefined, which is what a COLD load looks like:
  config.el loads core.el first and the owners afterwards.  Asserting now
  would report four bogus strands, so the check is deferred onto an idle
  timer that fires once the load has settled.  Under `noninteractive' the
  idle timer never fires, which is correct — a batch run has no heartbeat
  to keep alive.

Returns `:checked' with the assertion result consed on, or `:deferred'."
  (when (timerp zettel-workspace--heartbeat-assert-deferral-timer)
    (cancel-timer zettel-workspace--heartbeat-assert-deferral-timer)
    (setq zettel-workspace--heartbeat-assert-deferral-timer nil))
  (if (zettel-workspace--heartbeat-arm-functions-available-p)
      (cons :checked (zettel-workspace--assert-heartbeat-armed))
    (setq zettel-workspace--heartbeat-assert-deferral-timer
          (run-with-idle-timer zettel-workspace-heartbeat-assert-defer-delay nil
                               #'zettel-workspace--assert-heartbeat-armed))
    (zettel-workspace--log
     '(:zettel-workspace-central "process-wide logging and utility state")
     "assert-heartbeat-armed: outcome=deferred reason=owners-not-loaded delay={delay} timer={timer}"
     :delay zettel-workspace-heartbeat-assert-defer-delay
     :timer (prin1-to-string zettel-workspace--heartbeat-assert-deferral-timer))
    :deferred))

;;;; ---- Feed text zoom keys ------------------------------------------------

(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))

(defconst zettel-workspace-feed-zoom-keys
  '(("C-+" . zettel-workspace-feed-text-scale-increase)
    ("C-=" . zettel-workspace-feed-text-scale-increase)
    ("C--" . zettel-workspace-feed-text-scale-decrease))
  "The feed text zoom chords and the commands they run.
`C-=' zooms in as `C-+' does: Doom pairs it with `C--' as its own
text-scale increase, so the composer keeps that pairing for the feed.")

(defun zettel-workspace-bind-feed-zoom-keys (map)
  "Bind the feed text zoom chords in MAP and in each of its Evil state maps.
Doom binds `C-+', `C-=' and `C--' in `evil-normal-state-map', and an Evil state
map outranks any major or minor mode map, so a plain binding in MAP alone
never fires (observed 2026-10-06: the composer resolved `C-+' to
`doom/reset-font-size').  Planting the chords in MAP's own state maps
makes them win in every state; the plain binding keeps them observable
under `emacs -Q', where Evil is absent."
  (dolist (binding zettel-workspace-feed-zoom-keys)
    (define-key map (kbd (car binding)) (cdr binding)))
  (when (fboundp 'evil-define-key*)
    (dolist (state '(normal motion visual insert emacs))
      (dolist (binding zettel-workspace-feed-zoom-keys)
        (evil-define-key* state map (kbd (car binding)) (cdr binding))))))

;;;; ---- Faces a reload re-specs --------------------------------------------

;; A `defface' keeps a face's FIRST spec when its file is loaded again, so a
;; reload that changes the spec leaves the live face as the first load made
;; it (owner report, 2026-10-17: two greens in one tab, after a tab color
;; moved).  `zettel-workspace-defface' states the spec again as the face's default
;; on every load, so the live face equals the source by construction; a
;; user's own customization still wins over a default spec.

(defun zettel-workspace-defface (face spec doc &rest args)
  "Define FACE as `defface' does, re-stating SPEC as its default on each load.
DOC and ARGS are `defface''s, which expands to `custom-declare-face' with
the same arguments.  A function rather than a macro, so a file calling it
byte-compiles on its own.  Returns FACE."
  (apply #'custom-declare-face face spec doc args)
  (face-spec-set face spec 'face-defface-spec)
  face)

;;;; ---- Keymaps a reload rebuilds ------------------------------------------

;; A keymap built inside `(defvar MAP (let ...))' is built ONCE per Emacs:
;; `defvar' skips its initializer when MAP is already bound, so a hot reload
;; leaves the live keymap as the FIRST load built it and every chord added
;; since is silently absent (observed 2026-10-11: `M-0' still ran Doom's
;; `+workspace/switch-to-final' after the module that binds it reloaded).
;; Refilling the map IN PLACE on every load makes the live map equal the
;; source by construction.  In place rather than a new keymap, because
;; `minor-mode-map-alist' and every buffer's `use-local-map' hold the keymap
;; OBJECT, not the variable.

(defun zettel-workspace-refill-keymap (map fill)
  "Empty MAP in place, keeping its parent, then call FILL with MAP.
Called at load time beside `(defvar MAP (make-sparse-keymap))', so every
load, reloads included, rebuilds MAP from the source FILL is.  A binding
removed from FILL is gone after the reload, not lingering from an earlier
load.  Returns MAP."
  (cl-assert (keymapp map) nil "zettel-workspace-refill-keymap: not a keymap: %S" map)
  (let ((parent (keymap-parent map)))
    (setcdr map nil)
    (set-keymap-parent map parent))
  (funcall fill map)
  map)

(zettel-workspace--assert-heartbeat-armed-when-owners-load)
