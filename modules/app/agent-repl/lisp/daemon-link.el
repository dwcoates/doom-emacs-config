;;; daemon-link.el --- the daemon connection's lifecycle -*- lexical-binding: t; -*-

;;; Commentary:

;; ONE PROCESS, ONE LINK.  Emacs is the daemon's singular client
;; multiplexer: it holds exactly one `WatchDaemon' stream, and every
;; per-workspace stream rides the same connection.  This file owns that
;; connection's whole life — opening it, watching it die, reconnecting,
;; and carrying the blue-green handover — and NOTHING else.  It never
;; issues Register, Select or any workspace verb; host.el, roster.el and
;; verbs.el do that, hanging off the hooks below.
;;
;; THE HOOKS ARE THE SEAM.  Consumers register on:
;;
;;   `agent-repl-link-no-daemon-functions'  no daemon.addr — cold start
;;   `agent-repl-link-up-functions' (CONN)  a link stands
;;   `agent-repl-link-down-functions' (CONN) the link went down (planned or not)
;;   `agent-repl-link-handover-functions' (OLD NEW)  a successor is up
;;   `agent-repl-link-drain-functions' (DRAIN)  the drain schedule moved
;;   `agent-repl-link-promote-functions' (OLD NEW)  the successor took over
;;
;; THE HANDOVER, from this file's seat.  `shutdown_announced' WITH an
;; address means a successor daemon is already listening: Emacs DUAL
;; ATTACHES — a second connection with its own `WatchDaemon', while the
;; old one is KEPT, because each workspace keeps being served by whichever
;; daemon still owns it.  host.el then adopts each workspace as the old
;; daemon releases it.  When the old daemon finally drops its own stream,
;; the successor is PROMOTED silently: no down hooks and no up hooks fire,
;; because nothing was lost — every workspace was already adopted.  The
;; old stream's end and the successor's acceptance ride two processes, so
;; Emacs may read them in either order; an end read FIRST waits for the
;; acceptance, which then runs the handover hooks and promotes at once.
;; Either order is the same handover, never a link that went down.
;;
;; `shutdown_announced' WITHOUT an address is a PLAIN BOUNCE: no successor
;; exists, so there is nothing to attach to and the only correct behavior
;; is to wait the announced outage out.  The announcement carries
;; `minted_at_ms' and `expected_outage_ms' precisely so a LATE receiver
;; shortens its quiet window instead of restarting it; the reconnect loop
;; polls nothing until that instant passes.
;;
;; ACCEPTANCE, NEVER A SPAWN.  A link is up when the daemon ACCEPTED its
;; `WatchDaemon' subscription, and not a moment earlier.  Spawning a curl
;; against an address that names a corpse succeeds; only acceptance proves
;; a daemon is there.  So `agent-repl-link--open' returns as soon as the
;; transport exists, but the connection sits PENDING: the primary is marked
;; up, the indicator refreshed and `agent-repl-link-up-functions' run only
;; on acceptance.  A pending stream that dies goes straight to the
;; reconnect loop and fires NO down hooks, because it was never up.  The
;; successor is the same story: it becomes adoptable — `agent-repl-link-
;; successor' answers it, and the handover hooks run — only once ITS
;; `WatchDaemon' was accepted.
;;
;; THE ACCEPTANCE IS THE STREAM'S ELISP VERDICT, its first frame, never the
;; response headers.  A daemon decides each Emacs stream as it connects:
;; `elisp_current' says this Emacs runs the checkout's elisp, and accepts
;; the link; `reload_elisp' says it runs older elisp, and the daemon ends
;; the stream after it.  Emacs then reloads and dials the same role again,
;; stating the build it loaded; a redial that signals still releases the
;; dial into the reconnect loop, at ERROR.  Until a verdict accepts a link, nothing
;; opens a stream or makes a call to its daemon, so a daemon whose contract
;; is newer than the loaded elisp is never decoded by that elisp: on
;; 2026-11-20 a successor's roster was refused as a contract breach for 14
;; minutes, because Emacs linked to it before it reloaded.
;;
;; NO SLEEPS ANYWHERE.  Every wait in this file is a timer, and every
;; timer's function is a named `defun' a test can call directly.

;;; Code:

;; Every log call is a log-site macro (log-site.el), needed where this
;; file is expanded; config.el loads it first.
(require 'log-site)

(require 'cl-lib)
(require 'subr-x)

;; frontend.el loads after this file; the gate is resolved at call time.
(declare-function agent-repl--frontend-link-refused-p "frontend" (operation))
(declare-function agent-repl--now-unix-ms "agent-repl-core" ())
(declare-function agent-repl-thread-requested "threads" ())
(declare-function agent-repl-host-notification-clicked "host" (ref))
(declare-function agent-repl-host-select-requested "host" (ref &optional narrow-keys))
(declare-function agent-repl-host-evaluate "host" (conn request))
(declare-function agent-repl-verbs-project-created "verbs" (ref))
(declare-function agent-repl-verbs-add-repository-requested "verbs" ())
(declare-function agent-repl-persistent-wifi-handle "persistent-wifi" (state))

(declare-function agent-repl-connect-read-daemon-addr "connect" ())
(declare-function agent-repl-connect-open "connect" (address))
(declare-function agent-repl-connect-close "connect" (conn))
(declare-function agent-repl-connect-connection-address "connect" (conn))
(declare-function agent-repl-connect-connection-at-p "connect" (conn address))
(declare-function agent-repl-connect-connection-alive-p "connect" (conn))
(declare-function agent-repl-connect-connection-streams "connect" (conn))
(declare-function agent-repl-connect-failure-message "connect" (detail))
(declare-function agent-repl-rpc-watch-daemon "rpc" (conn on-push on-close &optional on-open))
(declare-function agent-repl-mutation-progress-handle "mutation-progress" (progress))
(declare-function agent-repl-elisp-reload-handle "elisp-build" (reload &optional on-done))
(declare-function agent-repl-elisp-build "elisp-build" ())
(declare-function agent-repl-webhost-reload-onto "webhost" (build))

;;;; ---- Customization ----

(defcustom agent-repl-link-reconnect-interval-seconds 1.0
  "Seconds between the first reconnect attempts after the link dies.
The poll is a `daemon.addr' read plus one connection attempt, so a short
interval costs nothing while the daemon is coming back; it backs off to
`agent-repl-link-reconnect-max-interval-seconds' when it does not."
  :type 'number
  :group 'agent-repl)

(defcustom agent-repl-link-reconnect-max-interval-seconds 5.0
  "Ceiling the reconnect poll backs off to.
A daemon that is gone for good must not be polled at 1 Hz forever, and a
daemon that comes back is discovered within this bound."
  :type 'number
  :group 'agent-repl)

;;;; ---- Hooks ----

(defvar agent-repl-link-no-daemon-functions nil
  "Functions run with no arguments when `daemon.addr' names no daemon.
An ABSENT address file is the legal no-daemon state, not an error: the
cold start (daemon.el) hangs here and builds and starts one.")

(defvar agent-repl-link-up-functions nil
  "Functions run with the CONNECTION once a `WatchDaemon' stream is ACCEPTED.
Runs on the first connect and after every reconnect — host.el
re-registers and re-subscribes its workspaces, roster.el re-subscribes.
Keyed on the stream's acceptance (its HTTP 200 header block), never on the
spawn: a connection to a dead address spawns fine and would send the whole
fleet's registrations into a void.  It does NOT run for a handover
promotion: nothing was lost there.")

(defvar agent-repl-link-down-functions nil
  "Functions run with the CONNECTION when the link goes down.
A client-side cancel is not a death and never reaches here, nor does the
old daemon's stream closing after a handover (that is a promotion).  A
daemon that announced its own ending first is a PLANNED stand-down, which
reaches here too: `agent-repl-link-down-planned' says which one a hook is
running for.")

(defvar agent-repl-link-down-planned nil
  "Non-nil while `agent-repl-link-down-functions' run for an ANNOUNCED ending.
Bound around the down hooks only, never set: the `WatchDaemon' stream\='s
last frame was the daemon\='s planned ending (`agent-repl-link--ending-conn'),
so a consumer records the departure at INFO.  Nil is a link that died with
no word from its daemon, which stays the loud record it always was.  A
dynamic binding rather than a second hook argument, so every consumer
written against the one-argument hook keeps working unchanged.")

(defvar agent-repl-link-handover-functions nil
  "Functions run with (OLD-CONN NEW-CONN) when a successor daemon is up.
Both connections are live at this point, by design: each workspace keeps
flowing from whichever daemon still owns it until it is transferred.  Run
from the successor's ACCEPTANCE, so NEW-CONN is already proven adoptable
when a hook sees it.")

(defvar agent-repl-link-drain-functions nil
  "Functions run with the current value of `agent-repl-link-drain'.
Nil means the standing schedule was cancelled.")

(defvar agent-repl-link-promote-functions nil
  "Functions run with (OLD-CONN NEW-CONN) when the successor is PROMOTED.
The old daemon dropped its stream after a handover, so NEW-CONN is now the
primary and OLD-CONN is about to be closed.  This is NOT a link-up: every
workspace was already adopted onto the successor and nothing has to be
rebuilt.  What it IS, is the moment every stream that rode the OLD
connection died with it — the roster's above all — so a consumer holding a
connection-scoped stream re-subscribes here and nowhere else.")

(defun agent-repl-link--run-hook (hook &rest args)
  "Run HOOK's consumers with ARGS, CONTAINED: one failure cannot cancel the rest.
These hooks are the seam between independent modules, so a consumer that
signals must not silently take the consumers behind it down with it — that
is how a roster stops reconciling because host.el errored.  Every consumer
runs under its own `condition-case'; an error is recorded at ERROR naming
the hook, the consumer and the datum, and the remaining consumers still
run.  Nothing is swallowed: the error is reported, only its propagation is
stopped at this boundary."
  (dolist (consumer (agent-repl-link--hook-consumers hook))
    (condition-case err
        (apply consumer args)
      (error
       (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces")
                          "elisp.link.hook-consumer-failed hook={hook} consumer={consumer} error={error}"
                          :hook (prin1-to-string hook) :consumer (prin1-to-string consumer) :error (prin1-to-string err))))))

(defun agent-repl-link--hook-consumers (hook)
  "Return HOOK's consumers, resolving the buffer-local `t' marker.
`add-hook' with LOCAL appends `t' to the local value to mean \='and then
the global ones\='; a runner that applied `t' as a function would signal."
  (let ((value (and (boundp hook) (symbol-value hook))))
    (cond
     ((null value) nil)
     ((functionp value) (list value))
     (t (mapcan (lambda (entry)
                  (if (eq entry t)
                      (copy-sequence (default-value hook))
                    (list entry)))
                value)))))

;;;; ---- State ----

(defvar agent-repl-link--primary nil
  "The connection to the daemon currently serving this Emacs, or nil.")

(defvar agent-repl-link--successor nil
  "The connection to a JOINING successor daemon during a handover, or nil.")

(defvar agent-repl-link--primary-stream nil
  "The `WatchDaemon' stream standing on `agent-repl-link--primary'.")

(defvar agent-repl-link--successor-stream nil
  "The `WatchDaemon' stream standing on `agent-repl-link--successor'.")

(defvar agent-repl-link--pending nil
  "A connection whose `WatchDaemon' has not been ACCEPTED yet, or nil.
It becomes `agent-repl-link--primary' from connect.el's ON-OPEN and
nowhere else; until then Emacs holds a transport but no proven link.")

(defvar agent-repl-link--pending-stream nil
  "The unaccepted `WatchDaemon' stream on `agent-repl-link--pending'.")

(defvar agent-repl-link--pending-reconnect-p nil
  "Non-nil when `agent-repl-link--pending' came from the reconnect loop.
Only the log line differs; it is kept so the record still distinguishes a
cold connect from a recovery.")

(defvar agent-repl-link--shared-handover nil
  "Non-nil from a stand-down announcement naming the primary\='s own address.
The daemons share one address through their socket holder, so no second
link is dialed while the incumbent serves: its calls for a transferred
workspace are forwarded to the successor.  When the primary\='s stream
ends, the same address is dialed as the successor, and the daemon that
accepts it next is promoted (`agent-repl-link--shared-reconnect').")

(defvar agent-repl-link--pending-successor nil
  "A successor connection whose `WatchDaemon' is not ACCEPTED yet, or nil.
`agent-repl-link-successor' does NOT answer it: host.el must never adopt
onto a daemon that has not proven it is listening.")

(defvar agent-repl-link--pending-successor-stream nil
  "The unaccepted `WatchDaemon' stream on `agent-repl-link--pending-successor'.")

(defvar agent-repl-link--verdicts (make-hash-table :test #'eq)
  "Every `WatchDaemon' dial awaiting its elisp verdict: CONN to a plist.
`:address' is the daemon dialed, `:accept' the function that accepts the
link on an `elisp_current' verdict, `:redial' the one that dials the same
role again after a `reload_elisp' verdict's reload, and `:reloading' is
non-nil from that verdict until the redial.  An entry leaves the table on
its verdict, on its stream's close, or at the redial or its signal.")

(defvar agent-repl-link--serving-conns (make-hash-table :test #'equal)
  "Address -> connection to a daemon serving workspaces the link does not.
During a rolling handover the incumbent still serves the workspaces the
joining daemon has not adopted, and a `not_yet_adopted' refusal names it,
so those workspaces are viewed there (`agent-repl-link-serving-conn').
An entry with no stream left on it is dropped at the next lookup.")

(defvar agent-repl-link-drain nil
  "The standing drain schedule, or nil when none is armed.
Shape: `(:at-ms N :reason (:arm KEYWORD :value VALUE))', decoded verbatim
from the `drain_scheduled' push.")

(defvar agent-repl-link--surfaced-faults (make-hash-table :test #'equal)
  "The ids of the daemon's loud faults this Emacs has already surfaced.
EACH FAULT ID IS SURFACED ONCE, however often it is re-told: the daemon
replays its standing set to every resubscribing stream (a reconnect, a
handover's successor, a restart of the link), and a failed deploy is one
line in the minibuffer, not one per stream.  It is deliberately NOT reset
by `agent-repl-link-teardown' or by a reload of this file: a fault id is
minted once and never reused, so remembering it across the link's
lifetimes costs nothing and forgetting it would echo it again.")

(defvar agent-repl-link-drain-segment nil
  "The `global-mode-string' segment drawn for a standing drain or bounce.
A string, or nil when there is nothing to say.  Recomputed by
`agent-repl-link--refresh-indicator'; never set by hand.")
(put 'agent-repl-link-drain-segment 'risky-local-variable t)

(defvar agent-repl-link--quiet-until-ms nil
  "Epoch ms before which the reconnect loop does not poll, or nil.
Set from a plain bounce's `minted_at_ms + expected_outage_ms' — the
announced end of the outage, not a duration, so a LATE receiver waits
what is left rather than the whole window again.")

(defvar agent-repl-link--bounce-cause nil
  "The decoded `DaemonShutdownCause' of the plain bounce being waited out.
Nil when no bounce stands.  THE WHOLE CAUSE, not just its arm keyword:
`scheduled_drain' and `immediate' each carry a `DrainReason', and the
indicator names THAT reason rather than a fixed phrase for the arm — the
arm alone would tell the user a drain is happening but never why.")

(defvar agent-repl-link--ending-conn nil
  "The connection whose `WatchDaemon' stream carried the planned ending, or nil.
The daemon on it is standing down in a PLANNED exit and the frame was
the stream\='s last (`DaemonStreamEnding'), so the clean end that follows
is recorded at INFO rather than as a link that went down unannounced.")

(defvar agent-repl-link--primary-ended nil
  "The close OUTCOME of the primary\='s stream, ended ahead of its successor.
Nil whenever the primary\='s stream stands.  The old daemon announced a
successor on that stream and then dropped it, and Emacs read the drop
before the successor\='s `WatchDaemon' acceptance: the two arrive on
separate processes, in no order Emacs can rely on.  The drop IS the
handover\='s end, so nothing goes down: the acceptance runs the handover
hooks and then promotes (`agent-repl-link--accept-successor'), and a
successor that dies unaccepted takes the link down instead.")

(defvar agent-repl-link--promotions 0
  "How many successor promotions this Emacs has made: the promotion epoch.
It only ever counts up, in `agent-repl-link--promote-successor', BEFORE the
promote hooks run, so a walk a promotion starts already reads the new
count.  A consumer that recorded the count when it began some work reads
whether a promotion passed while that work was in flight
\(`agent-repl-link-promotions'), rather than guessing it from which
connections happen to stand.  Deliberately NOT reset by
`agent-repl-link-teardown': an epoch that went back would answer \"no
promotion passed\" for work begun before the teardown.")

(defvar agent-repl-link--reconnect-timer nil
  "The pending reconnect timer, or nil when no reconnect is scheduled.")

(defvar agent-repl-link--reconnect-interval nil
  "Seconds the next reconnect poll waits; grows toward the ceiling.")

;;;; ---- Accessors ----

(defun agent-repl-link-primary ()
  "Return the connection to the daemon currently serving Emacs, or nil."
  agent-repl-link--primary)

(defun agent-repl-link-promotions ()
  "Return the promotion epoch: how many successor promotions Emacs made.
Compare a count recorded earlier with this one to know whether a
promotion passed since (`agent-repl-link--promotions')."
  agent-repl-link--promotions)

(defun agent-repl-link-ending-p (conn)
  "Return non-nil when CONN\='s daemon announced its own planned ending.
Its `WatchDaemon' stream carried the `ending' frame, so the daemon on CONN
is standing down and the link-down edge that follows is planned.  A
consumer that lost a stream on CONN waits for that edge rather than
calling a daemon that has said it is leaving."
  (and conn (eq conn agent-repl-link--ending-conn)))

(defun agent-repl-link-departing-p (live &optional ended-planned-on)
  "Return non-nil when the LIVE daemon has said it is leaving.
Either its link carried the planned ending (`agent-repl-link-ending-p'),
or a consumer\='s own stream ended planned on LIVE -- ENDED-PLANNED-ON is
the connection that stream rode, nil when it did not end planned.  Every
stream ends in no fixed order on a stand-down, so a consumer\='s planned
end routinely arrives while the link still names the departing daemon.
THE ONE QUESTION host.el and roster.el ask before re-attaching onto the
live daemon: when it answers non-nil they wait for the link\='s own edge
\=(down then up, or a promotion) instead of calling a daemon that is
leaving."
  (or (agent-repl-link-ending-p live)
      (and ended-planned-on (eq ended-planned-on live))))

(defun agent-repl-link-successor ()
  "Return the successor daemon's connection during a handover, or nil.
host.el reads this when a workspace's `transferred' push arrives: the
adopt call goes to the SUCCESSOR, and its absence is a contract breach
worth an ERROR rather than an improvised reconnect."
  agent-repl-link--successor)

(defun agent-repl-link-successor-at (address)
  "Return the ACCEPTED successor connection at ADDRESS, dialing it if needed.
The live primary is returned when it stands at ADDRESS: the handover that
named it is over, and the daemon it named serves Emacs already.  A
successor already standing at ADDRESS is returned as is; otherwise the
dial goes through `agent-repl-link-dial-successor', which is idempotent
for the matching address and whose guard wins when a successor stands at
a DIFFERENT address.  Answers nil while the dial is not accepted yet --
the caller then waits for acceptance (`agent-repl-link-on-successor-accepted')
rather than sending anything to an unproven daemon."
  (let ((standing (agent-repl-link-successor))
        (live (agent-repl-link-live)))
    (cond
     ;; THE DAEMON AT ADDRESS ALREADY SERVES THIS EMACS: a refusal the
     ;; outgoing daemon answered after the handover completed names the
     ;; daemon that is the primary now, and the primary is what the caller
     ;; acts on -- never a second connection recorded as its own successor.
     ((agent-repl-connect-connection-at-p live address)
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.successor-at-primary address={address}" :address (prin1-to-string address))
      live)
     ((agent-repl-connect-connection-at-p standing address)
      standing)
     (t (agent-repl-link-dial-successor address)))))

(defun agent-repl-link-on-successor-accepted (fn)
  "Call FN with the successor's connection once its `WatchDaemon' is ACCEPTED.
NO BUSY LOOP AND NO POLL: ONE self-removing function hangs on
`agent-repl-link-handover-functions', and the acceptance itself wakes it.
A successor that never arrives never wakes it.  The one spelling of that
wait for every caller that may act on a successor only once it is proven."
  (let (once)
    (setq once (lambda (_old new)
                 (remove-hook 'agent-repl-link-handover-functions once)
                 (funcall fn new)))
    (add-hook 'agent-repl-link-handover-functions once)))

(defun agent-repl-link-successor-pending-p ()
  "Return non-nil while a successor dial stands but is NOT accepted yet.

`agent-repl-link-successor' answers nil throughout that window, and the
two nils mean opposite things: a PENDING successor is a daemon whose
address the announcement already named and whose `WatchDaemon' is on its
way up, while no pending successor at all is the contract breach the
announcement order forbids.  host.el needs the distinction because the
outgoing daemon pushes `transferred' as soon as a workspace falls free —
which is routinely BEFORE this Emacs has read the announcement, let alone
been accepted by the successor — so a transfer that lands in this window
has to WAIT for the acceptance rather than be reported as a breach."
  (and agent-repl-link--pending-successor t))

(defun agent-repl-link-up-p ()
  "Return non-nil when a live primary connection stands."
  (and agent-repl-link--primary
       (agent-repl-connect-connection-alive-p agent-repl-link--primary)
       t))

(defun agent-repl-link-held-p ()
  "Return non-nil while this link holds anything that may stand or come back.
A primary, a dial awaiting its verdict, a successor or its dial, or an
armed reconnect loop: each is a way a roster can reach this Emacs, and
`agent-repl-link-teardown' ends them all."
  (and (or agent-repl-link--primary
           agent-repl-link--pending
           agent-repl-link--successor
           agent-repl-link--pending-successor
           (timerp agent-repl-link--reconnect-timer))
       t))

(defun agent-repl-link-live ()
  "Return the connection to the LIVE daemon, or nil when no link stands.
THE ONE ANSWER TO \"which daemon serves Emacs now\".  The primary is
resolved from `daemon.addr' (`agent-repl-link-connect', the reconnect
loop) or promoted from a successor the old daemon announced, and it is
the primary only once its `WatchDaemon' was ACCEPTED -- so a per-workspace
stream or call that lost its own daemon follows THIS, never an address it
remembers.  Nil while the link is down: the caller waits on
`agent-repl-link-up-functions' rather than polling.  A primary whose
connection is closed is never answered."
  (let ((primary agent-repl-link--primary))
    (and primary (agent-repl-connect-connection-alive-p primary) primary)))

(defun agent-repl-link-newest ()
  "Return the connection a DAEMON-WIDE call goes to, or nil while none may take it.
A daemon-wide call (a report to the daemon\='s metrics, Emacs\='s focus)
belongs to no workspace, so it goes to the daemon that serves NEXT: the
accepted successor during a handover, else the live primary.  It is nil
while a successor is announced but not accepted yet, and while the live
primary has said it is leaving (`agent-repl-link-departing-p'): each of
those daemons is about to stop listening, so the caller waits for the
link\='s next edge (`agent-repl-link-handover-functions',
`agent-repl-link-promote-functions' or `agent-repl-link-up-functions')
instead of dialing it.

Regression, 2026-11-16 02:53:13: a latency report went to the daemon a
handover was leaving, which had exited 0.8s before, while its accepted
successor stood: `elisp.connect.dial-failed' at ERROR.  Emacs read the
old daemon\='s end 2.7s after it exited, so no order of reads can keep a
call aimed at the leaving daemon safe; aiming it at the successor does."
  (cond
   (agent-repl-link--successor)
   ((agent-repl-link-successor-pending-p) nil)
   (t (let ((live (agent-repl-link-live)))
        (and live (not (agent-repl-link-departing-p live)) live)))))

(defun agent-repl-link-serving-conn (address)
  "Return a connection to the daemon at ADDRESS, which serves a workspace now.
ADDRESS is the one a `not_yet_adopted' refusal names: the handover\='s
incumbent, still serving what the joining daemon has not adopted.  The
live primary or the accepted successor when either stands at ADDRESS;
otherwise a connection kept for ADDRESS, made on first use.  A
connection is only an address and its streams (`agent-repl-connect-open'),
so keeping one costs nothing, and one whose streams all ended (its daemon
exited, its workspaces re-homed) is dropped here rather than reused."
  (let ((primary (agent-repl-link-live))
        (successor (agent-repl-link-successor)))
    (cond
     ((agent-repl-connect-connection-at-p primary address)
      primary)
     ((and (agent-repl-connect-connection-at-p successor address)
           (agent-repl-connect-connection-alive-p successor))
      successor)
     (t
      (maphash (lambda (kept conn)
                 (unless (or (equal kept address)
                             (and (agent-repl-connect-connection-alive-p conn)
                                  (agent-repl-connect-connection-streams conn)))
                   (remhash kept agent-repl-link--serving-conns)
                   (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                                     "elisp.link.serving-conn-dropped address={address}" :address (prin1-to-string kept))))
               agent-repl-link--serving-conns)
      (let ((kept (gethash address agent-repl-link--serving-conns)))
        (if (and kept (agent-repl-connect-connection-alive-p kept))
            kept
          (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                            "elisp.link.serving-conn-opened address={address}" :address (prin1-to-string address))
          (puthash address (agent-repl-connect-open address) agent-repl-link--serving-conns)))))))

;;;; ---- Connecting ----

(defun agent-repl-link--open (address on-open redial)
  "Open a connection to ADDRESS and stand a `WatchDaemon' stream on it.
Returns `(CONN . STREAM)' as soon as the TRANSPORT exists, or nil when
either step fails — a failure here is an ordinary absent-daemon outcome
(the address file can name a daemon that has already exited), so it is
WARNED and answered with nil rather than signalled.

A RETURN IS NOT AN ACCEPTANCE.  Spawning a curl at a dead address
succeeds, and even the daemon's HTTP 200 header block does not say the
elisp this Emacs runs can decode it.  ON-OPEN is called with no arguments
on the stream's `elisp_current' verdict and from nowhere else, so every
caller here keys its link-stands work on it.  REDIAL, a function of no
arguments, dials the same role again after a `reload_elisp' verdict's
reload (`agent-repl-link--redial-after-reload')."
  (condition-case err
      (let ((conn (agent-repl-connect-open address)))
        ;; Recorded BEFORE the stream exists, so no verdict can find it absent.
        (puthash conn (list :address address :accept on-open :redial redial)
                 agent-repl-link--verdicts)
        (condition-case stream-err
            (let ((stream (agent-repl-rpc-watch-daemon
                           conn
                           (lambda (push) (agent-repl-link--handle-push conn push))
                           (lambda (outcome) (agent-repl-link--handle-close conn outcome))
                           (lambda ()
                             (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces")
                                              "elisp.link.awaiting-verdict address={address}" :address (prin1-to-string address))))))
              (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.open address={address}" :address (prin1-to-string address))
              (cons conn stream))
          (error
           (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.watch-daemon-failed address={address} error={error}"
                             :address (prin1-to-string address) :error (prin1-to-string stream-err))
           (remhash conn agent-repl-link--verdicts)
           (agent-repl-connect-close conn)
           nil)))
    (error
     (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.open-failed address={address} error={error}" :address (prin1-to-string address) :error (prin1-to-string err))
     nil)))

(defun agent-repl-link-connect ()
  "Discover the daemon and stand the link, or run the no-daemon hooks.
Returns the primary connection, or nil.  An ABSENT `daemon.addr' is the
legal no-daemon state and runs `agent-repl-link-no-daemon-functions' —
the cold start's entry point — rather than failing.  An Emacs that cannot
host the gui stands no link (`agent-repl--frontend-link-refused-p')."
  (cond
   ((agent-repl--frontend-link-refused-p "link-connect")
    nil)
   ((agent-repl-link-up-p)
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.connect-noop address={address}"
                     :address (prin1-to-string (agent-repl-connect-connection-address agent-repl-link--primary)))
    agent-repl-link--primary)
   (agent-repl-link--pending
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.connect-pending address={address}"
                     :address (prin1-to-string (agent-repl-connect-connection-address agent-repl-link--pending)))
    agent-repl-link--pending)
   (t
    (let ((address (agent-repl-connect-read-daemon-addr)))
      (if (null address)
          (progn
            (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.no-daemon")
            (agent-repl-link--run-hook 'agent-repl-link-no-daemon-functions)
            nil)
        (agent-repl-link--open-primary address nil))))))

(defun agent-repl-link--open-primary (address reconnect-p)
  "Stand a PENDING primary link on ADDRESS and return its connection, or nil.
RECONNECT-P records that the reconnect loop drove this, for the log line
acceptance later writes.  Nothing is marked up here: `agent-repl-link-up-p'
stays nil and no up hook runs until `agent-repl-link--accept-primary'."
  (let ((opened (agent-repl-link--open
                 address
                 (lambda () (agent-repl-link--accept-primary address))
                 (lambda () (agent-repl-link--open-primary address reconnect-p)))))
    (if (null opened)
        (progn
          (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.connect-failed address={address}" :address (prin1-to-string address))
          nil)
      (setq agent-repl-link--pending (car opened)
            agent-repl-link--pending-stream (cdr opened)
            agent-repl-link--pending-reconnect-p reconnect-p)
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.open-pending address={address} reconnect={reconnect}"
                        :address (prin1-to-string address) :reconnect (prin1-to-string (and reconnect-p t)))
      agent-repl-link--pending)))

(defun agent-repl-link--accept-primary (address)
  "Promote the pending connection to primary: the daemon ACCEPTED the watch.
The ONE place the link becomes up.  Everything a standing link owes its
consumers happens here and nowhere else: the reconnect loop is disarmed,
any bounce quiet window is dropped, the indicator is redrawn, and
`agent-repl-link-up-functions' run — so no consumer ever registers a
workspace against a connection the daemon never answered."
  (if (null agent-repl-link--pending)
      (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.accept-without-pending address={address}" :address (prin1-to-string address))
    (setq agent-repl-link--primary agent-repl-link--pending
          agent-repl-link--primary-stream agent-repl-link--pending-stream)
    (let ((reconnect-p agent-repl-link--pending-reconnect-p))
      (setq agent-repl-link--pending nil
            agent-repl-link--pending-stream nil
            agent-repl-link--pending-reconnect-p nil)
      (agent-repl-link--stood-up
       (if reconnect-p
           (agent-repl--log-msg "elisp.link.reconnected address={address}"
                                :address (prin1-to-string address))
         (agent-repl--log-msg "elisp.link.up address={address}"
                              :address (prin1-to-string address)))))))

(defun agent-repl-link--stood-up (message)
  "Do what every link-up owes its consumers, once the primary is set.
The reconnect loop is disarmed, any bounce quiet window is dropped, the
indicator is redrawn, the link-up is recorded at INFO as MESSAGE (a log
message the caller words, `agent-repl--log-msg', so the site is its own),
and `agent-repl-link-up-functions' run with the primary.  The one walk
for every way the link comes up, so none of them can skip a step."
  (agent-repl-link--cancel-reconnect)
  (setq agent-repl-link--quiet-until-ms nil
        agent-repl-link--bounce-cause nil)
  (agent-repl-link--refresh-indicator)
  (apply #'agent-repl--emit-info '(:agent-repl-central "the resident daemon link spans workspaces")
         message)
  (agent-repl-link--run-hook 'agent-repl-link-up-functions agent-repl-link--primary))

(defun agent-repl-link-teardown ()
  "Close every connection this link holds and forget all of its state.
The client-side close is the graceful one: each standing stream's
ON-CLOSE runs with `(:cancelled)', which this file treats as normal."
  (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.teardown primary={primary} successor={successor}"
                    :primary (if agent-repl-link--primary "t" "nil")
                    :successor (if agent-repl-link--successor "t" "nil"))
  (agent-repl-link--cancel-reconnect)
  (let ((conns (delq nil (list agent-repl-link--primary
                               agent-repl-link--pending
                               agent-repl-link--successor
                               agent-repl-link--pending-successor))))
    (setq agent-repl-link--primary nil
          agent-repl-link--primary-stream nil
          agent-repl-link--pending nil
          agent-repl-link--pending-stream nil
          agent-repl-link--pending-reconnect-p nil
          agent-repl-link--successor nil
          agent-repl-link--successor-stream nil
          agent-repl-link--pending-successor nil
          agent-repl-link--pending-successor-stream nil
          agent-repl-link--quiet-until-ms nil
          agent-repl-link--bounce-cause nil
          agent-repl-link--ending-conn nil
          agent-repl-link--primary-ended nil
          agent-repl-link--shared-handover nil
          agent-repl-link-drain nil)
    (clrhash agent-repl-link--verdicts)
    (dolist (conn conns) (agent-repl-connect-close conn)))
  (agent-repl-link--refresh-indicator))

;;;; ---- The reconnect loop ----

(defun agent-repl-link--cancel-reconnect ()
  "Cancel any pending reconnect timer and reset the backoff."
  (when (timerp agent-repl-link--reconnect-timer)
    (cancel-timer agent-repl-link--reconnect-timer))
  (setq agent-repl-link--reconnect-timer nil
        agent-repl-link--reconnect-interval nil))

(defun agent-repl-link--next-interval ()
  "Return the seconds the next reconnect poll waits, growing the backoff."
  (let ((interval (or agent-repl-link--reconnect-interval
                      agent-repl-link-reconnect-interval-seconds)))
    (setq agent-repl-link--reconnect-interval
          (min agent-repl-link-reconnect-max-interval-seconds (* 2 interval)))
    interval))

(defun agent-repl-link--schedule-reconnect ()
  "Arm the reconnect poll, replacing any timer already pending."
  (when (timerp agent-repl-link--reconnect-timer)
    (cancel-timer agent-repl-link--reconnect-timer))
  (let ((interval (agent-repl-link--next-interval)))
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-scheduled interval={interval} quiet-until={quiet_until}"
                     :interval (format "%.3f" interval) :quiet_until (prin1-to-string agent-repl-link--quiet-until-ms))
    (setq agent-repl-link--reconnect-timer
          (run-with-timer interval nil #'agent-repl-link--reconnect-tick))))

(defun agent-repl-link--quiet-p ()
  "Return non-nil while the announced plain-bounce outage has not elapsed."
  (and agent-repl-link--quiet-until-ms
       (< (agent-repl--now-unix-ms) agent-repl-link--quiet-until-ms)))

(defvar agent-repl-link-daemon-gone-function nil
  "Function of no arguments answering non-nil when NO daemon is alive.
daemon.el sets it to its boot-claim probe: the kernel lock on
`daemon.lock\=' that a daemon holds for its whole life and releases only
when its process ends, a crash included.  Nil (no probe installed) answers
that a daemon may be alive.")

(defun agent-repl-link--daemon-gone-p ()
  "Return non-nil when `agent-repl-link-daemon-gone-function' says no daemon lives."
  (and agent-repl-link-daemon-gone-function
       (funcall agent-repl-link-daemon-gone-function)))

(defun agent-repl-link--abandon-pending ()
  "Close the transport still waiting to be accepted, and forget it."
  (when agent-repl-link--pending
    (agent-repl-connect-close agent-repl-link--pending))
  (setq agent-repl-link--pending nil
        agent-repl-link--pending-stream nil
        agent-repl-link--pending-reconnect-p nil))

(defun agent-repl-link--reconnect-tick ()
  "One poll of the reconnect loop: the timer's whole body.
Named and argument-free so a test drives the loop by calling it, with no
dependence on the scheduler and no sleep anywhere.

A DAEMON THAT DIED IS NOT WAITED FOR.  A daemon that crashes (2026-11-13:
both daemons of a handover panicked) leaves `daemon.addr\=' naming its dead
address, so a loop keyed on the address alone retried it forever and no
daemon was ever started.  Each tick asks the boot claim first: a claim no
process holds means no daemon lives, whatever the address file says, and
the cold start's hook runs, which treats the file as stale.

An Emacs that cannot host the gui dials nothing and ends the loop
\(`agent-repl--frontend-link-refused-p'): the loop is a way back to a
link as much as `agent-repl-link-connect' is."
  (setq agent-repl-link--reconnect-timer nil)
  (cond
   ((agent-repl--frontend-link-refused-p "link-reconnect")
    (agent-repl-link--cancel-reconnect))
   ((agent-repl-link-up-p)
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-already-up")
    (agent-repl-link--cancel-reconnect))
   ((agent-repl-link--quiet-p)
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-quiet until={until} now={now}"
                     :until (prin1-to-string agent-repl-link--quiet-until-ms) :now (prin1-to-string (agent-repl--now-unix-ms)))
    (agent-repl-link--schedule-reconnect))
   ((agent-repl-link--daemon-gone-p)
    (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-daemon-gone pending={pending}"
                      :pending (prin1-to-string (and agent-repl-link--pending t)))
    (agent-repl-link--abandon-pending)
    (agent-repl-link--run-hook 'agent-repl-link-no-daemon-functions)
    (agent-repl-link--schedule-reconnect))
   (agent-repl-link--pending
    ;; A transport is already standing and waiting to be accepted; a second
    ;; one would race it and leave an orphan.
    (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-pending")
    (agent-repl-link--schedule-reconnect))
   (t
    (let ((address (condition-case err
                       (agent-repl-connect-read-daemon-addr)
                     (error
                      (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-addr-unreadable error={error}" :error (prin1-to-string err))
                      nil))))
      (if (null address)
          ;; NO DAEMON AT ALL, after the link was up: the one that served it
          ;; stood down with no successor (a backend bounce stops it and
          ;; starts nothing).  Emacs owns bringing one up, so the cold
          ;; start's hook runs here exactly as at first connect -- polling
          ;; alone waited forever for a daemon nobody would start.  The poll
          ;; stays armed: the ensure links on its own, and the next tick
          ;; finds the link up and stops.
          (progn
            (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-no-daemon")
            (agent-repl-link--run-hook 'agent-repl-link-no-daemon-functions)
            (agent-repl-link--schedule-reconnect))
        (if (agent-repl-link--open-primary address t)
            (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-awaiting-acceptance address={address}"
                             :address (prin1-to-string address))
          (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.reconnect-refused address={address}" :address (prin1-to-string address))
          (agent-repl-link--schedule-reconnect)))))))

;;;; ---- Stream close: death, cancel, promotion ----

(defun agent-repl-link--promote-successor ()
  "Make the successor the primary, silently.
No down hooks and no up hooks run: every workspace was adopted onto the
successor as it was transferred, so nothing has to be rebuilt and firing
the reconnect hooks would re-register a fleet that is already registered."
  (let ((old agent-repl-link--primary))
    (setq agent-repl-link--primary agent-repl-link--successor
          agent-repl-link--primary-stream agent-repl-link--successor-stream
          agent-repl-link--successor nil
          agent-repl-link--successor-stream nil
          agent-repl-link--primary-ended nil
          agent-repl-link--promotions (1+ agent-repl-link--promotions))
    (when (eq agent-repl-link--ending-conn old)
      (setq agent-repl-link--ending-conn nil))
    (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-promoted address={address}"
                      :address (prin1-to-string (agent-repl-connect-connection-address agent-repl-link--primary)))
    ;; BEFORE the close, and BEFORE any consumer sees the old connection
    ;; die: a promotion kills every stream that rode OLD, so the consumers
    ;; holding connection-scoped streams re-subscribe from here.  This is
    ;; not a link-up and does not pretend to be one -- nothing is
    ;; re-registered, only re-subscribed.
    (agent-repl-link--run-hook 'agent-repl-link-promote-functions
                               old agent-repl-link--primary)
    (when old (agent-repl-connect-close old))))

(defun agent-repl-link--complete-handover (outcome)
  "Complete the handover: the old primary\='s stream ended with OUTCOME.
The accepted successor is promoted.  The one completion for both orders
in which Emacs reads the old end and the successor\='s acceptance."
  (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.handover-complete outcome={outcome}" :outcome (prin1-to-string outcome))
  (agent-repl-link--promote-successor))

(defun agent-repl-link--handle-close (conn outcome)
  "React to the `WatchDaemon' stream on CONN closing with OUTCOME.
OUTCOME is connect.el's vocabulary: `(:cancelled)' is the client's own
graceful close and means nothing here; `(:ended)' is a producer-side end
of a STANDING stream, which the contract calls a transport failure unless
the stream\='s last frame was the planned ending
\(`agent-repl-link--ending-conn'), when the link goes down at INFO; and
`(:error DETAIL)' is one already.

A dial whose stale verdict is reloading is the exception: the daemon ends
that stream after its `reload_elisp', and the redial after the reload
replaces it (`agent-repl-link--redial-after-reload'), so its end changes
nothing here.  The redial, or its signal, always ends that dial
\(`agent-repl-link--after-reload')."
  (let ((kind (car outcome))
        (verdict (gethash conn agent-repl-link--verdicts)))
    (if (plist-get verdict :reloading)
        (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                          "elisp.link.reloading-stream-closed address={address} outcome={outcome}"
                          :address (prin1-to-string (plist-get verdict :address)) :outcome (prin1-to-string outcome))
      (remhash conn agent-repl-link--verdicts)
      (agent-repl-link--handle-dial-close conn kind outcome))))

(defun agent-repl-link--handle-dial-close (conn kind outcome)
  "React to the `WatchDaemon' stream on CONN closing with OUTCOME of KIND.
The body of `agent-repl-link--handle-close' for every stream it does not
leave to a reload."
  (cond
     ((eq conn agent-repl-link--pending)
      ;; A stream that died before it was ACCEPTED was never up, so there is
      ;; nothing to take down: no down hooks, straight back to the poll.
      (setq agent-repl-link--pending nil
            agent-repl-link--pending-stream nil
            agent-repl-link--pending-reconnect-p nil)
      (if (eq kind :cancelled)
          (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.pending-stream-cancelled")
        (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.open-refused address={address} outcome={outcome}"
                          :address (prin1-to-string (agent-repl-connect-connection-address conn)) :outcome (prin1-to-string outcome))
        (agent-repl-connect-close conn)
        (agent-repl-link--schedule-reconnect)))
     ((eq conn agent-repl-link--pending-successor)
      ;; The successor died before proving it was listening.  Nothing was
      ;; adopted onto it, by construction, so the old daemon still serves
      ;; everything and the only loss is the handover itself.
      (setq agent-repl-link--pending-successor nil
            agent-repl-link--pending-successor-stream nil)
      (if (eq kind :cancelled)
          (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.pending-successor-cancelled")
        (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-open-refused address={address} outcome={outcome}"
                           :address (prin1-to-string (agent-repl-connect-connection-address conn)) :outcome (prin1-to-string outcome))
        (agent-repl-connect-close conn))
      ;; The old daemon's stream had already ended, waiting on this
      ;; acceptance to complete the handover: with no successor to promote,
      ;; that end is the link going down after all.
      (when agent-repl-link--primary-ended
        (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.handover-abandoned primary-outcome={primary_outcome}"
                          :primary_outcome (prin1-to-string agent-repl-link--primary-ended))
        (agent-repl-link--primary-ended-down agent-repl-link--primary
                                             agent-repl-link--primary-ended)))
     ((eq conn agent-repl-link--successor)
      ;; The successor died before it took over.  The old daemon still
      ;; owns whatever it has not transferred, so the link is not down —
      ;; but the handover cannot complete, and host.el must not adopt onto
      ;; a corpse.
      ;; Either way the successor is gone: a closed connection is never
      ;; left recorded as the daemon the next handover is guarded against.
      (let ((successor agent-repl-link--successor))
        (setq agent-repl-link--successor nil
              agent-repl-link--successor-stream nil)
        (if (eq kind :cancelled)
            (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-stream-cancelled")
          (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-stream-lost outcome={outcome}" :outcome (prin1-to-string outcome))
          (agent-repl-connect-close successor))))
     ((not (eq conn agent-repl-link--primary))
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.stale-stream-close address={address} outcome={outcome}"
                      :address (prin1-to-string (agent-repl-connect-connection-address conn)) :outcome (prin1-to-string outcome)))
     ((eq kind :cancelled)
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.primary-stream-cancelled"))
     (agent-repl-link--successor
      ;; The old daemon finished and dropped its stream after a handover.
      (agent-repl-link--complete-handover outcome))
     (agent-repl-link--pending-successor
      ;; THE OLD DAEMON LEFT BEFORE ITS SUCCESSOR WAS ACCEPTED.  It announced
      ;; the successor on this stream, so this end IS the handover's end,
      ;; only read before the successor's acceptance.  Measured 2026-11-01:
      ;; an Emacs busy for 389ms read the announcement, the ending and this
      ;; close in one batch, ahead of the successor's acceptance, took the
      ;; link down and never ran the handover hooks.  The acceptance
      ;; completes the handover from here.
      (setq agent-repl-link--primary-ended outcome)
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.primary-ended-before-successor address={address} successor={successor} outcome={outcome}"
                        :address (prin1-to-string (agent-repl-connect-connection-address conn))
                        :successor (prin1-to-string (agent-repl-connect-connection-address agent-repl-link--pending-successor))
                        :outcome (prin1-to-string outcome)))
     (agent-repl-link--shared-handover
      (agent-repl-link--shared-reconnect conn outcome))
     (t (agent-repl-link--primary-ended-down conn outcome))))

(defun agent-repl-link--shared-reconnect (conn outcome)
  "Dial CONN\='s shared address as the successor: the incumbent stood down.
The connect waits in the socket holder\='s backlog until the daemon that
takes the boot claim accepts it, and that acceptance completes the
handover with OUTCOME as a promotion, which re-attaches every workspace
still on CONN (`agent-repl-host-on-link-promote').  Nothing goes down."
  (let ((address (agent-repl-connect-connection-address conn)))
    (setq agent-repl-link--shared-handover nil
          agent-repl-link--primary-ended outcome)
    (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.shared-handover-redial address={address} outcome={outcome}"
                      :address (prin1-to-string address) :outcome (prin1-to-string outcome))
    (agent-repl-link--dial-successor conn address nil)))

(defun agent-repl-link--primary-ended-down (conn outcome)
  "Take the link down because the primary CONN\='s stream ended with OUTCOME.
No successor stands to promote.  A stream whose last frame was the
planned ending (`agent-repl-link--ending-conn') went down on purpose and
is recorded at INFO; any other end is a loss and is a WARNING."
  (if (and (eq (car outcome) :ended) (eq conn agent-repl-link--ending-conn))
      (progn
        ;; THE DAEMON SAID SO FIRST: a planned stand-down with no successor
        ;; to promote.  The same walk as an unannounced loss -- down hooks,
        ;; then the reconnect loop that resolves the live daemon -- at INFO.
        (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.down-planned address={address}"
                          :address (prin1-to-string (agent-repl-connect-connection-address conn)))
        (agent-repl-link--primary-down conn t))
    (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.down outcome={outcome} address={address}" :outcome (prin1-to-string outcome)
                      :address (prin1-to-string (agent-repl-connect-connection-address conn)))
    (agent-repl-link--primary-down conn)))

(defun agent-repl-link--primary-down (conn &optional planned)
  "Take the link down after the primary CONN\='s stream ended.
The down hooks run, CONN is closed, and the reconnect loop resolves the
live daemon afresh.  The caller has already recorded why.  PLANNED
non-nil says the daemon announced the ending first; the hooks read it as
`agent-repl-link-down-planned'."
  (setq agent-repl-link--shared-handover nil)
  (setq agent-repl-link--primary nil
        agent-repl-link--primary-stream nil
        agent-repl-link--ending-conn nil
        agent-repl-link--primary-ended nil)
  (let ((agent-repl-link-down-planned planned))
    (agent-repl-link--run-hook 'agent-repl-link-down-functions conn))
  (agent-repl-connect-close conn)
  (agent-repl-link--schedule-reconnect))

;;;; ---- Pushes ----

(defun agent-repl-link--handle-push (conn push)
  "Dispatch one decoded `WatchDaemon' PUSH received on CONN."
  (let ((arm (plist-get push :arm))
        (value (plist-get push :value)))
    (pcase arm
      (:shutdown-announced (agent-repl-link--shutdown-announced conn value))
      (:drain-scheduled (agent-repl-link--drain-scheduled value))
      (:drain-cancelled (agent-repl-link--drain-cancelled))
      ;; Workspace-mutation progress rides this daemon-level stream because it
      ;; PRECEDES the workspace's existence; the correlation seat matches it to
      ;; the command that minted its op id.
      (:mutation-progress (agent-repl-mutation-progress-handle value))
      ;; This Emacs runs older elisp: the stream's verdict as it connected,
      ;; or a deploy on a link already standing.  elisp-build.el checks the
      ;; root and schedules the load OUT of this process filter.
      (:reload-elisp (agent-repl-link--reload-elisp conn value))
      ;; This Emacs runs the checkout's elisp: the stream's verdict, which
      ;; accepts the link.
      (:elisp-current (agent-repl-link--elisp-current conn value))
      ;; A deploy found the webhost's chrome view on an older webapp: every
      ;; view is reloaded onto it, on the daemon it belongs on (webhost.el).
      (:reload-webhost (agent-repl-webhost-reload-onto (plist-get value :build)))
      ;; The daemon's standing loud faults (a failed deploy, whoever started
      ;; it): each one not yet surfaced is echoed and recorded at ERROR.
      (:faults-standing (agent-repl-link--faults-standing value))
      ;; The machine's persistent-wifi standing: persistent-wifi.el keeps it
      ;; and echoes a change.
      (:persistent-wifi (agent-repl-persistent-wifi-handle value))
      ;; The sidebar's new-thread button: open the new-thread prompt, OUT of
      ;; this process filter (threads.el).
      (:new-thread-requested (agent-repl-thread-requested))
      ;; The sidebar's new-project popup's "Add existing" button: open the
      ;; repository picker, OUT of this process filter (verbs.el).
      (:add-repository-requested (agent-repl-verbs-add-repository-requested))
      ;; A banner click, a rail click and an agent's evaluation each name
      ;; their workspace, held by this editor or not, so they ride this
      ;; stream rather than the workspace's host stream (host.el).
      (:notification-clicked (agent-repl-host-notification-clicked (plist-get value :workspace)))
      (:select-requested (agent-repl-host-select-requested (plist-get value :workspace)
                                                           (plist-get value :narrow-keys)))
      (:evaluate (agent-repl-host-evaluate conn value))
      ;; The sidebar's new-project form made a project: stand on its main
      ;; worktree's workspace once its tab arrives (verbs.el).
      (:project-created (agent-repl-verbs-project-created (plist-get value :workspace)))
      ;; The daemon is standing down on purpose and this was the stream's
      ;; last frame; `agent-repl-link--handle-close' reads the mark.
      (:ending
       (setq agent-repl-link--ending-conn conn)
       (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                         "elisp.link.stream-ending address={address}"
                         :address (prin1-to-string (agent-repl-connect-connection-address conn))))
      (_ (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.unknown-daemon-push arm={arm} push={push}"
                            :arm (prin1-to-string arm) :push (prin1-to-string push))))))

(defun agent-repl-link--elisp-current (conn current)
  "Accept the link on CONN: its verdict CURRENT says this Emacs's elisp is current.
CURRENT is a decoded `DaemonElispCurrent'.  The daemon gives each stream
ONE verdict, its first frame, so a verdict on a stream not awaiting one is
a contract breach: recorded at ERROR and signalled."
  (let ((verdict (gethash conn agent-repl-link--verdicts)))
    (when (or (null verdict) (plist-get verdict :reloading))
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces")
                         "elisp.link.verdict-unexpected arm=elisp-current address={address} build={build} reloading={reloading}"
                         :address (prin1-to-string (agent-repl-connect-connection-address conn)) :build (prin1-to-string (plist-get current :build)) :reloading (prin1-to-string (and (plist-get verdict :reloading) t)))
      (error "agent-repl: an elisp_current verdict reached a stream at %s not awaiting one"
             (agent-repl-connect-connection-address conn)))
    (remhash conn agent-repl-link--verdicts)
    (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                      "elisp.link.verdict-current address={address} build={build}"
                      :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string (plist-get current :build)))
    (funcall (plist-get verdict :accept))))

(defun agent-repl-link--reload-elisp (conn reload)
  "Carry out the `reload_elisp' RELOAD received on CONN.
On a link already accepted it is a deploy\='s, and the elisp is reloaded
in place.  On a dial awaiting its verdict it IS the verdict: the daemon
ends the stream after it, so the elisp is reloaded and the same role is
dialed again (`agent-repl-link--redial-after-reload'); the redial, or its
signal, always ends the dial (`agent-repl-link--after-reload').  A reload the
elisp refuses (another checkout\='s root) leaves the dial to the daemon\='s
end, which the reconnect loop takes as any refused dial."
  (let ((verdict (gethash conn agent-repl-link--verdicts))
        (build (plist-get reload :build)))
    (cond
     ((null verdict) (agent-repl-elisp-reload-handle reload))
     ((plist-get verdict :reloading)
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces")
                         "elisp.link.verdict-unexpected arm=reload-elisp address={address} build={build} reloading=t"
                         :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (error "agent-repl: a second verdict reached the stream at %s"
             (plist-get verdict :address)))
     (t
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.verdict-stale address={address} running={running} fresh={fresh}"
                        :address (prin1-to-string (plist-get verdict :address)) :running (prin1-to-string (agent-repl-elisp-build)) :fresh (prin1-to-string build))
      (puthash conn (plist-put verdict :reloading t) agent-repl-link--verdicts)
      (unless (agent-repl-elisp-reload-handle
               reload (lambda (_loaded) (agent-repl-link--after-reload conn build)))
        (puthash conn (plist-put verdict :reloading nil) agent-repl-link--verdicts))))))

(defun agent-repl-link--dial-held-p (conn)
  "Return non-nil while CONN is the link\='s pending primary or successor dial."
  (or (eq conn agent-repl-link--pending)
      (eq conn agent-repl-link--pending-successor)))

(defun agent-repl-link--after-reload (conn build)
  "End CONN\='s reloading dial once the reload its stale verdict pushed ran.
BUILD is the pushed build.  The redial
\(`agent-repl-link--redial-after-reload') is the dial\='s only exit, since
`agent-repl-link--handle-close' ignores its stream\='s end while it
reloads; elisp-build.el calls this even when the reload signalled.  So a
redial that signals still releases the dial: its verdict leaves the
table, the signal is an ERROR, a dial still held is refused as any other
\(the reconnect loop\='s backoff retries it), and the signal propagates.  On 2026-11-23T00:21Z a redial that
signalled left a pending successor held, its primary already ended, and
Emacs without a daemon link for 20 minutes with nothing logged."
  (condition-case err
      (agent-repl-link--redial-after-reload conn build)
    (error
     (remhash conn agent-repl-link--verdicts)
     (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial-signalled address={address} build={build} error={error}"
                        :address (prin1-to-string (agent-repl-connect-connection-address conn)) :build (prin1-to-string build) :error (prin1-to-string (error-message-string err)))
     (when (agent-repl-link--dial-held-p conn)
       (agent-repl-link--handle-dial-close
        conn :error (list :error "the redial after the elisp reload signalled")))
     (signal (car err) (cdr err)))))

(defun agent-repl-link--redial-after-reload (conn build)
  "Dial CONN\='s role again: the reload its stale verdict pushed, to BUILD, ran.
CONN\='s stream is over, so its own close is not waited for.  A dial no
longer held (a newer announcement superseded it, the link was torn down)
is only closed.  A reload that did not leave this Emacs at BUILD is
recorded at ERROR and the dial is refused as any other, so the reconnect
loop\='s backoff, never a tight loop, retries it.  A redial that fails to
stand is refused the same way."
  (let ((verdict (gethash conn agent-repl-link--verdicts))
        (loaded (agent-repl-elisp-build)))
    (remhash conn agent-repl-link--verdicts)
    (cond
     ((not (agent-repl-link--dial-held-p conn))
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial-superseded address={address} build={build}"
                        :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (agent-repl-connect-close conn))
     ((not (string= loaded build))
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces")
                         "elisp.link.reload-left-stale address={address} pushed={pushed} loaded={loaded}"
                         :address (prin1-to-string (plist-get verdict :address)) :pushed (prin1-to-string build) :loaded (prin1-to-string loaded))
      (agent-repl-link--handle-dial-close
       conn :error (list :error "the elisp reload did not leave this Emacs at the pushed build")))
     (t
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial address={address} build={build}"
                        :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (funcall (plist-get verdict :redial))
      (if (agent-repl-link--dial-held-p conn)
          (agent-repl-link--handle-dial-close
           conn :error (list :error "the redial after the elisp reload did not stand"))
        (agent-repl-connect-close conn))))))

(defun agent-repl-link--faults-standing (standing)
  "Surface every fault in STANDING this Emacs has not surfaced before.
STANDING is a decoded `DaemonFaultsStanding': the daemon's WHOLE set of
standing loud faults, the ones every client surfaces (a failed deploy and
a failed deploy's rollback, whoever started the deploy -- this Emacs, the
CLI or a landing).  Each new fault is an ERROR record carrying its id, its
line and its typed fault, and the new faults' lines are echoed together
in ONE minibuffer line, the daemon's own words after `agent-repl: '.  A
fault already surfaced is recorded at debug and never echoed again, which
is what makes a resubscribe's replay silent."
  (let ((central '(:agent-repl-central "the resident daemon link spans workspaces"))
        (faults (plist-get standing :faults))
        fresh)
    (dolist (fault faults)
      (let ((id (plist-get fault :fault-id)))
        (if (gethash id agent-repl-link--surfaced-faults)
            (agent-repl--log central "elisp.link.fault-already-surfaced fault-id={fault_id}" :fault_id id)
          (puthash id t agent-repl-link--surfaced-faults)
          (push fault fresh))))
    (setq fresh (nreverse fresh))
    (dolist (fault fresh)
      (agent-repl--error central
                         "elisp.link.daemon-fault fault-id={fault_id} line={line} opened-at-ms={opened_at_ms} fault={fault}"
                         :fault_id (plist-get fault :fault-id) :line (prin1-to-string (plist-get fault :line))
                         :opened_at_ms (prin1-to-string (plist-get fault :opened-at-ms)) :fault (prin1-to-string (plist-get fault :fault))))
    (when fresh
      (message "agent-repl: %s"
               (mapconcat (lambda (fault) (plist-get fault :line)) fresh "; ")))
    (agent-repl--log central "elisp.link.faults-standing standing={standing} surfaced={surfaced}"
                     :standing (length faults) :surfaced (length fresh))))

(defun agent-repl-link--shutdown-announced (conn announcement)
  "React to a `shutdown_announced' ANNOUNCEMENT received on CONN.
With an address a successor is already listening and Emacs DUAL ATTACHES;
without one this is a plain bounce and the only act is to size the quiet
window from the announced instants."
  (let ((address (plist-get announcement :address))
        (cause (plist-get announcement :cause))
        (outage (or (plist-get announcement :expected-outage-ms) 0))
        (minted (or (plist-get announcement :minted-at-ms) 0)))
    (if address
        (agent-repl-link--attach-successor conn address cause t)
      (setq agent-repl-link--quiet-until-ms (+ minted outage)
            agent-repl-link--bounce-cause cause)
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces")
                        "elisp.link.plain-bounce cause={cause} minted-at-ms={minted_at_ms} expected-outage-ms={expected_outage_ms} quiet-until-ms={quiet_until_ms}"
                        :cause (prin1-to-string (plist-get cause :arm)) :minted_at_ms (prin1-to-string minted) :expected_outage_ms (prin1-to-string outage)
                        :quiet_until_ms (prin1-to-string agent-repl-link--quiet-until-ms))
      (agent-repl-link--refresh-indicator))))

(defun agent-repl-link--attach-successor (old address cause &optional announced)
  "Dual-attach to the successor daemon at ADDRESS announced on OLD.
The old connection is KEPT: until each workspace is transferred it is the
daemon still serving it.  Re-announcements are idempotent — an already
attached successor at the same address is a no-op, never a second
connection.  ANNOUNCED non-nil says ADDRESS rode a `shutdown_announced'
on OLD\='s own stream rather than a per-workspace refusal.

A SUCCESSOR IS NEVER THE PRIMARY\='S OWN DAEMON.  Regression, 2026-11-15:
a `transferring_away' the outgoing daemon answered after the handover
completed named the daemon just promoted, the link dialed it as a
successor of itself, and that successor -- a handover no daemon would
ever end -- refused the next deploy\='s real one, stranding the link on a
dead daemon.  An ADDRESS the live primary stands on attaches nothing.

THE SERVING DAEMON\='S ANNOUNCEMENT IS THE LATEST WORD.  An UNACCEPTED
successor at another address is superseded by it: the dial is dropped and
ADDRESS dialed instead.  An ACCEPTED one at another address is refused
loudly (audit-3 #8), as is any changed address a refusal names (audit-3
#30): workspaces may already stand on it."
  (let ((attached (or agent-repl-link--successor agent-repl-link--pending-successor))
        (live (agent-repl-link-live)))
    (cond
     ((agent-repl-connect-connection-at-p live address)
      ;; THE DAEMONS SHARE ONE ADDRESS when a stand-down names the primary\'s
      ;; own: the incumbent forwards a transferred workspace\'s calls, and the
      ;; primary\'s end dials this address afresh (`agent-repl-link--shared-reconnect').
      (when announced (setq agent-repl-link--shared-handover t))
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-is-primary address={address} announced={announced}"
                        :address (prin1-to-string address) :announced (prin1-to-string (and announced t))))
     ((and attached (not (agent-repl-connect-connection-alive-p attached)))
      ;; A CLOSED SUCCESSOR BLOCKS NOTHING: its handover is over.
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-dead-dropped address={address} new={new}"
                        :address (prin1-to-string (agent-repl-connect-connection-address attached)) :new (prin1-to-string address))
      (agent-repl-link--drop-standing-successor)
      (agent-repl-link--attach-successor old address cause announced))
     ((and attached live
           (or (eq attached live)
               (agent-repl-connect-connection-at-p
                attached (agent-repl-connect-connection-address live))))
      ;; THE PRIMARY RECORDED AS ITS OWN SUCCESSOR: the guard above makes it
      ;; unrepresentable, so reaching here is a breach.  It is said at ERROR
      ;; and dropped, because a handover no daemon will ever end must not
      ;; refuse the real one.
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-was-primary-dropped address={address} new={new}"
                         :address (prin1-to-string (agent-repl-connect-connection-address attached)) :new (prin1-to-string address))
      (agent-repl-link--drop-standing-successor)
      (agent-repl-link--attach-successor old address cause announced))
     ((agent-repl-connect-connection-at-p attached address)
      (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-already-attached address={address}" :address (prin1-to-string address)))
     ((and announced
           attached
           (eq attached agent-repl-link--pending-successor)
           (eq old agent-repl-link--primary))
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-superseded old={old} new={new}"
                        :old (prin1-to-string (agent-repl-connect-connection-address attached)) :new (prin1-to-string address))
      (agent-repl-link--drop-standing-successor)
      (agent-repl-link--dial-successor old address cause))
     (attached
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-address-changed old={old} new={new}"
                         :old (prin1-to-string (agent-repl-connect-connection-address attached))
                         :new (prin1-to-string address)))
     (t (agent-repl-link--dial-successor old address cause)))))

(defun agent-repl-link--drop-standing-successor ()
  "Forget the standing successor, accepted or pending, and close it.
Its handover is over, so nothing may be guarded against it.  The close
cancels its stream, which then matches no slot and is recorded stale."
  (let ((conn (or agent-repl-link--successor agent-repl-link--pending-successor)))
    (setq agent-repl-link--successor nil
          agent-repl-link--successor-stream nil
          agent-repl-link--pending-successor nil
          agent-repl-link--pending-successor-stream nil)
    (when conn (agent-repl-connect-close conn))))

(defun agent-repl-link--dial-successor (old address cause)
  "Stand an unaccepted successor dial at ADDRESS, announced on OLD with CAUSE."
  (let* (conn
         (opened (agent-repl-link--open
                  address
                  (lambda () (agent-repl-link--accept-successor conn old address cause))
                  (lambda () (agent-repl-link--dial-successor old address cause)))))
    (setq conn (car opened))
    (if (null opened)
        (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-attach-failed address={address} cause={cause}"
                           :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
      (setq agent-repl-link--pending-successor (car opened)
            agent-repl-link--pending-successor-stream (cdr opened))
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-pending address={address} cause={cause}"
                        :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm))))))

(defun agent-repl-link-dial-successor (address)
  "Dial the successor daemon at ADDRESS outside a shutdown announcement.
A PER-WORKSPACE rpc can refuse with `transferring_away{address}' before
this Emacs has seen the daemon-scoped announcement at all — the refusal
is then the first news of the handover, and the address it carries is the
same fact the announcement would have carried.  Idempotent by address,
exactly like the announced path: an already attached or already pending
successor at ADDRESS is a no-op.  Returns `agent-repl-link-successor',
which is still nil while the dial awaits acceptance."
  (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.dial-successor address={address}" :address (prin1-to-string address))
  (agent-repl-link--attach-successor (agent-repl-link-primary) address nil)
  (agent-repl-link-successor))

(defun agent-repl-link--accept-successor (conn old address cause)
  "Record the successor CONN at ADDRESS as ADOPTABLE: it ACCEPTED its watch.
Announced on OLD with CAUSE.  CONN is the dial that accepted, so a dial
already dropped (superseded, or dead) can never accept the one that
replaced it.  Until this runs `agent-repl-link-successor'
answers nil, so host.el cannot send an adopt to a daemon that has not
proven it is listening; from here the handover hooks run with both
connections.  When the old daemon\='s stream already ended
\=(`agent-repl-link--primary-ended') the handover is complete as well, so
the successor is promoted at once: the order in which Emacs reads the
old end and this acceptance changes nothing a consumer sees.  A successor
dialed while the link was down (OLD nil) is the link itself now."
  (if (not (and conn (eq conn agent-repl-link--pending-successor)))
      (agent-repl--warn '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-accept-without-pending address={address} pending={pending}"
                        :address (prin1-to-string address) :pending (prin1-to-string (and agent-repl-link--pending-successor
                                     (agent-repl-connect-connection-address
                                      agent-repl-link--pending-successor))))
    (setq agent-repl-link--successor agent-repl-link--pending-successor
          agent-repl-link--successor-stream agent-repl-link--pending-successor-stream
          agent-repl-link--pending-successor nil
          agent-repl-link--pending-successor-stream nil)
    (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-accepted address={address} cause={cause}"
                      :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
    (cond
     (agent-repl-link--primary
      (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.handover-announced address={address} cause={cause}"
                        :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
      (agent-repl-link--run-hook 'agent-repl-link-handover-functions
                                 old agent-repl-link--successor)
      (when agent-repl-link--primary-ended
        (agent-repl-link--complete-handover agent-repl-link--primary-ended)))
     (old
      ;; A primary that ended with a successor pending stays the primary
      ;; until the acceptance, so the one it was announced on cannot be gone.
      (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.successor-accepted-primary-vanished address={address} old={old}"
                         :address (prin1-to-string address) :old (prin1-to-string (agent-repl-connect-connection-address old)))
      (error "agent-repl: the successor at %s was accepted after its announcing primary %s vanished"
             address (agent-repl-connect-connection-address old)))
     (t (agent-repl-link--successor-becomes-link address)))))

(defun agent-repl-link--successor-becomes-link (address)
  "Make the successor at ADDRESS the link: it was dialed while the link was down.
A per-workspace rpc answered `transferring_away' after the primary went
down, so the successor is the live daemon and nothing stands to hand
over from.  It is a link-up like any other, so the reconnect loop and any
transport it left awaiting acceptance are retired: one link, never two."
  (let ((pending agent-repl-link--pending))
    (setq agent-repl-link--primary agent-repl-link--successor
          agent-repl-link--primary-stream agent-repl-link--successor-stream
          agent-repl-link--successor nil
          agent-repl-link--successor-stream nil
          agent-repl-link--pending nil
          agent-repl-link--pending-stream nil
          agent-repl-link--pending-reconnect-p nil)
    (when pending (agent-repl-connect-close pending))
    (agent-repl-link--stood-up (agent-repl--log-msg "elisp.link.successor-became-link address={address} retired-pending={retired_pending}"
                               :address (prin1-to-string address) :retired_pending (prin1-to-string (and pending (agent-repl-connect-connection-address pending)))))))

(defun agent-repl-link--drain-scheduled (schedule)
  "Record the standing drain SCHEDULE and redraw the indicator."
  (setq agent-repl-link-drain schedule)
  (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.drain-scheduled at-ms={at_ms} reason={reason}"
                    :at_ms (prin1-to-string (plist-get schedule :at-ms))
                    :reason (prin1-to-string (plist-get (plist-get schedule :reason) :arm)))
  (agent-repl-link--refresh-indicator)
  (agent-repl-link--run-hook 'agent-repl-link-drain-functions agent-repl-link-drain))

(defun agent-repl-link--drain-cancelled ()
  "Drop the standing drain schedule and take the indicator down."
  (setq agent-repl-link-drain nil)
  (agent-repl--info '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.drain-cancelled")
  (agent-repl-link--refresh-indicator)
  (agent-repl-link--run-hook 'agent-repl-link-drain-functions nil))

;;;; ---- The indicator ----

(defun agent-repl-link--reason-text (reason)
  "Return the human phrase for a decoded `DrainReason' REASON.
The arm IS the reason; only the operator arm carries prose, and its note
is REQUIRED non-blank at the request, so an empty one is a breach worth
naming rather than an empty segment."
  (let ((arm (plist-get reason :arm))
        (value (plist-get reason :value)))
    (pcase arm
      (:deploy "deploy")
      (:maintenance "maintenance")
      (:operator
       (let ((note (plist-get value :note)))
         (if (and (stringp note) (not (string-blank-p note)))
             note
           (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.drain-operator-note-blank reason={reason}" :reason (prin1-to-string reason))
           "operator")))
      (_
       (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.drain-reason-unknown arm={arm}" :arm (prin1-to-string arm))
       "unknown"))))

(defun agent-repl-link--cause-text (cause)
  "Return the human phrase for the decoded `DaemonShutdownCause' CAUSE.
THE ARM IS THE CAUSE, and two of the three arms carry a further arm the
user is owed: `scheduled_drain{reason}' and `immediate{reason}' each name
a `DrainReason', so the phrase names the REASON (deploy, maintenance, the
operator\='s own note) beside the arm instead of a fixed word that would
leave every drain reading alike.  `self_merge_rollout' carries nothing —
the arm is the whole fact there."
  (let ((arm (plist-get cause :arm))
        (value (plist-get cause :value)))
    (pcase arm
      (:self-merge-rollout "self-merge rollout")
      (:scheduled-drain
       (format "scheduled drain: %s"
               (agent-repl-link--reason-text (plist-get value :reason))))
      (:immediate
       (format "immediate: %s"
               (agent-repl-link--reason-text (plist-get value :reason))))
      (_
       (agent-repl--error '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.shutdown-cause-unknown arm={arm}" :arm (prin1-to-string arm))
       "unknown"))))

(defun agent-repl-link--compute-drain-segment ()
  "Return the mode-line text for the standing drain or bounce, or nil.
A standing drain reads \"drain HH:MM · <reason>\"; a plain bounce being
waited out reads \"daemon restarting (<cause>)\".  Nil when neither
stands, which is what keeps the segment off the mode line entirely."
  (cond
   (agent-repl-link-drain
    (let ((at-ms (plist-get agent-repl-link-drain :at-ms)))
      (format "drain %s · %s"
              (format-time-string "%H:%M" (seconds-to-time (/ at-ms 1000.0)))
              (agent-repl-link--reason-text
               (plist-get agent-repl-link-drain :reason)))))
   ((agent-repl-link--quiet-p)
    (format "daemon restarting (%s)"
            (agent-repl-link--cause-text agent-repl-link--bounce-cause)))
   (t nil)))

(defun agent-repl-link--refresh-indicator ()
  "Recompute `agent-repl-link-drain-segment' and log what it now says."
  (setq agent-repl-link-drain-segment (agent-repl-link--compute-drain-segment))
  (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.indicator segment={segment}" :segment (prin1-to-string agent-repl-link-drain-segment))
  (force-mode-line-update t)
  agent-repl-link-drain-segment)

(defun agent-repl-link-install-indicator ()
  "Add the drain segment to `global-mode-string', once.
Idempotent: the segment is the variable itself, so a second install would
draw it twice."
  (let ((current (if (listp global-mode-string)
                     global-mode-string
                   (list global-mode-string))))
    (if (memq 'agent-repl-link-drain-segment current)
        (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.indicator-already-installed")
      (setq global-mode-string
            (append current '(agent-repl-link-drain-segment)))
      (agent-repl--log '(:agent-repl-central "the resident daemon link spans workspaces") "elisp.link.indicator-installed"))))

(agent-repl-link-install-indicator)

(provide 'daemon-link)

;;; daemon-link.el ends here
