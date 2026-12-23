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
;;   `zettel-workspace-link-no-daemon-functions'  no daemon.addr — cold start
;;   `zettel-workspace-link-up-functions' (CONN)  a link stands
;;   `zettel-workspace-link-down-functions' (CONN) the link went down (planned or not)
;;   `zettel-workspace-link-handover-functions' (OLD NEW)  a successor is up
;;   `zettel-workspace-link-drain-functions' (DRAIN)  the drain schedule moved
;;   `zettel-workspace-link-promote-functions' (OLD NEW)  the successor took over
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
;; a daemon is there.  So `zettel-workspace-link--open' returns as soon as the
;; transport exists, but the connection sits PENDING: the primary is marked
;; up, the indicator refreshed and `zettel-workspace-link-up-functions' run only
;; on acceptance.  A pending stream that dies goes straight to the
;; reconnect loop and fires NO down hooks, because it was never up.  The
;; successor is the same story: it becomes adoptable — `zettel-workspace-link-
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
(declare-function zettel-workspace--frontend-link-refused-p "frontend" (operation))
(declare-function zettel-workspace--now-unix-ms "zettel-workspace-core" ())
(declare-function zettel-workspace-thread-requested "threads" ())
(declare-function zettel-workspace-host-notification-clicked "host" (ref))
(declare-function zettel-workspace-host-select-requested "host" (ref &optional narrow-keys))
(declare-function zettel-workspace-host-evaluate "host" (conn request))
(declare-function zettel-workspace-verbs-project-created "verbs" (ref))
(declare-function zettel-workspace-verbs-add-repository-requested "verbs" ())
(declare-function zettel-workspace-persistent-wifi-handle "persistent-wifi" (state))

(declare-function zettel-workspace-connect-read-daemon-addr "connect" ())
(declare-function zettel-workspace-connect-open "connect" (address))
(declare-function zettel-workspace-connect-close "connect" (conn))
(declare-function zettel-workspace-connect-connection-address "connect" (conn))
(declare-function zettel-workspace-connect-connection-at-p "connect" (conn address))
(declare-function zettel-workspace-connect-connection-alive-p "connect" (conn))
(declare-function zettel-workspace-connect-connection-streams "connect" (conn))
(declare-function zettel-workspace-connect-failure-message "connect" (detail))
(declare-function zettel-workspace-rpc-watch-daemon "rpc" (conn on-push on-close &optional on-open))
(declare-function zettel-workspace-mutation-progress-handle "mutation-progress" (progress))
(declare-function zettel-workspace-elisp-reload-handle "elisp-build" (reload &optional on-done))
(declare-function zettel-workspace-elisp-build "elisp-build" ())
(declare-function zettel-workspace-webhost-reload-onto "webhost" (build))

;;;; ---- Customization ----

(defcustom zettel-workspace-link-reconnect-interval-seconds 1.0
  "Seconds between the first reconnect attempts after the link dies.
The poll is a `daemon.addr' read plus one connection attempt, so a short
interval costs nothing while the daemon is coming back; it backs off to
`zettel-workspace-link-reconnect-max-interval-seconds' when it does not."
  :type 'number
  :group 'zettel-workspace)

(defcustom zettel-workspace-link-reconnect-max-interval-seconds 5.0
  "Ceiling the reconnect poll backs off to.
A daemon that is gone for good must not be polled at 1 Hz forever, and a
daemon that comes back is discovered within this bound."
  :type 'number
  :group 'zettel-workspace)

;;;; ---- Hooks ----

(defvar zettel-workspace-link-no-daemon-functions nil
  "Functions run with no arguments when `daemon.addr' names no daemon.
An ABSENT address file is the legal no-daemon state, not an error: the
cold start (daemon.el) hangs here and builds and starts one.")

(defvar zettel-workspace-link-up-functions nil
  "Functions run with the CONNECTION once a `WatchDaemon' stream is ACCEPTED.
Runs on the first connect and after every reconnect — host.el
re-registers and re-subscribes its workspaces, roster.el re-subscribes.
Keyed on the stream's acceptance (its HTTP 200 header block), never on the
spawn: a connection to a dead address spawns fine and would send the whole
fleet's registrations into a void.  It does NOT run for a handover
promotion: nothing was lost there.")

(defvar zettel-workspace-link-down-functions nil
  "Functions run with the CONNECTION when the link goes down.
A client-side cancel is not a death and never reaches here, nor does the
old daemon's stream closing after a handover (that is a promotion).  A
daemon that announced its own ending first is a PLANNED stand-down, which
reaches here too: `zettel-workspace-link-down-planned' says which one a hook is
running for.")

(defvar zettel-workspace-link-down-planned nil
  "Non-nil while `zettel-workspace-link-down-functions' run for an ANNOUNCED
ending.
Bound around the down hooks only, never set: the `WatchDaemon' stream='s
last frame was the daemon='s planned ending
(`zettel-workspace-link--ending-conn'),
so a consumer records the departure at INFO.  Nil is a link that died with
no word from its daemon, which stays the loud record it always was.  A
dynamic binding rather than a second hook argument, so every consumer
written against the one-argument hook keeps working unchanged.")

(defvar zettel-workspace-link-handover-functions nil
  "Functions run with (OLD-CONN NEW-CONN) when a successor daemon is up.
Both connections are live at this point, by design: each workspace keeps
flowing from whichever daemon still owns it until it is transferred.  Run
from the successor's ACCEPTANCE, so NEW-CONN is already proven adoptable
when a hook sees it.")

(defvar zettel-workspace-link-drain-functions nil
  "Functions run with the current value of `zettel-workspace-link-drain'.
Nil means the standing schedule was cancelled.")

(defvar zettel-workspace-link-promote-functions nil
  "Functions run with (OLD-CONN NEW-CONN) when the successor is PROMOTED.
The old daemon dropped its stream after a handover, so NEW-CONN is now the
primary and OLD-CONN is about to be closed.  This is NOT a link-up: every
workspace was already adopted onto the successor and nothing has to be
rebuilt.  What it IS, is the moment every stream that rode the OLD
connection died with it — the roster's above all — so a consumer holding a
connection-scoped stream re-subscribes here and nowhere else.")

(defun zettel-workspace-link--run-hook (hook &rest args)
  "Run HOOK's consumers with ARGS, CONTAINED: one failure cannot cancel the rest.
These hooks are the seam between independent modules, so a consumer that
signals must not silently take the consumers behind it down with it — that
is how a roster stops reconciling because host.el errored.  Every consumer
runs under its own `condition-case'; an error is recorded at ERROR naming
the hook, the consumer and the datum, and the remaining consumers still
run.  Nothing is swallowed: the error is reported, only its propagation is
stopped at this boundary."
  (dolist (consumer (zettel-workspace-link--hook-consumers hook))
    (condition-case err
        (apply consumer args)
      (error
       (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces")
                          "elisp.link.hook-consumer-failed hook={hook} consumer={consumer} error={error}"
                          :hook (prin1-to-string hook) :consumer (prin1-to-string consumer) :error (prin1-to-string err))))))

(defun zettel-workspace-link--hook-consumers (hook)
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

(defvar zettel-workspace-link--primary nil
  "The connection to the daemon currently serving this Emacs, or nil.")

(defvar zettel-workspace-link--successor nil
  "The connection to a JOINING successor daemon during a handover, or nil.")

(defvar zettel-workspace-link--primary-stream nil
  "The `WatchDaemon' stream standing on `zettel-workspace-link--primary'.")

(defvar zettel-workspace-link--successor-stream nil
  "The `WatchDaemon' stream standing on `zettel-workspace-link--successor'.")

(defvar zettel-workspace-link--pending nil
  "A connection whose `WatchDaemon' has not been ACCEPTED yet, or nil.
It becomes `zettel-workspace-link--primary' from connect.el's ON-OPEN and
nowhere else; until then Emacs holds a transport but no proven link.")

(defvar zettel-workspace-link--pending-stream nil
  "The unaccepted `WatchDaemon' stream on `zettel-workspace-link--pending'.")

(defvar zettel-workspace-link--pending-reconnect-p nil
  "Non-nil when `zettel-workspace-link--pending' came from the reconnect loop.
Only the log line differs; it is kept so the record still distinguishes a
cold connect from a recovery.")

(defvar zettel-workspace-link--shared-handover nil
  "Non-nil from a stand-down announcement naming the primary\='s own address.
The daemons share one address through their socket holder, so no second
link is dialed while the incumbent serves: its calls for a transferred
workspace are forwarded to the successor.  When the primary\='s stream
ends, the same address is dialed as the successor, and the daemon that
accepts it next is promoted (`zettel-workspace-link--shared-reconnect').")

(defvar zettel-workspace-link--pending-successor nil
  "A successor connection whose `WatchDaemon' is not ACCEPTED yet, or nil.
`zettel-workspace-link-successor' does NOT answer it: host.el must never adopt
onto a daemon that has not proven it is listening.")

(defvar zettel-workspace-link--pending-successor-stream nil
  "The unaccepted `WatchDaemon' stream on
`zettel-workspace-link--pending-successor'.")

(defvar zettel-workspace-link--verdicts (make-hash-table :test #'eq)
  "Every `WatchDaemon' dial awaiting its elisp verdict: CONN to a plist.
`:address' is the daemon dialed, `:accept' the function that accepts the
link on an `elisp_current' verdict, `:redial' the one that dials the same
role again after a `reload_elisp' verdict's reload, and `:reloading' is
non-nil from that verdict until the redial.  An entry leaves the table on
its verdict, on its stream's close, or at the redial or its signal.")

(defvar zettel-workspace-link--serving-conns (make-hash-table :test #'equal)
  "Address -> connection to a daemon serving workspaces the link does not.
During a rolling handover the incumbent still serves the workspaces the
joining daemon has not adopted, and a `not_yet_adopted' refusal names it,
so those workspaces are viewed there (`zettel-workspace-link-serving-conn').
An entry with no stream left on it is dropped at the next lookup.")

(defvar zettel-workspace-link-drain nil
  "The standing drain schedule, or nil when none is armed.
Shape: `(:at-ms N :reason (:arm KEYWORD :value VALUE))', decoded verbatim
from the `drain_scheduled' push.")

(defvar zettel-workspace-link--surfaced-faults (make-hash-table :test #'equal)
  "The ids of the daemon's loud faults this Emacs has already surfaced.
EACH FAULT ID IS SURFACED ONCE, however often it is re-told: the daemon
replays its standing set to every resubscribing stream (a reconnect, a
handover's successor, a restart of the link), and a failed deploy is one
line in the minibuffer, not one per stream.  It is deliberately NOT reset
by `zettel-workspace-link-teardown' or by a reload of this file: a fault id is
minted once and never reused, so remembering it across the link's
lifetimes costs nothing and forgetting it would echo it again.")

(defvar zettel-workspace-link-drain-segment nil
  "The `global-mode-string' segment drawn for a standing drain or bounce.
A string, or nil when there is nothing to say.  Recomputed by
`zettel-workspace-link--refresh-indicator'; never set by hand.")
(put 'zettel-workspace-link-drain-segment 'risky-local-variable t)

(defvar zettel-workspace-link--quiet-until-ms nil
  "Epoch ms before which the reconnect loop does not poll, or nil.
Set from a plain bounce's `minted_at_ms + expected_outage_ms' — the
announced end of the outage, not a duration, so a LATE receiver waits
what is left rather than the whole window again.")

(defvar zettel-workspace-link--bounce-cause nil
  "The decoded `DaemonShutdownCause' of the plain bounce being waited out.
Nil when no bounce stands.  THE WHOLE CAUSE, not just its arm keyword:
`scheduled_drain' and `immediate' each carry a `DrainReason', and the
indicator names THAT reason rather than a fixed phrase for the arm — the
arm alone would tell the user a drain is happening but never why.")

(defvar zettel-workspace-link--ending-conn nil
  "The connection whose `WatchDaemon' stream carried the planned ending, or nil.
The daemon on it is standing down in a PLANNED exit and the frame was
the stream\='s last (`DaemonStreamEnding'), so the clean end that follows
is recorded at INFO rather than as a link that went down unannounced.")

(defvar zettel-workspace-link--primary-ended nil
  "The close OUTCOME of the primary\='s stream, ended ahead of its successor.
Nil whenever the primary\='s stream stands.  The old daemon announced a
successor on that stream and then dropped it, and Emacs read the drop
before the successor\='s `WatchDaemon' acceptance: the two arrive on
separate processes, in no order Emacs can rely on.  The drop IS the
handover\='s end, so nothing goes down: the acceptance runs the handover
hooks and then promotes (`zettel-workspace-link--accept-successor'), and a
successor that dies unaccepted takes the link down instead.")

(defvar zettel-workspace-link--promotions 0
  "How many successor promotions this Emacs has made: the promotion epoch.
It only ever counts up, in `zettel-workspace-link--promote-successor', BEFORE
the
promote hooks run, so a walk a promotion starts already reads the new
count.  A consumer that recorded the count when it began some work reads
whether a promotion passed while that work was in flight
(`zettel-workspace-link-promotions'), rather than guessing it from which
connections happen to stand.  Deliberately NOT reset by
`zettel-workspace-link-teardown': an epoch that went back would answer \"no
promotion passed\" for work begun before the teardown.")

(defvar zettel-workspace-link--reconnect-timer nil
  "The pending reconnect timer, or nil when no reconnect is scheduled.")

(defvar zettel-workspace-link--reconnect-interval nil
  "Seconds the next reconnect poll waits; grows toward the ceiling.")

;;;; ---- Accessors ----

(defun zettel-workspace-link-primary ()
  "Return the connection to the daemon currently serving Emacs, or nil."
  zettel-workspace-link--primary)

(defun zettel-workspace-link-promotions ()
  "Return the promotion epoch: how many successor promotions Emacs made.
Compare a count recorded earlier with this one to know whether a
promotion passed since (`zettel-workspace-link--promotions')."
  zettel-workspace-link--promotions)

(defun zettel-workspace-link-ending-p (conn)
  "Return non-nil when CONN\='s daemon announced its own planned ending.
Its `WatchDaemon' stream carried the `ending' frame, so the daemon on CONN
is standing down and the link-down edge that follows is planned.  A
consumer that lost a stream on CONN waits for that edge rather than
calling a daemon that has said it is leaving."
  (and conn (eq conn zettel-workspace-link--ending-conn)))

(defun zettel-workspace-link-departing-p (live &optional ended-planned-on)
  "Return non-nil when the LIVE daemon has said it is leaving.
Either its link carried the planned ending (`zettel-workspace-link-ending-p'),
or a consumer\='s own stream ended planned on LIVE -- ENDED-PLANNED-ON is
the connection that stream rode, nil when it did not end planned.  Every
stream ends in no fixed order on a stand-down, so a consumer\='s planned
end routinely arrives while the link still names the departing daemon.
THE ONE QUESTION host.el and roster.el ask before re-attaching onto the
live daemon: when it answers non-nil they wait for the link\='s own edge
\=(down then up, or a promotion) instead of calling a daemon that is
leaving."
  (or (zettel-workspace-link-ending-p live)
      (and ended-planned-on (eq ended-planned-on live))))

(defun zettel-workspace-link-successor ()
  "Return the successor daemon's connection during a handover, or nil.
host.el reads this when a workspace's `transferred' push arrives: the
adopt call goes to the SUCCESSOR, and its absence is a contract breach
worth an ERROR rather than an improvised reconnect."
  zettel-workspace-link--successor)

(defun zettel-workspace-link-successor-at (address)
  "Return the ACCEPTED successor connection at ADDRESS, dialing it if needed.
The live primary is returned when it stands at ADDRESS: the handover that
named it is over, and the daemon it named serves Emacs already.  A
successor already standing at ADDRESS is returned as is; otherwise the
dial goes through `zettel-workspace-link-dial-successor', which is idempotent
for the matching address and whose guard wins when a successor stands at
a DIFFERENT address.  Answers nil while the dial is not accepted yet --
the caller then waits for acceptance
(`zettel-workspace-link-on-successor-accepted')
rather than sending anything to an unproven daemon."
  (let ((standing (zettel-workspace-link-successor))
        (live (zettel-workspace-link-live)))
    (cond
     ;; THE DAEMON AT ADDRESS ALREADY SERVES THIS EMACS: a refusal the
     ;; outgoing daemon answered after the handover completed names the
     ;; daemon that is the primary now, and the primary is what the caller
     ;; acts on -- never a second connection recorded as its own successor.
     ((zettel-workspace-connect-connection-at-p live address)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.successor-at-primary address={address}" :address (prin1-to-string address))
      live)
     ((zettel-workspace-connect-connection-at-p standing address)
      standing)
     (t (zettel-workspace-link-dial-successor address)))))

(defun zettel-workspace-link-on-successor-accepted (fn)
  "Call FN with the successor's connection once its `WatchDaemon' is ACCEPTED.
NO BUSY LOOP AND NO POLL: ONE self-removing function hangs on
`zettel-workspace-link-handover-functions', and the acceptance itself wakes it.
A successor that never arrives never wakes it.  The one spelling of that
wait for every caller that may act on a successor only once it is proven."
  (let (once)
    (setq once (lambda (_old new)
                 (remove-hook 'zettel-workspace-link-handover-functions once)
                 (funcall fn new)))
    (add-hook 'zettel-workspace-link-handover-functions once)))

(defun zettel-workspace-link-successor-pending-p ()
  "Return non-nil while a successor dial stands but is NOT accepted yet.

`zettel-workspace-link-successor' answers nil throughout that window, and the
two nils mean opposite things: a PENDING successor is a daemon whose
address the announcement already named and whose `WatchDaemon' is on its
way up, while no pending successor at all is the contract breach the
announcement order forbids.  host.el needs the distinction because the
outgoing daemon pushes `transferred' as soon as a workspace falls free —
which is routinely BEFORE this Emacs has read the announcement, let alone
been accepted by the successor — so a transfer that lands in this window
has to WAIT for the acceptance rather than be reported as a breach."
  (and zettel-workspace-link--pending-successor t))

(defun zettel-workspace-link-up-p ()
  "Return non-nil when a live primary connection stands."
  (and zettel-workspace-link--primary
       (zettel-workspace-connect-connection-alive-p zettel-workspace-link--primary)
       t))

(defun zettel-workspace-link-held-p ()
  "Return non-nil while this link holds anything that may stand or come back.
A primary, a dial awaiting its verdict, a successor or its dial, or an
armed reconnect loop: each is a way a roster can reach this Emacs, and
`zettel-workspace-link-teardown' ends them all."
  (and (or zettel-workspace-link--primary
           zettel-workspace-link--pending
           zettel-workspace-link--successor
           zettel-workspace-link--pending-successor
           (timerp zettel-workspace-link--reconnect-timer))
       t))

(defun zettel-workspace-link-live ()
  "Return the connection to the LIVE daemon, or nil when no link stands.
THE ONE ANSWER TO \"which daemon serves Emacs now\".  The primary is
resolved from `daemon.addr' (`zettel-workspace-link-connect', the reconnect
loop) or promoted from a successor the old daemon announced, and it is
the primary only once its `WatchDaemon' was ACCEPTED -- so a per-workspace
stream or call that lost its own daemon follows THIS, never an address it
remembers.  Nil while the link is down: the caller waits on
`zettel-workspace-link-up-functions' rather than polling.  A primary whose
connection is closed is never answered."
  (let ((primary zettel-workspace-link--primary))
    (and primary (zettel-workspace-connect-connection-alive-p primary) primary)))

(defun zettel-workspace-link-newest ()
  "Return the connection a DAEMON-WIDE call goes to, or nil while none may take it.
A daemon-wide call (a report to the daemon='s metrics, Emacs='s focus)
belongs to no workspace, so it goes to the daemon that serves NEXT: the
accepted successor during a handover, else the live primary.  It is nil
while a successor is announced but not accepted yet, and while the live
primary has said it is leaving (`zettel-workspace-link-departing-p'): each of
those daemons is about to stop listening, so the caller waits for the
link='s next edge (`zettel-workspace-link-handover-functions',
`zettel-workspace-link-promote-functions' or
`zettel-workspace-link-up-functions')
instead of dialing it.

Regression, 2026-11-16 02:53:13: a latency report went to the daemon a
handover was leaving, which had exited 0.8s before, while its accepted
successor stood: `elisp.connect.dial-failed' at ERROR.  Emacs read the
old daemon='s end 2.7s after it exited, so no order of reads can keep a
call aimed at the leaving daemon safe; aiming it at the successor does."
  (cond
   (zettel-workspace-link--successor)
   ((zettel-workspace-link-successor-pending-p) nil)
   (t (let ((live (zettel-workspace-link-live)))
        (and live (not (zettel-workspace-link-departing-p live)) live)))))

(defun zettel-workspace-link-serving-conn (address)
  "Return a connection to the daemon at ADDRESS, which serves a workspace now.
ADDRESS is the one a `not_yet_adopted' refusal names: the handover\='s
incumbent, still serving what the joining daemon has not adopted.  The
live primary or the accepted successor when either stands at ADDRESS;
otherwise a connection kept for ADDRESS, made on first use.  A
connection is only an address and its streams (`zettel-workspace-connect-open'),
so keeping one costs nothing, and one whose streams all ended (its daemon
exited, its workspaces re-homed) is dropped here rather than reused."
  (let ((primary (zettel-workspace-link-live))
        (successor (zettel-workspace-link-successor)))
    (cond
     ((zettel-workspace-connect-connection-at-p primary address)
      primary)
     ((and (zettel-workspace-connect-connection-at-p successor address)
           (zettel-workspace-connect-connection-alive-p successor))
      successor)
     (t
      (maphash (lambda (kept conn)
                 (unless (or (equal kept address)
                             (and (zettel-workspace-connect-connection-alive-p conn)
                                  (zettel-workspace-connect-connection-streams conn)))
                   (remhash kept zettel-workspace-link--serving-conns)
                   (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                                     "elisp.link.serving-conn-dropped address={address}" :address (prin1-to-string kept))))
               zettel-workspace-link--serving-conns)
      (let ((kept (gethash address zettel-workspace-link--serving-conns)))
        (if (and kept (zettel-workspace-connect-connection-alive-p kept))
            kept
          (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                            "elisp.link.serving-conn-opened address={address}" :address (prin1-to-string address))
          (puthash address (zettel-workspace-connect-open address) zettel-workspace-link--serving-conns)))))))

;;;; ---- Connecting ----

(defun zettel-workspace-link--open (address on-open redial)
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
reload (`zettel-workspace-link--redial-after-reload')."
  (condition-case err
      (let ((conn (zettel-workspace-connect-open address)))
        ;; Recorded BEFORE the stream exists, so no verdict can find it absent.
        (puthash conn (list :address address :accept on-open :redial redial)
                 zettel-workspace-link--verdicts)
        (condition-case stream-err
            (let ((stream (zettel-workspace-rpc-watch-daemon
                           conn
                           (lambda (push) (zettel-workspace-link--handle-push conn push))
                           (lambda (outcome) (zettel-workspace-link--handle-close conn outcome))
                           (lambda ()
                             (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces")
                                              "elisp.link.awaiting-verdict address={address}" :address (prin1-to-string address))))))
              (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.open address={address}" :address (prin1-to-string address))
              (cons conn stream))
          (error
           (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.watch-daemon-failed address={address} error={error}"
                             :address (prin1-to-string address) :error (prin1-to-string stream-err))
           (remhash conn zettel-workspace-link--verdicts)
           (zettel-workspace-connect-close conn)
           nil)))
    (error
     (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.open-failed address={address} error={error}" :address (prin1-to-string address) :error (prin1-to-string err))
     nil)))

(defun zettel-workspace-link-connect ()
  "Discover the daemon and stand the link, or run the no-daemon hooks.
Returns the primary connection, or nil.  An ABSENT `daemon.addr' is the
legal no-daemon state and runs `zettel-workspace-link-no-daemon-functions' —
the cold start's entry point — rather than failing.  An Emacs that cannot
host the gui stands no link (`zettel-workspace--frontend-link-refused-p')."
  (cond
   ((zettel-workspace--frontend-link-refused-p "link-connect")
    nil)
   ((zettel-workspace-link-up-p)
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.connect-noop address={address}"
                     :address (prin1-to-string (zettel-workspace-connect-connection-address zettel-workspace-link--primary)))
    zettel-workspace-link--primary)
   (zettel-workspace-link--pending
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.connect-pending address={address}"
                     :address (prin1-to-string (zettel-workspace-connect-connection-address zettel-workspace-link--pending)))
    zettel-workspace-link--pending)
   (t
    (let ((address (zettel-workspace-connect-read-daemon-addr)))
      (if (null address)
          (progn
            (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.no-daemon")
            (zettel-workspace-link--run-hook 'zettel-workspace-link-no-daemon-functions)
            nil)
        (zettel-workspace-link--open-primary address nil))))))

(defun zettel-workspace-link--open-primary (address reconnect-p)
  "Stand a PENDING primary link on ADDRESS and return its connection, or nil.
RECONNECT-P records that the reconnect loop drove this, for the log line
acceptance later writes.  Nothing is marked up here:
`zettel-workspace-link-up-p'
stays nil and no up hook runs until `zettel-workspace-link--accept-primary'."
  (let ((opened (zettel-workspace-link--open
                 address
                 (lambda () (zettel-workspace-link--accept-primary address))
                 (lambda () (zettel-workspace-link--open-primary address reconnect-p)))))
    (if (null opened)
        (progn
          (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.connect-failed address={address}" :address (prin1-to-string address))
          nil)
      (setq zettel-workspace-link--pending (car opened)
            zettel-workspace-link--pending-stream (cdr opened)
            zettel-workspace-link--pending-reconnect-p reconnect-p)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.open-pending address={address} reconnect={reconnect}"
                        :address (prin1-to-string address) :reconnect (prin1-to-string (and reconnect-p t)))
      zettel-workspace-link--pending)))

(defun zettel-workspace-link--accept-primary (address)
  "Promote the pending connection to primary: the daemon ACCEPTED the watch.
The ONE place the link becomes up.  Everything a standing link owes its
consumers happens here and nowhere else: the reconnect loop is disarmed,
any bounce quiet window is dropped, the indicator is redrawn, and
`zettel-workspace-link-up-functions' run — so no consumer ever registers a
workspace against a connection the daemon never answered."
  (if (null zettel-workspace-link--pending)
      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.accept-without-pending address={address}" :address (prin1-to-string address))
    (setq zettel-workspace-link--primary zettel-workspace-link--pending
          zettel-workspace-link--primary-stream zettel-workspace-link--pending-stream)
    (let ((reconnect-p zettel-workspace-link--pending-reconnect-p))
      (setq zettel-workspace-link--pending nil
            zettel-workspace-link--pending-stream nil
            zettel-workspace-link--pending-reconnect-p nil)
      (zettel-workspace-link--stood-up
       (if reconnect-p
           (zettel-workspace--log-msg "elisp.link.reconnected address={address}"
                                :address (prin1-to-string address))
         (zettel-workspace--log-msg "elisp.link.up address={address}"
                              :address (prin1-to-string address)))))))

(defun zettel-workspace-link--stood-up (message)
  "Do what every link-up owes its consumers, once the primary is set.
The reconnect loop is disarmed, any bounce quiet window is dropped, the
indicator is redrawn, the link-up is recorded at INFO as MESSAGE (a log
message the caller words, `zettel-workspace--log-msg', so the site is its own),
and `zettel-workspace-link-up-functions' run with the primary.  The one walk
for every way the link comes up, so none of them can skip a step."
  (zettel-workspace-link--cancel-reconnect)
  (setq zettel-workspace-link--quiet-until-ms nil
        zettel-workspace-link--bounce-cause nil)
  (zettel-workspace-link--refresh-indicator)
  (apply #'zettel-workspace--emit-info '(:zettel-workspace-central "the resident daemon link spans workspaces")
         message)
  (zettel-workspace-link--run-hook 'zettel-workspace-link-up-functions zettel-workspace-link--primary))

(defun zettel-workspace-link-teardown ()
  "Close every connection this link holds and forget all of its state.
The client-side close is the graceful one: each standing stream's
ON-CLOSE runs with `(:cancelled)', which this file treats as normal."
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.teardown primary={primary} successor={successor}"
                    :primary (if zettel-workspace-link--primary "t" "nil")
                    :successor (if zettel-workspace-link--successor "t" "nil"))
  (zettel-workspace-link--cancel-reconnect)
  (let ((conns (delq nil (list zettel-workspace-link--primary
                               zettel-workspace-link--pending
                               zettel-workspace-link--successor
                               zettel-workspace-link--pending-successor))))
    (setq zettel-workspace-link--primary nil
          zettel-workspace-link--primary-stream nil
          zettel-workspace-link--pending nil
          zettel-workspace-link--pending-stream nil
          zettel-workspace-link--pending-reconnect-p nil
          zettel-workspace-link--successor nil
          zettel-workspace-link--successor-stream nil
          zettel-workspace-link--pending-successor nil
          zettel-workspace-link--pending-successor-stream nil
          zettel-workspace-link--quiet-until-ms nil
          zettel-workspace-link--bounce-cause nil
          zettel-workspace-link--ending-conn nil
          zettel-workspace-link--primary-ended nil
          zettel-workspace-link--shared-handover nil
          zettel-workspace-link-drain nil)
    (clrhash zettel-workspace-link--verdicts)
    (dolist (conn conns) (zettel-workspace-connect-close conn)))
  (zettel-workspace-link--refresh-indicator))

;;;; ---- The reconnect loop ----

(defun zettel-workspace-link--cancel-reconnect ()
  "Cancel any pending reconnect timer and reset the backoff."
  (when (timerp zettel-workspace-link--reconnect-timer)
    (cancel-timer zettel-workspace-link--reconnect-timer))
  (setq zettel-workspace-link--reconnect-timer nil
        zettel-workspace-link--reconnect-interval nil))

(defun zettel-workspace-link--next-interval ()
  "Return the seconds the next reconnect poll waits, growing the backoff."
  (let ((interval (or zettel-workspace-link--reconnect-interval
                      zettel-workspace-link-reconnect-interval-seconds)))
    (setq zettel-workspace-link--reconnect-interval
          (min zettel-workspace-link-reconnect-max-interval-seconds (* 2 interval)))
    interval))

(defun zettel-workspace-link--schedule-reconnect ()
  "Arm the reconnect poll, replacing any timer already pending."
  (when (timerp zettel-workspace-link--reconnect-timer)
    (cancel-timer zettel-workspace-link--reconnect-timer))
  (let ((interval (zettel-workspace-link--next-interval)))
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-scheduled interval={interval} quiet-until={quiet_until}"
                     :interval (format "%.3f" interval) :quiet_until (prin1-to-string zettel-workspace-link--quiet-until-ms))
    (setq zettel-workspace-link--reconnect-timer
          (run-with-timer interval nil #'zettel-workspace-link--reconnect-tick))))

(defun zettel-workspace-link--quiet-p ()
  "Return non-nil while the announced plain-bounce outage has not elapsed."
  (and zettel-workspace-link--quiet-until-ms
       (< (zettel-workspace--now-unix-ms) zettel-workspace-link--quiet-until-ms)))

(defvar zettel-workspace-link-daemon-gone-function nil
  "Function of no arguments answering non-nil when NO daemon is alive.
daemon.el sets it to its boot-claim probe: the kernel lock on
`daemon.lock\=' that a daemon holds for its whole life and releases only
when its process ends, a crash included.  Nil (no probe installed) answers
that a daemon may be alive.")

(defun zettel-workspace-link--daemon-gone-p ()
  "Return non-nil when `zettel-workspace-link-daemon-gone-function' says no daemon
lives."
  (and zettel-workspace-link-daemon-gone-function
       (funcall zettel-workspace-link-daemon-gone-function)))

(defun zettel-workspace-link--abandon-pending ()
  "Close the transport still waiting to be accepted, and forget it."
  (when zettel-workspace-link--pending
    (zettel-workspace-connect-close zettel-workspace-link--pending))
  (setq zettel-workspace-link--pending nil
        zettel-workspace-link--pending-stream nil
        zettel-workspace-link--pending-reconnect-p nil))

(defun zettel-workspace-link--reconnect-tick ()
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
\(`zettel-workspace--frontend-link-refused-p'): the loop is a way back to a
link as much as `zettel-workspace-link-connect' is."
  (setq zettel-workspace-link--reconnect-timer nil)
  (cond
   ((zettel-workspace--frontend-link-refused-p "link-reconnect")
    (zettel-workspace-link--cancel-reconnect))
   ((zettel-workspace-link-up-p)
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-already-up")
    (zettel-workspace-link--cancel-reconnect))
   ((zettel-workspace-link--quiet-p)
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-quiet until={until} now={now}"
                     :until (prin1-to-string zettel-workspace-link--quiet-until-ms) :now (prin1-to-string (zettel-workspace--now-unix-ms)))
    (zettel-workspace-link--schedule-reconnect))
   ((zettel-workspace-link--daemon-gone-p)
    (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-daemon-gone pending={pending}"
                      :pending (prin1-to-string (and zettel-workspace-link--pending t)))
    (zettel-workspace-link--abandon-pending)
    (zettel-workspace-link--run-hook 'zettel-workspace-link-no-daemon-functions)
    (zettel-workspace-link--schedule-reconnect))
   (zettel-workspace-link--pending
    ;; A transport is already standing and waiting to be accepted; a second
    ;; one would race it and leave an orphan.
    (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-pending")
    (zettel-workspace-link--schedule-reconnect))
   (t
    (let ((address (condition-case err
                       (zettel-workspace-connect-read-daemon-addr)
                     (error
                      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-addr-unreadable error={error}" :error (prin1-to-string err))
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
            (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-no-daemon")
            (zettel-workspace-link--run-hook 'zettel-workspace-link-no-daemon-functions)
            (zettel-workspace-link--schedule-reconnect))
        (if (zettel-workspace-link--open-primary address t)
            (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-awaiting-acceptance address={address}"
                             :address (prin1-to-string address))
          (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.reconnect-refused address={address}" :address (prin1-to-string address))
          (zettel-workspace-link--schedule-reconnect)))))))

;;;; ---- Stream close: death, cancel, promotion ----

(defun zettel-workspace-link--promote-successor ()
  "Make the successor the primary, silently.
No down hooks and no up hooks run: every workspace was adopted onto the
successor as it was transferred, so nothing has to be rebuilt and firing
the reconnect hooks would re-register a fleet that is already registered."
  (let ((old zettel-workspace-link--primary))
    (setq zettel-workspace-link--primary zettel-workspace-link--successor
          zettel-workspace-link--primary-stream zettel-workspace-link--successor-stream
          zettel-workspace-link--successor nil
          zettel-workspace-link--successor-stream nil
          zettel-workspace-link--primary-ended nil
          zettel-workspace-link--promotions (1+ zettel-workspace-link--promotions))
    (when (eq zettel-workspace-link--ending-conn old)
      (setq zettel-workspace-link--ending-conn nil))
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-promoted address={address}"
                      :address (prin1-to-string (zettel-workspace-connect-connection-address zettel-workspace-link--primary)))
    ;; BEFORE the close, and BEFORE any consumer sees the old connection
    ;; die: a promotion kills every stream that rode OLD, so the consumers
    ;; holding connection-scoped streams re-subscribe from here.  This is
    ;; not a link-up and does not pretend to be one -- nothing is
    ;; re-registered, only re-subscribed.
    (zettel-workspace-link--run-hook 'zettel-workspace-link-promote-functions
                               old zettel-workspace-link--primary)
    (when old (zettel-workspace-connect-close old))))

(defun zettel-workspace-link--complete-handover (outcome)
  "Complete the handover: the old primary\='s stream ended with OUTCOME.
The accepted successor is promoted.  The one completion for both orders
in which Emacs reads the old end and the successor\='s acceptance."
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.handover-complete outcome={outcome}" :outcome (prin1-to-string outcome))
  (zettel-workspace-link--promote-successor))

(defun zettel-workspace-link--handle-close (conn outcome)
  "React to the `WatchDaemon' stream on CONN closing with OUTCOME.
OUTCOME is connect.el's vocabulary: `(:cancelled)' is the client's own
graceful close and means nothing here; `(:ended)' is a producer-side end
of a STANDING stream, which the contract calls a transport failure unless
the stream\='s last frame was the planned ending
\(`zettel-workspace-link--ending-conn'), when the link goes down at INFO; and
`(:error DETAIL)' is one already.

A dial whose stale verdict is reloading is the exception: the daemon ends
that stream after its `reload_elisp', and the redial after the reload
replaces it (`zettel-workspace-link--redial-after-reload'), so its end changes
nothing here.  The redial, or its signal, always ends that dial
\(`zettel-workspace-link--after-reload')."
  (let ((kind (car outcome))
        (verdict (gethash conn zettel-workspace-link--verdicts)))
    (if (plist-get verdict :reloading)
        (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                          "elisp.link.reloading-stream-closed address={address} outcome={outcome}"
                          :address (prin1-to-string (plist-get verdict :address)) :outcome (prin1-to-string outcome))
      (remhash conn zettel-workspace-link--verdicts)
      (zettel-workspace-link--handle-dial-close conn kind outcome))))

(defun zettel-workspace-link--handle-dial-close (conn kind outcome)
  "React to the `WatchDaemon' stream on CONN closing with OUTCOME of KIND.
The body of `zettel-workspace-link--handle-close' for every stream it does not
leave to a reload."
  (cond
     ((eq conn zettel-workspace-link--pending)
      ;; A stream that died before it was ACCEPTED was never up, so there is
      ;; nothing to take down: no down hooks, straight back to the poll.
      (setq zettel-workspace-link--pending nil
            zettel-workspace-link--pending-stream nil
            zettel-workspace-link--pending-reconnect-p nil)
      (if (eq kind :cancelled)
          (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.pending-stream-cancelled")
        (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.open-refused address={address} outcome={outcome}"
                          :address (prin1-to-string (zettel-workspace-connect-connection-address conn)) :outcome (prin1-to-string outcome))
        (zettel-workspace-connect-close conn)
        (zettel-workspace-link--schedule-reconnect)))
     ((eq conn zettel-workspace-link--pending-successor)
      ;; The successor died before proving it was listening.  Nothing was
      ;; adopted onto it, by construction, so the old daemon still serves
      ;; everything and the only loss is the handover itself.
      (setq zettel-workspace-link--pending-successor nil
            zettel-workspace-link--pending-successor-stream nil)
      (if (eq kind :cancelled)
          (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.pending-successor-cancelled")
        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-open-refused address={address} outcome={outcome}"
                           :address (prin1-to-string (zettel-workspace-connect-connection-address conn)) :outcome (prin1-to-string outcome))
        (zettel-workspace-connect-close conn))
      ;; The old daemon's stream had already ended, waiting on this
      ;; acceptance to complete the handover: with no successor to promote,
      ;; that end is the link going down after all.
      (when zettel-workspace-link--primary-ended
        (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.handover-abandoned primary-outcome={primary_outcome}"
                          :primary_outcome (prin1-to-string zettel-workspace-link--primary-ended))
        (zettel-workspace-link--primary-ended-down zettel-workspace-link--primary
                                             zettel-workspace-link--primary-ended)))
     ((eq conn zettel-workspace-link--successor)
      ;; The successor died before it took over.  The old daemon still
      ;; owns whatever it has not transferred, so the link is not down —
      ;; but the handover cannot complete, and host.el must not adopt onto
      ;; a corpse.
      ;; Either way the successor is gone: a closed connection is never
      ;; left recorded as the daemon the next handover is guarded against.
      (let ((successor zettel-workspace-link--successor))
        (setq zettel-workspace-link--successor nil
              zettel-workspace-link--successor-stream nil)
        (if (eq kind :cancelled)
            (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-stream-cancelled")
          (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-stream-lost outcome={outcome}" :outcome (prin1-to-string outcome))
          (zettel-workspace-connect-close successor))))
     ((not (eq conn zettel-workspace-link--primary))
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.stale-stream-close address={address} outcome={outcome}"
                      :address (prin1-to-string (zettel-workspace-connect-connection-address conn)) :outcome (prin1-to-string outcome)))
     ((eq kind :cancelled)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.primary-stream-cancelled"))
     (zettel-workspace-link--successor
      ;; The old daemon finished and dropped its stream after a handover.
      (zettel-workspace-link--complete-handover outcome))
     (zettel-workspace-link--pending-successor
      ;; THE OLD DAEMON LEFT BEFORE ITS SUCCESSOR WAS ACCEPTED.  It announced
      ;; the successor on this stream, so this end IS the handover's end,
      ;; only read before the successor's acceptance.  Measured 2026-11-01:
      ;; an Emacs busy for 389ms read the announcement, the ending and this
      ;; close in one batch, ahead of the successor's acceptance, took the
      ;; link down and never ran the handover hooks.  The acceptance
      ;; completes the handover from here.
      (setq zettel-workspace-link--primary-ended outcome)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.primary-ended-before-successor address={address} successor={successor} outcome={outcome}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address conn))
                        :successor (prin1-to-string (zettel-workspace-connect-connection-address zettel-workspace-link--pending-successor))
                        :outcome (prin1-to-string outcome)))
     (zettel-workspace-link--shared-handover
      (zettel-workspace-link--shared-reconnect conn outcome))
     (t (zettel-workspace-link--primary-ended-down conn outcome))))

(defun zettel-workspace-link--shared-reconnect (conn outcome)
  "Dial CONN\='s shared address as the successor: the incumbent stood down.
The connect waits in the socket holder\='s backlog until the daemon that
takes the boot claim accepts it, and that acceptance completes the
handover with OUTCOME as a promotion, which re-attaches every workspace
still on CONN (`zettel-workspace-host-on-link-promote').  Nothing goes down."
  (let ((address (zettel-workspace-connect-connection-address conn)))
    (setq zettel-workspace-link--shared-handover nil
          zettel-workspace-link--primary-ended outcome)
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.shared-handover-redial address={address} outcome={outcome}"
                      :address (prin1-to-string address) :outcome (prin1-to-string outcome))
    (zettel-workspace-link--dial-successor conn address nil)))

(defun zettel-workspace-link--primary-ended-down (conn outcome)
  "Take the link down because the primary CONN\='s stream ended with OUTCOME.
No successor stands to promote.  A stream whose last frame was the
planned ending (`zettel-workspace-link--ending-conn') went down on purpose and
is recorded at INFO; any other end is a loss and is a WARNING."
  (if (and (eq (car outcome) :ended) (eq conn zettel-workspace-link--ending-conn))
      (progn
        ;; THE DAEMON SAID SO FIRST: a planned stand-down with no successor
        ;; to promote.  The same walk as an unannounced loss -- down hooks,
        ;; then the reconnect loop that resolves the live daemon -- at INFO.
        (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.down-planned address={address}"
                          :address (prin1-to-string (zettel-workspace-connect-connection-address conn)))
        (zettel-workspace-link--primary-down conn t))
    (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.down outcome={outcome} address={address}" :outcome (prin1-to-string outcome)
                      :address (prin1-to-string (zettel-workspace-connect-connection-address conn)))
    (zettel-workspace-link--primary-down conn)))

(defun zettel-workspace-link--primary-down (conn &optional planned)
  "Take the link down after the primary CONN\='s stream ended.
The down hooks run, CONN is closed, and the reconnect loop resolves the
live daemon afresh.  The caller has already recorded why.  PLANNED
non-nil says the daemon announced the ending first; the hooks read it as
`zettel-workspace-link-down-planned'."
  (setq zettel-workspace-link--shared-handover nil)
  (setq zettel-workspace-link--primary nil
        zettel-workspace-link--primary-stream nil
        zettel-workspace-link--ending-conn nil
        zettel-workspace-link--primary-ended nil)
  (let ((zettel-workspace-link-down-planned planned))
    (zettel-workspace-link--run-hook 'zettel-workspace-link-down-functions conn))
  (zettel-workspace-connect-close conn)
  (zettel-workspace-link--schedule-reconnect))

;;;; ---- Pushes ----

(defun zettel-workspace-link--handle-push (conn push)
  "Dispatch one decoded `WatchDaemon' PUSH received on CONN."
  (let ((arm (plist-get push :arm))
        (value (plist-get push :value)))
    (pcase arm
      (:shutdown-announced (zettel-workspace-link--shutdown-announced conn value))
      (:drain-scheduled (zettel-workspace-link--drain-scheduled value))
      (:drain-cancelled (zettel-workspace-link--drain-cancelled))
      ;; Workspace-mutation progress rides this daemon-level stream because it
      ;; PRECEDES the workspace's existence; the correlation seat matches it to
      ;; the command that minted its op id.
      (:mutation-progress (zettel-workspace-mutation-progress-handle value))
      ;; This Emacs runs older elisp: the stream's verdict as it connected,
      ;; or a deploy on a link already standing.  elisp-build.el checks the
      ;; root and schedules the load OUT of this process filter.
      (:reload-elisp (zettel-workspace-link--reload-elisp conn value))
      ;; This Emacs runs the checkout's elisp: the stream's verdict, which
      ;; accepts the link.
      (:elisp-current (zettel-workspace-link--elisp-current conn value))
      ;; A deploy found the webhost's chrome view on an older webapp: every
      ;; view is reloaded onto it, on the daemon it belongs on (webhost.el).
      (:reload-webhost (zettel-workspace-webhost-reload-onto (plist-get value :build)))
      ;; The daemon's standing loud faults (a failed deploy, whoever started
      ;; it): each one not yet surfaced is echoed and recorded at ERROR.
      (:faults-standing (zettel-workspace-link--faults-standing value))
      ;; The machine's persistent-wifi standing: persistent-wifi.el keeps it
      ;; and echoes a change.
      (:persistent-wifi (zettel-workspace-persistent-wifi-handle value))
      ;; The sidebar's new-thread button: open the new-thread prompt, OUT of
      ;; this process filter (threads.el).
      (:new-thread-requested (zettel-workspace-thread-requested))
      ;; The sidebar's new-project popup's "Add existing" button: open the
      ;; repository picker, OUT of this process filter (verbs.el).
      (:add-repository-requested (zettel-workspace-verbs-add-repository-requested))
      ;; A banner click, a rail click and an agent's evaluation each name
      ;; their workspace, held by this editor or not, so they ride this
      ;; stream rather than the workspace's host stream (host.el).
      (:notification-clicked (zettel-workspace-host-notification-clicked (plist-get value :workspace)))
      (:select-requested (zettel-workspace-host-select-requested (plist-get value :workspace)
                                                           (plist-get value :narrow-keys)))
      (:evaluate (zettel-workspace-host-evaluate conn value))
      ;; The sidebar's new-project form made a project: stand on its main
      ;; worktree's workspace once its tab arrives (verbs.el).
      (:project-created (zettel-workspace-verbs-project-created (plist-get value :workspace)))
      ;; The daemon is standing down on purpose and this was the stream's
      ;; last frame; `zettel-workspace-link--handle-close' reads the mark.
      (:ending
       (setq zettel-workspace-link--ending-conn conn)
       (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                         "elisp.link.stream-ending address={address}"
                         :address (prin1-to-string (zettel-workspace-connect-connection-address conn))))
      (_ (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.unknown-daemon-push arm={arm} push={push}"
                            :arm (prin1-to-string arm) :push (prin1-to-string push))))))

(defun zettel-workspace-link--elisp-current (conn current)
  "Accept the link on CONN: its verdict CURRENT says this Emacs's elisp is current.
CURRENT is a decoded `DaemonElispCurrent'.  The daemon gives each stream
ONE verdict, its first frame, so a verdict on a stream not awaiting one is
a contract breach: recorded at ERROR and signalled."
  (let ((verdict (gethash conn zettel-workspace-link--verdicts)))
    (when (or (null verdict) (plist-get verdict :reloading))
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces")
                         "elisp.link.verdict-unexpected arm=elisp-current address={address} build={build} reloading={reloading}"
                         :address (prin1-to-string (zettel-workspace-connect-connection-address conn)) :build (prin1-to-string (plist-get current :build)) :reloading (prin1-to-string (and (plist-get verdict :reloading) t)))
      (error "zettel: an elisp_current verdict reached a stream at %s not awaiting one"
             (zettel-workspace-connect-connection-address conn)))
    (remhash conn zettel-workspace-link--verdicts)
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                      "elisp.link.verdict-current address={address} build={build}"
                      :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string (plist-get current :build)))
    (funcall (plist-get verdict :accept))))

(defun zettel-workspace-link--reload-elisp (conn reload)
  "Carry out the `reload_elisp' RELOAD received on CONN.
On a link already accepted it is a deploy='s, and the elisp is reloaded
in place.  On a dial awaiting its verdict it IS the verdict: the daemon
ends the stream after it, so the elisp is reloaded and the same role is
dialed again (`zettel-workspace-link--redial-after-reload'); the redial, or its
signal, always ends the dial (`zettel-workspace-link--after-reload').  A reload
the
elisp refuses (another checkout='s root) leaves the dial to the daemon='s
end, which the reconnect loop takes as any refused dial."
  (let ((verdict (gethash conn zettel-workspace-link--verdicts))
        (build (plist-get reload :build)))
    (cond
     ((null verdict) (zettel-workspace-elisp-reload-handle reload))
     ((plist-get verdict :reloading)
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces")
                         "elisp.link.verdict-unexpected arm=reload-elisp address={address} build={build} reloading=t"
                         :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (error "zettel: a second verdict reached the stream at %s"
             (plist-get verdict :address)))
     (t
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.verdict-stale address={address} running={running} fresh={fresh}"
                        :address (prin1-to-string (plist-get verdict :address)) :running (prin1-to-string (zettel-workspace-elisp-build)) :fresh (prin1-to-string build))
      (puthash conn (plist-put verdict :reloading t) zettel-workspace-link--verdicts)
      (unless (zettel-workspace-elisp-reload-handle
               reload (lambda (_loaded) (zettel-workspace-link--after-reload conn build)))
        (puthash conn (plist-put verdict :reloading nil) zettel-workspace-link--verdicts))))))

(defun zettel-workspace-link--dial-held-p (conn)
  "Return non-nil while CONN is the link\='s pending primary or successor dial."
  (or (eq conn zettel-workspace-link--pending)
      (eq conn zettel-workspace-link--pending-successor)))

(defun zettel-workspace-link--after-reload (conn build)
  "End CONN='s reloading dial once the reload its stale verdict pushed ran.
BUILD is the pushed build.  The redial
(`zettel-workspace-link--redial-after-reload') is the dial='s only exit, since
`zettel-workspace-link--handle-close' ignores its stream='s end while it
reloads; elisp-build.el calls this even when the reload signalled.  So a
redial that signals still releases the dial: its verdict leaves the
table, the signal is an ERROR, a dial still held is refused as any other
(the reconnect loop='s backoff retries it), and the signal propagates.  On
2026-11-23T00:21Z a redial that
signalled left a pending successor held, its primary already ended, and
Emacs without a daemon link for 20 minutes with nothing logged."
  (condition-case err
      (zettel-workspace-link--redial-after-reload conn build)
    (error
     (remhash conn zettel-workspace-link--verdicts)
     (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial-signalled address={address} build={build} error={error}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address conn)) :build (prin1-to-string build) :error (prin1-to-string (error-message-string err)))
     (when (zettel-workspace-link--dial-held-p conn)
       (zettel-workspace-link--handle-dial-close
        conn :error (list :error "the redial after the elisp reload signalled")))
     (signal (car err) (cdr err)))))

(defun zettel-workspace-link--redial-after-reload (conn build)
  "Dial CONN\='s role again: the reload its stale verdict pushed, to BUILD, ran.
CONN\='s stream is over, so its own close is not waited for.  A dial no
longer held (a newer announcement superseded it, the link was torn down)
is only closed.  A reload that did not leave this Emacs at BUILD is
recorded at ERROR and the dial is refused as any other, so the reconnect
loop\='s backoff, never a tight loop, retries it.  A redial that fails to
stand is refused the same way."
  (let ((verdict (gethash conn zettel-workspace-link--verdicts))
        (loaded (zettel-workspace-elisp-build)))
    (remhash conn zettel-workspace-link--verdicts)
    (cond
     ((not (zettel-workspace-link--dial-held-p conn))
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial-superseded address={address} build={build}"
                        :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (zettel-workspace-connect-close conn))
     ((not (string= loaded build))
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces")
                         "elisp.link.reload-left-stale address={address} pushed={pushed} loaded={loaded}"
                         :address (prin1-to-string (plist-get verdict :address)) :pushed (prin1-to-string build) :loaded (prin1-to-string loaded))
      (zettel-workspace-link--handle-dial-close
       conn :error (list :error "the elisp reload did not leave this Emacs at the pushed build")))
     (t
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.reload-redial address={address} build={build}"
                        :address (prin1-to-string (plist-get verdict :address)) :build (prin1-to-string build))
      (funcall (plist-get verdict :redial))
      (if (zettel-workspace-link--dial-held-p conn)
          (zettel-workspace-link--handle-dial-close
           conn :error (list :error "the redial after the elisp reload did not stand"))
        (zettel-workspace-connect-close conn))))))

(defun zettel-workspace-link--faults-standing (standing)
  "Surface every fault in STANDING this Emacs has not surfaced before.
STANDING is a decoded `DaemonFaultsStanding': the daemon's WHOLE set of
standing loud faults, the ones every client surfaces (a failed deploy and
a failed deploy's rollback, whoever started the deploy -- this Emacs, the
CLI or a landing).  Each new fault is an ERROR record carrying its id, its
line and its typed fault, and the new faults' lines are echoed together
in ONE minibuffer line, the daemon's own words after `zettel: '.  A
fault already surfaced is recorded at debug and never echoed again, which
is what makes a resubscribe's replay silent."
  (let ((central '(:zettel-workspace-central "the resident daemon link spans workspaces"))
        (faults (plist-get standing :faults))
        fresh)
    (dolist (fault faults)
      (let ((id (plist-get fault :fault-id)))
        (if (gethash id zettel-workspace-link--surfaced-faults)
            (zettel-workspace--log central "elisp.link.fault-already-surfaced fault-id={fault_id}" :fault_id id)
          (puthash id t zettel-workspace-link--surfaced-faults)
          (push fault fresh))))
    (setq fresh (nreverse fresh))
    (dolist (fault fresh)
      (zettel-workspace--error central
                         "elisp.link.daemon-fault fault-id={fault_id} line={line} opened-at-ms={opened_at_ms} fault={fault}"
                         :fault_id (plist-get fault :fault-id) :line (prin1-to-string (plist-get fault :line))
                         :opened_at_ms (prin1-to-string (plist-get fault :opened-at-ms)) :fault (prin1-to-string (plist-get fault :fault))))
    (when fresh
      (message "zettel: %s"
               (mapconcat (lambda (fault) (plist-get fault :line)) fresh "; ")))
    (zettel-workspace--log central "elisp.link.faults-standing standing={standing} surfaced={surfaced}"
                     :standing (length faults) :surfaced (length fresh))))

(defun zettel-workspace-link--shutdown-announced (conn announcement)
  "React to a `shutdown_announced' ANNOUNCEMENT received on CONN.
With an address a successor is already listening and Emacs DUAL ATTACHES;
without one this is a plain bounce and the only act is to size the quiet
window from the announced instants."
  (let ((address (plist-get announcement :address))
        (cause (plist-get announcement :cause))
        (outage (or (plist-get announcement :expected-outage-ms) 0))
        (minted (or (plist-get announcement :minted-at-ms) 0)))
    (if address
        (zettel-workspace-link--attach-successor conn address cause t)
      (setq zettel-workspace-link--quiet-until-ms (+ minted outage)
            zettel-workspace-link--bounce-cause cause)
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces")
                        "elisp.link.plain-bounce cause={cause} minted-at-ms={minted_at_ms} expected-outage-ms={expected_outage_ms} quiet-until-ms={quiet_until_ms}"
                        :cause (prin1-to-string (plist-get cause :arm)) :minted_at_ms (prin1-to-string minted) :expected_outage_ms (prin1-to-string outage)
                        :quiet_until_ms (prin1-to-string zettel-workspace-link--quiet-until-ms))
      (zettel-workspace-link--refresh-indicator))))

(defun zettel-workspace-link--attach-successor (old address cause &optional announced)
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
  (let ((attached (or zettel-workspace-link--successor zettel-workspace-link--pending-successor))
        (live (zettel-workspace-link-live)))
    (cond
     ((zettel-workspace-connect-connection-at-p live address)
      ;; THE DAEMONS SHARE ONE ADDRESS when a stand-down names the primary\'s
      ;; own: the incumbent forwards a transferred workspace\'s calls, and the
      ;; primary\'s end dials this address afresh (`zettel-workspace-link--shared-reconnect').
      (when announced (setq zettel-workspace-link--shared-handover t))
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-is-primary address={address} announced={announced}"
                        :address (prin1-to-string address) :announced (prin1-to-string (and announced t))))
     ((and attached (not (zettel-workspace-connect-connection-alive-p attached)))
      ;; A CLOSED SUCCESSOR BLOCKS NOTHING: its handover is over.
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-dead-dropped address={address} new={new}"
                        :address (prin1-to-string (zettel-workspace-connect-connection-address attached)) :new (prin1-to-string address))
      (zettel-workspace-link--drop-standing-successor)
      (zettel-workspace-link--attach-successor old address cause announced))
     ((and attached live
           (or (eq attached live)
               (zettel-workspace-connect-connection-at-p
                attached (zettel-workspace-connect-connection-address live))))
      ;; THE PRIMARY RECORDED AS ITS OWN SUCCESSOR: the guard above makes it
      ;; unrepresentable, so reaching here is a breach.  It is said at ERROR
      ;; and dropped, because a handover no daemon will ever end must not
      ;; refuse the real one.
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-was-primary-dropped address={address} new={new}"
                         :address (prin1-to-string (zettel-workspace-connect-connection-address attached)) :new (prin1-to-string address))
      (zettel-workspace-link--drop-standing-successor)
      (zettel-workspace-link--attach-successor old address cause announced))
     ((zettel-workspace-connect-connection-at-p attached address)
      (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-already-attached address={address}" :address (prin1-to-string address)))
     ((and announced
           attached
           (eq attached zettel-workspace-link--pending-successor)
           (eq old zettel-workspace-link--primary))
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-superseded old={old} new={new}"
                        :old (prin1-to-string (zettel-workspace-connect-connection-address attached)) :new (prin1-to-string address))
      (zettel-workspace-link--drop-standing-successor)
      (zettel-workspace-link--dial-successor old address cause))
     (attached
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-address-changed old={old} new={new}"
                         :old (prin1-to-string (zettel-workspace-connect-connection-address attached))
                         :new (prin1-to-string address)))
     (t (zettel-workspace-link--dial-successor old address cause)))))

(defun zettel-workspace-link--drop-standing-successor ()
  "Forget the standing successor, accepted or pending, and close it.
Its handover is over, so nothing may be guarded against it.  The close
cancels its stream, which then matches no slot and is recorded stale."
  (let ((conn (or zettel-workspace-link--successor zettel-workspace-link--pending-successor)))
    (setq zettel-workspace-link--successor nil
          zettel-workspace-link--successor-stream nil
          zettel-workspace-link--pending-successor nil
          zettel-workspace-link--pending-successor-stream nil)
    (when conn (zettel-workspace-connect-close conn))))

(defun zettel-workspace-link--dial-successor (old address cause)
  "Stand an unaccepted successor dial at ADDRESS, announced on OLD with CAUSE."
  (let* (conn
         (opened (zettel-workspace-link--open
                  address
                  (lambda () (zettel-workspace-link--accept-successor conn old address cause))
                  (lambda () (zettel-workspace-link--dial-successor old address cause)))))
    (setq conn (car opened))
    (if (null opened)
        (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-attach-failed address={address} cause={cause}"
                           :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
      (setq zettel-workspace-link--pending-successor (car opened)
            zettel-workspace-link--pending-successor-stream (cdr opened))
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-pending address={address} cause={cause}"
                        :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm))))))

(defun zettel-workspace-link-dial-successor (address)
  "Dial the successor daemon at ADDRESS outside a shutdown announcement.
A PER-WORKSPACE rpc can refuse with `transferring_away{address}' before
this Emacs has seen the daemon-scoped announcement at all — the refusal
is then the first news of the handover, and the address it carries is the
same fact the announcement would have carried.  Idempotent by address,
exactly like the announced path: an already attached or already pending
successor at ADDRESS is a no-op.  Returns `zettel-workspace-link-successor',
which is still nil while the dial awaits acceptance."
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.dial-successor address={address}" :address (prin1-to-string address))
  (zettel-workspace-link--attach-successor (zettel-workspace-link-primary) address nil)
  (zettel-workspace-link-successor))

(defun zettel-workspace-link--accept-successor (conn old address cause)
  "Record the successor CONN at ADDRESS as ADOPTABLE: it ACCEPTED its watch.
Announced on OLD with CAUSE.  CONN is the dial that accepted, so a dial
already dropped (superseded, or dead) can never accept the one that
replaced it.  Until this runs `zettel-workspace-link-successor'
answers nil, so host.el cannot send an adopt to a daemon that has not
proven it is listening; from here the handover hooks run with both
connections.  When the old daemon\='s stream already ended
\=(`zettel-workspace-link--primary-ended') the handover is complete as well, so
the successor is promoted at once: the order in which Emacs reads the
old end and this acceptance changes nothing a consumer sees.  A successor
dialed while the link was down (OLD nil) is the link itself now."
  (if (not (and conn (eq conn zettel-workspace-link--pending-successor)))
      (zettel-workspace--warn '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-accept-without-pending address={address} pending={pending}"
                        :address (prin1-to-string address) :pending (prin1-to-string (and zettel-workspace-link--pending-successor
                                     (zettel-workspace-connect-connection-address
                                      zettel-workspace-link--pending-successor))))
    (setq zettel-workspace-link--successor zettel-workspace-link--pending-successor
          zettel-workspace-link--successor-stream zettel-workspace-link--pending-successor-stream
          zettel-workspace-link--pending-successor nil
          zettel-workspace-link--pending-successor-stream nil)
    (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-accepted address={address} cause={cause}"
                      :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
    (cond
     (zettel-workspace-link--primary
      (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.handover-announced address={address} cause={cause}"
                        :address (prin1-to-string address) :cause (prin1-to-string (plist-get cause :arm)))
      (zettel-workspace-link--run-hook 'zettel-workspace-link-handover-functions
                                 old zettel-workspace-link--successor)
      (when zettel-workspace-link--primary-ended
        (zettel-workspace-link--complete-handover zettel-workspace-link--primary-ended)))
     (old
      ;; A primary that ended with a successor pending stays the primary
      ;; until the acceptance, so the one it was announced on cannot be gone.
      (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.successor-accepted-primary-vanished address={address} old={old}"
                         :address (prin1-to-string address) :old (prin1-to-string (zettel-workspace-connect-connection-address old)))
      (error "zettel: the successor at %s was accepted after its announcing primary %s vanished"
             address (zettel-workspace-connect-connection-address old)))
     (t (zettel-workspace-link--successor-becomes-link address)))))

(defun zettel-workspace-link--successor-becomes-link (address)
  "Make the successor at ADDRESS the link: it was dialed while the link was down.
A per-workspace rpc answered `transferring_away' after the primary went
down, so the successor is the live daemon and nothing stands to hand
over from.  It is a link-up like any other, so the reconnect loop and any
transport it left awaiting acceptance are retired: one link, never two."
  (let ((pending zettel-workspace-link--pending))
    (setq zettel-workspace-link--primary zettel-workspace-link--successor
          zettel-workspace-link--primary-stream zettel-workspace-link--successor-stream
          zettel-workspace-link--successor nil
          zettel-workspace-link--successor-stream nil
          zettel-workspace-link--pending nil
          zettel-workspace-link--pending-stream nil
          zettel-workspace-link--pending-reconnect-p nil)
    (when pending (zettel-workspace-connect-close pending))
    (zettel-workspace-link--stood-up (zettel-workspace--log-msg "elisp.link.successor-became-link address={address} retired-pending={retired_pending}"
                               :address (prin1-to-string address) :retired_pending (prin1-to-string (and pending (zettel-workspace-connect-connection-address pending)))))))

(defun zettel-workspace-link--drain-scheduled (schedule)
  "Record the standing drain SCHEDULE and redraw the indicator."
  (setq zettel-workspace-link-drain schedule)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.drain-scheduled at-ms={at_ms} reason={reason}"
                    :at_ms (prin1-to-string (plist-get schedule :at-ms))
                    :reason (prin1-to-string (plist-get (plist-get schedule :reason) :arm)))
  (zettel-workspace-link--refresh-indicator)
  (zettel-workspace-link--run-hook 'zettel-workspace-link-drain-functions zettel-workspace-link-drain))

(defun zettel-workspace-link--drain-cancelled ()
  "Drop the standing drain schedule and take the indicator down."
  (setq zettel-workspace-link-drain nil)
  (zettel-workspace--info '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.drain-cancelled")
  (zettel-workspace-link--refresh-indicator)
  (zettel-workspace-link--run-hook 'zettel-workspace-link-drain-functions nil))

;;;; ---- The indicator ----

(defun zettel-workspace-link--reason-text (reason)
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
           (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.drain-operator-note-blank reason={reason}" :reason (prin1-to-string reason))
           "operator")))
      (_
       (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.drain-reason-unknown arm={arm}" :arm (prin1-to-string arm))
       "unknown"))))

(defun zettel-workspace-link--cause-text (cause)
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
               (zettel-workspace-link--reason-text (plist-get value :reason))))
      (:immediate
       (format "immediate: %s"
               (zettel-workspace-link--reason-text (plist-get value :reason))))
      (_
       (zettel-workspace--error '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.shutdown-cause-unknown arm={arm}" :arm (prin1-to-string arm))
       "unknown"))))

(defun zettel-workspace-link--compute-drain-segment ()
  "Return the mode-line text for the standing drain or bounce, or nil.
A standing drain reads \"drain HH:MM · <reason>\"; a plain bounce being
waited out reads \"daemon restarting (<cause>)\".  Nil when neither
stands, which is what keeps the segment off the mode line entirely."
  (cond
   (zettel-workspace-link-drain
    (let ((at-ms (plist-get zettel-workspace-link-drain :at-ms)))
      (format "drain %s · %s"
              (format-time-string "%H:%M" (seconds-to-time (/ at-ms 1000.0)))
              (zettel-workspace-link--reason-text
               (plist-get zettel-workspace-link-drain :reason)))))
   ((zettel-workspace-link--quiet-p)
    (format "daemon restarting (%s)"
            (zettel-workspace-link--cause-text zettel-workspace-link--bounce-cause)))
   (t nil)))

(defun zettel-workspace-link--refresh-indicator ()
  "Recompute `zettel-workspace-link-drain-segment' and log what it now says."
  (setq zettel-workspace-link-drain-segment (zettel-workspace-link--compute-drain-segment))
  (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.indicator segment={segment}" :segment (prin1-to-string zettel-workspace-link-drain-segment))
  (force-mode-line-update t)
  zettel-workspace-link-drain-segment)

(defun zettel-workspace-link-install-indicator ()
  "Add the drain segment to `global-mode-string', once.
Idempotent: the segment is the variable itself, so a second install would
draw it twice."
  (let ((current (if (listp global-mode-string)
                     global-mode-string
                   (list global-mode-string))))
    (if (memq 'zettel-workspace-link-drain-segment current)
        (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.indicator-already-installed")
      (setq global-mode-string
            (append current '(zettel-workspace-link-drain-segment)))
      (zettel-workspace--log '(:zettel-workspace-central "the resident daemon link spans workspaces") "elisp.link.indicator-installed"))))

(zettel-workspace-link-install-indicator)

(provide 'daemon-link)

;;; daemon-link.el ends here
