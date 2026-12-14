// Package ladder is THE WORKSPACE STATUS LADDER: the one precedence every
// surface's status is projected from, stated once.
//
// A workspace's status is drawn on three surfaces — the footer strip, the
// roster row (the webapp rail) and the Emacs tab bar, which paints the roster
// row's arm. The owner's ruling (2026-09-28) is that all three ALWAYS show the
// same status, as a structural invariant rather than by coincidence: a footer
// reading `merging` beside a rail reading `merge failed` beside an uncolored
// tab was the report that produced this package.
//
// So the ladder is walked ONCE, by the footer resolver, over every fact the
// daemon holds about the workspace, and the roster row is a PROJECTION of the
// footer's resolved status (resolve/sidebar): it takes the footer's claim and
// draws its own arm within it. The surfaces may differ in DETAIL (the
// footer's substatus and activity line, the roster's finer arms and its
// viewed marker) but never in the coarse claim, because only one of them
// resolves it. FooterClaim and RosterArmClaim below project every arm each
// surface can emit back onto the claim it makes, and the roster asserts its
// projection against the claim the footer resolved.
//
// THE LADDER, strongest claim first:
//
//  1. merging           a merge is IN FLIGHT: queued or running a step. It
//     outranks the link because it is the DAEMON's own fact, knowable
//     whatever the route to the shim is doing, and "the merge pipeline owns
//     the row while it runs" (the roster's standing ruling). Nothing parks
//     (owner ruling, 2026-09-29): a merge that gives up FAILS. A TURN THE
//     SESSION RUNS while the merge is in flight (the merge's configured
//     prompts, conflict resolution, fixing) is drawn as the turn (owner
//     request, 2026-11-15): the rung makes no claim while it runs, so the
//     walk goes on to the turn's own rung, and the merge's claim returns
//     the moment the turn ends. A merge still awaiting the workspace falling
//     free keeps the claim: the turn is what it waits on, and it says so.
//     The roster keeps the merge glyph beside the turn's arm
//     (frontend.v1.RosterRowMergeTurn).
//  2. agent_repl_fault  one of agent-repl's OWN services does not serve THE
//     SESSION: the route to it is severed, dead or failed to start, or its
//     last turn died with agent-repl's machinery. A daemon that is impaired
//     as a whole is not this rung's: it stands on daemon_impaired, at the
//     bottom. SKIPPED WHOLE while the session is PARKED: the idle sweep put
//     the route down itself and a prompt brings it back, so a parked session
//     is idle, not broken.
//  3. starting          the session is BOOTING: its shim is being dialed, or a
//     turn the daemon accepted awaits the bring-up of a route never seen
//     (AwaitingBringUp). An expected step, never a fault (owner ruling,
//     2026-10-13): GREY, and the composer stays open. It keeps the place the
//     bring-up held inside agent_repl_fault, so only a real fault outranks
//     it. It STANDS WHILE PARKED (owner ruling, 2026-10-28: every shim start
//     shows): a parked session coming back, for a keep-alive or a prompt,
//     is booting, and its dialing link is what claims the rung.
//  4. network_fault     this machine cannot reach the network, as the shim
//     tells it apart from an answer the vendor gave. Skipped while PARKED: a
//     parked session asks nothing of the network.
//  5. closing           a close was refused. The roster observes no close
//     refusal, so only the footer ever stands here.
//  6. vendor_fault      agent-repl serves, but the vendor (Claude, the Agent
//     SDK) does not: a vendor start retried, rejected or given up on, an
//     account or vendor block (ClassifyFailure), or a call the vendor is
//     retrying. USABLE: the composer stays open and a prompt is held until
//     the vendor serves.
//  7. merge_failed      the merge failed. TERMINAL: the merge no longer holds
//     the session, so every claim that the workspace is UNUSABLE outranks it,
//     while it outranks everything the session itself is doing.
//  8. merged            the merge landed. Terminal, ranked as merge_failed is.
//  9. degraded          the session serves, but the daemon's view of it is
//     compromised: a shim component dropping or delaying observations, or a
//     taken-back shim that never re-reported its session state. USABLE, so
//     every unusable claim outranks it; SKIPPED while PARKED, as the link is.
//  10. waiting          the session waits on the user: a permission gate
//     (footer and roster `permission`), a question gate (`question`), a
//     cold gate (footer `waiting`, roster `cold_gate`) or an interrupt
//     landing (`waiting`). GREEN, the same green as
//     idle (owner ruling, 2026-10-08): a gate is never drawn as working.
//  11. thinking         a turn is in flight, a context cut included, or a
//     final response is being updated from words highlighted in it.
//  12. daemon_impaired  the DAEMON ITSELF is impaired: a fault stands that
//     costs the session something it needs from the daemon (its prompts
//     directory, its state client, its durable log sink, its own redeploy),
//     drawn as `agent_repl_fault · daemon_impaired` and the roster's
//     `daemon_impaired`. It outranks ONLY idle (owner ruling, 2026-11-13:
//     "daemon impaired should only override the idle status, it shouldn't
//     override the working status"): a daemon-wide fault stands on every
//     workspace at once, and a failed deploy's `successor_spawn_failed` drew
//     every workspace mid-turn as impaired, hiding what each was doing. So
//     every rung that says what the session is doing or what is wrong with
//     IT outranks the daemon's own state. Still BLUE, an agent-repl fault,
//     so it is the one unusable rung ranked below usable ones. SKIPPED while
//     PARKED, as it was when it stood inside agent_repl_fault: a parked
//     session draws idle, and the daemon fault stands on the topbar.
//  13. idle             the foreground is free: a turn end (read or not, a
//     failed one included), detached work running, a wakeup pending, or
//     nothing at all.
//
// THE FAULT DOMAINS (owner ruling, 2026-10-02; docs/protobuf-design/
// startup-and-fault-domains.md): agent_repl_fault > network_fault >
// vendor_fault. The first two are BLUE and close the composer; a vendor fault
// is TURQUOISE and leaves it open. The precedence is the SESSION's faults':
// an impaired daemon, though an agent-repl fault, ranks below them all on its
// own daemon_impaired rung (owner ruling, 2026-11-13).
//
// THE COLORS FOLLOW THE RUNGS (owner rulings, 2026-09-28, 2026-10-02 and
// 2026-10-13): every rung that makes the workspace UNUSABLE —
// agent_repl_fault, network_fault, closing, and daemon_impaired below the
// usable rungs — is blue; starting is grey;
// merging is purple; a usable rung with something wrong — vendor_fault,
// degraded, and idle's failed turn — is turquoise; a terminal merge, failed
// or landed, is green.
//
// Momentary footer statuses sit INSIDE the rung their fact belongs to rather
// than above it: `loading` is a turn taking on context (thinking) and the
// momentary `interrupted` is a turn end (idle).
//
// WHERE THE TWO RESOLVERS' OLD ORDERS DISAGREED, this is what was chosen:
//   - (owner ruling, 2026-10-02) `disconnected` became `agent_repl_fault`,
//     `blocked` became `vendor_fault` and moved below `closing`, and
//     `network_fault` was minted between them;
//   - the footer ranked `disconnected` above every merge state; the roster
//     ranked every merge state above the link. A merge in flight now outranks
//     the link (the daemon owns it and it is knowable
//     regardless), and a terminal merge ranks below it (it is over, and the
//     roster's own ruling scoped its precedence to a merge that "runs");
//   - the footer ranked `blocked` above `merging`; the roster ranked every
//     merge state above `vendor_blocked`. The roster's order stands;
//   - the footer's momentary `interrupted` and `loading` ranked above
//     `blocked` and the merge; they now sit in the idle and thinking rungs;
//   - the roster skipped the merge rungs for a parked session; parking now
//     skips only the link rungs, which is all its ruling ever spoke about;
//   - (owner ruling, 2026-09-28) `blocked` moved above the terminal merge
//     rungs, and a degraded view left the disconnected rung for its own
//     `degraded` rung below them: an unusable workspace outranks every
//     usable one;
//   - (owner ruling, 2026-11-13) an impaired daemon left agent_repl_fault
//     for its own `daemon_impaired` rung just above idle, the one exception
//     to the rule above: the daemon's own state never hides what a session
//     is doing.
//
// ONE WALKER, NOT TWO FED ALIKE. The roster once walked this ladder over its
// own facts beside the footer, and a fact fed to only one of them moved that
// surface alone: a standing daemon fault drew the strip blue while the rail
// and the tab read red (owner report, 2026-10-08). Projecting the roster from
// the footer makes such a fact unable to split the surfaces, whichever
// resolver it reaches.
package ladder

// Claim is one coarse workspace status: a rung of the ladder.
type Claim string

// The rungs, named as the arms that draw them are.
const (
	// Merging is a merge in flight.
	Merging Claim = "merging"
	// AgentReplFault is one of agent-repl's own services not serving.
	AgentReplFault Claim = "agent_repl_fault"
	// Starting is the session booting: an expected step, never a fault.
	Starting Claim = "starting"
	// NetworkFault is this machine unable to reach the network.
	NetworkFault Claim = "network_fault"
	// Finishing is a refused or standing finish.
	Finishing Claim = "finishing"
	// VendorFault is the vendor unable to serve while agent-repl serves.
	VendorFault Claim = "vendor_fault"
	// MergeFailed is a failed merge.
	MergeFailed Claim = "merge_failed"
	// Merged is a landed merge.
	Merged Claim = "merged"
	// Degraded is a serving session whose view is compromised.
	Degraded Claim = "degraded"
	// Waiting is the session waiting on the user.
	Waiting Claim = "waiting"
	// Thinking is a turn in flight.
	Thinking Claim = "thinking"
	// DaemonImpaired is the daemon itself unable to give a service the
	// session needs; it outranks only idle.
	DaemonImpaired Claim = "daemon_impaired"
	// Idle is a free foreground.
	Idle Claim = "idle"
)

// Inactive is NOT a rung. It is the roster's `inactive` row — INCIDENTALLY
// inactive (owner ruling, 2026-10-13): registered with no open perspective and
// nothing live behind it, or being opened by the editor right now (the row's
// `opening` marker) — which dominates the whole ladder on the roster, and
// which no footer is ever drawn for: a workspace with no perspective, or one
// still opening, has no strip to disagree with.
const Inactive Claim = "inactive"

// Order is the ladder, strongest claim first. It is the ONE statement of the
// precedence; the package comment explains every position.
var Order = []Claim{
	Merging, AgentReplFault, Starting, NetworkFault, Finishing, VendorFault,
	MergeFailed, Merged, Degraded, Waiting, Thinking, DaemonImpaired, Idle,
}

// AwaitingBringUp reports a workspace whose route has never been seen at all
// while something already says a session is on its way: a turn the daemon
// ACCEPTED (the prompt is held for a session still to be brought up), a
// session that has announced itself, or a bring-up of the session under way.
// It stands on the STARTING rung — the route is coming up, and that is the
// truest claim about it — so a cold submit walks monotonically (idle, then the
// route coming up, then the turn) instead of drawing the turn, then the
// bring-up, then the turn again, and a booting daemon draws a workspace it is
// bringing up as starting rather than ready.
func AwaitingBringUp(linkSeen, turnInFlight, sessionAnnounced, bringingUp bool) bool {
	return !linkSeen && (turnInFlight || sessionAnnounced || bringingUp)
}

// MergeClaim names the rung a merge state stands on, and the empty claim for
// no merge ("" and "none" both mean the orchestrator has said nothing).
//
// A state this build does not name is a merge the orchestrator REPORTS, so it
// is taken as one in flight: it holds the session until the orchestrator says
// otherwise, which is what both surfaces have always drawn for it.
func MergeClaim(state string) Claim {
	switch state {
	case "", "none":
		return ""
	case "failed":
		return MergeFailed
	case "merged":
		return Merged
	default:
		return Merging
	}
}

// Resolve walks the ladder for one workspace and returns the winning claim
// with the surface's own drawing of it.
//
// merge is the merge orchestrator's state and parked reports a session the
// idle sweep stood down; together they decide which rungs are open at all.
// probe draws a rung the surface can claim, answering false when its facts
// make no claim there; idle draws the bottom rung, which always answers.
func Resolve[T any](merge string, parked bool, probe func(Claim) (T, bool), idle func() T) (Claim, T) {
	standing := MergeClaim(merge)
	for _, claim := range Order {
		switch claim {
		case Merging, MergeFailed, Merged:
			if claim != standing {
				continue
			}
		case AgentReplFault, NetworkFault, Degraded, DaemonImpaired:
			if parked {
				continue
			}
		case Idle:
			return Idle, idle()
		}
		if drawn, ok := probe(claim); ok {
			return claim, drawn
		}
	}
	// Order ends at Idle, which returns above, so the walk cannot fall off.
	return Idle, idle()
}
