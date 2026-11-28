package persistentwifi

import (
	"context"
	"fmt"

	persistentwifiv1 "agentrepl/proto/persistentwifi/v1"
)

// EnvLid replaces the operating system's lid with a fake one, in one of two
// forms: an absolute path is a Unix socket a test harness serves (SocketLid),
// and "open", "closed" or "none" is a lid fixed in that state (FixedLid), for
// a world whose daemon the harness cannot reach. It is the test knob that
// pairs with EnvToolsDir, so a daemon running against fake host tools never
// hears the real machine's lid (ConfigFromEnv refuses the one without the
// other).
const EnvLid = "AGENT_REPL_PERSISTENT_WIFI_LID"

// Lid is what the operating system says about the built-in display's lid.
type Lid int

// The lid states a LidWatcher reports.
const (
	// LidOpen is an open lid.
	LidOpen Lid = iota + 1
	// LidClosed is a closed lid.
	LidClosed
	// LidNone is a machine with no lid (a desktop Mac).
	LidNone
)

// String names the lid for the record and for a fake lid's lines.
func (l Lid) String() string {
	switch l {
	case LidOpen:
		return "open"
	case LidClosed:
		return "closed"
	case LidNone:
		return "none"
	}
	panic(fmt.Sprintf("persistentwifi: Lid %d has no name", int(l)))
}

// LidWatcher HEARS the lid: the operating system tells it of every change,
// so nothing polls.
type LidWatcher interface {
	// Watch subscribes to the lid's changes, THEN reads its state, and hands
	// heard that state followed by every change after it, in order and on one
	// goroutine, until ctx ends. Subscribing before reading is what makes a
	// change between the two impossible to miss: it is heard as a change
	// (possibly repeating the state read, which heard takes idempotently).
	// Watch answers nil once ctx ends, and an error when the subscription
	// could not be made or ended while ctx was live.
	Watch(ctx context.Context, heard func(Lid)) error
}

// lidKind is the lid as the controller holds it: what was heard, or why
// nothing is.
type lidKind int

const (
	// lidUnheard is the zero value: the watcher has not yet subscribed.
	lidUnheard lidKind = iota
	lidOpen
	lidClosed
	lidNone
	// lidUnwatched is a subscription that failed or ended; cause says why.
	lidUnwatched
)

// lidFact is the controller's lid.
type lidFact struct {
	kind  lidKind
	cause string
}

// heardLid is the fact a heard Lid states.
func heardLid(l Lid) lidFact {
	switch l {
	case LidOpen:
		return lidFact{kind: lidOpen}
	case LidClosed:
		return lidFact{kind: lidClosed}
	case LidNone:
		return lidFact{kind: lidNone}
	}
	panic(fmt.Sprintf("persistentwifi: a watcher heard an unnamed lid %d", int(l)))
}

// name is the fact for the record.
func (f lidFact) name() string {
	switch f.kind {
	case lidOpen:
		return "open"
	case lidClosed:
		return "closed"
	case lidNone:
		return "none"
	case lidUnwatched:
		return "unwatched"
	}
	return "unheard"
}

// stamp sets the standing's lid arm from the fact; an unheard lid leaves it
// unassigned.
func (f lidFact) stamp(s *persistentwifiv1.PersistentWifiState) {
	switch f.kind {
	case lidOpen:
		s.Lid = &persistentwifiv1.PersistentWifiState_LidOpen{LidOpen: &persistentwifiv1.PersistentWifiLidOpen{}}
	case lidClosed:
		s.Lid = &persistentwifiv1.PersistentWifiState_LidClosed{LidClosed: &persistentwifiv1.PersistentWifiLidClosed{}}
	case lidNone:
		s.Lid = &persistentwifiv1.PersistentWifiState_NoLid{NoLid: &persistentwifiv1.PersistentWifiNoLid{}}
	case lidUnwatched:
		s.Lid = &persistentwifiv1.PersistentWifiState_LidUnwatched{LidUnwatched: &persistentwifiv1.PersistentWifiLidUnwatched{Detail: f.cause}}
	default:
		s.Lid = nil
	}
}

// SocketLid is the LidWatcher over a Unix socket a harness serves
// (watchSocket), whose lines are "open", "closed" or "none".
func SocketLid(path string) LidWatcher { return socketLid{path: path} }

type socketLid struct{ path string }

func (s socketLid) Watch(ctx context.Context, heard func(Lid)) error {
	return watchSocket(ctx, s.path, "lid", parseLidLine, heard)
}

// FixedLid is a lid heard once, in state l, that never changes.
func FixedLid(l Lid) LidWatcher { return fixedLid{lid: l} }

type fixedLid struct{ lid Lid }

func (f fixedLid) Watch(ctx context.Context, heard func(Lid)) error {
	return watchFixed(ctx, f.lid, heard)
}

// parseLidLine reads one lid state's name.
func parseLidLine(line string) (Lid, error) {
	return parseState(line, "lid", LidOpen, LidClosed, LidNone)
}
