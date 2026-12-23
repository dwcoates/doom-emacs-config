package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"zettel/daemon/internal/dlog"
)

// A WORKSPACE'S STANDING IS ONE STATE, never independent facts (owner ruling,
// 2026-11-27). It is live with remote control on, live with it off, or parked,
// and the parked arm carries no remote-control arm: a workspace parked with
// remote control on is not a value of Standing.
//
// The store keeps the two facts (the session's terminal, the remote-control
// mode) in their own tables, and holds them to that one state at BOTH writes
// that could part them, each in the transaction that makes the change:
//
//   - ParkSession refuses a workspace whose remote control is on
//     (ErrRemoteControlOn), and no other write records a park
//     (ErrParkOutsideParkSession);
//   - SetRemoteControlMode, turning the mode on, retires the park in the same
//     transaction, so a workspace turned to remote control while parked comes
//     out of its park in that one transition.
//
// A park an earlier build recorded for a workspace in remote control is
// retired, too: layout migration 227 retires those written before this build
// opened the store, and since the predecessor build writes until it exits, a
// park it records after that migration is retired where this build takes the
// record over, at a session start (RetireParkInRemoteControl) and at the
// takeover (RetireParksInRemoteControl). See parkedinremotecontrol.go.
//
// Standing reads both in one transaction, and a record that holds both (a state
// no write above makes) is a broken invariant answered as an error.

// Standing is a workspace's one standing: StandingLiveOrdinary,
// StandingLiveRemote or StandingParked.
type Standing interface {
	standing()
	// String names the standing for a record.
	String() string
}

// StandingLiveOrdinary is a live workspace whose remote control is off.
type StandingLiveOrdinary struct{}

// StandingLiveRemote is a live workspace whose remote control is on.
type StandingLiveRemote struct{}

// StandingParked is a workspace with no shim. Remote control is off by
// construction: there is no arm for it on a park.
type StandingParked struct{}

func (StandingLiveOrdinary) standing() {}
func (StandingLiveRemote) standing()   {}
func (StandingParked) standing()       {}

// String implements Standing.
func (StandingLiveOrdinary) String() string { return "live_ordinary" }

// String implements Standing.
func (StandingLiveRemote) String() string { return "live_remote" }

// String implements Standing.
func (StandingParked) String() string { return "parked" }

// Standing answers workspace ID's standing, reading its remote-control mode and
// its session's terminal in one transaction.
func (s *store) Standing(ctx context.Context, id WorkspaceID) (Standing, error) {
	const op = "daemon.wsm.standing"
	var out Standing
	err := s.read(ctx, op, dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		q := s.q(ctx)
		remote, err := readRemoteControl(ctx, q, id)
		if err != nil {
			return err
		}
		var kind sql.NullString
		err = q.QueryRowContext(ctx, `SELECT terminal_kind FROM sessions WHERE workspace_id = ?`, id).Scan(&kind)
		if err != nil && !errors.Is(err, sql.ErrNoRows) {
			return err
		}
		parked := kind.Valid && kind.String == TerminalParked
		switch {
		case parked && remote.On:
			err := fmt.Errorf("wsm: workspace %s is parked with remote control on: %w", id, ErrRemoteControlOn)
			s.log.Error(op, "the workspace's standing is both parked and in remote control", dlog.Context{
				"workspace": string(id), "invariant_violation": "a workspace never parks with remote control on", "cause": err.Error(),
			})
			return err
		case parked:
			out = StandingParked{}
		case remote.On:
			out = StandingLiveRemote{}
		default:
			out = StandingLiveOrdinary{}
		}
		return nil
	})
	return out, err
}
