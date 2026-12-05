// Package features reads which of agent-repl's optional features the user has
// turned on. Each is a feature a person may not have, so each is OFF unless
// its variable says `on`, and a feature that is off is never built: nothing
// of it runs, and none of its requirements is checked or installed
// (bin/requirements.sh, `enabled_by`).
//
// THE FEATURES.
//   - Chesscom (AGENT_REPL_CHESSCOM): what only Chess.com's own services and
//     repositories serve. These are the chess board service and its
//     show_chess_board tool, GNS page links, the `ChessCom` GitHub owner of
//     the work account, and the explanation-engine skills and keys.
//   - Slack (AGENT_REPL_SLACK): reading and following Slack, which runs
//     through the user's own `gns` command line and its kept-alive sign-in.
//
// A feature that is off and is met while serving a workspace is reported to
// the Configuration Monitor (agentrepl.v1.UnconfiguredFeature), which tells
// the workspace once and offers to turn it on.
package features

import (
	"fmt"
	"strings"

	"agent-repld/internal/usersetup"
)

// The features' names, as a requirements manifest's `enabled_by` names them.
const (
	Chesscom = "chesscom"
	Slack    = "slack"
)

// Names is every feature, in the order bin/requirements.sh's FEATURES lists
// them.
var Names = []string{Chesscom, Slack}

// EnvChesscom turns the Chess.com features on.
var EnvChesscom = Var(Chesscom)

// EnvSlack turns the Slack features on.
var EnvSlack = Var(Slack)

// Var answers the variable that turns the feature NAME on:
// AGENT_REPL_<NAME>, upper-cased, as bin/requirements.sh's feature_var does.
func Var(name string) string {
	return "AGENT_REPL_" + strings.ToUpper(name)
}

// On and Off are the two values a feature's variable may hold. Unset is Off.
const (
	On  = "on"
	Off = "off"
)

// Set is which features are on.
type Set struct {
	Chesscom bool
	Slack    bool
}

// All answers every feature on: what a test of a feature's own code runs
// with, so every verb is served as itself.
func All() Set {
	return Set{Chesscom: true, Slack: true}
}

// FromEnv reads the features from getenv. A variable holding anything but
// `on`, `off` or nothing is an error naming it, never a feature guessed off.
func FromEnv(getenv func(string) string) (Set, error) {
	chesscom, err := read(getenv, EnvChesscom)
	if err != nil {
		return Set{}, err
	}
	slack, err := read(getenv, EnvSlack)
	if err != nil {
		return Set{}, err
	}
	return Set{Chesscom: chesscom, Slack: slack}, nil
}

// Enables reports whether a requirement whose `enabled_by` is ENABLEDBY is
// needed: it names no feature, or one that is on. A name that is no feature
// is an error, which bin/requirements.sh refuses the same manifest for.
func (s Set) Enables(enabledBy []string) (bool, error) {
	if len(enabledBy) == 0 {
		return true, nil
	}
	enabled := false
	for _, name := range enabledBy {
		switch name {
		case Chesscom:
			enabled = enabled || s.Chesscom
		case Slack:
			enabled = enabled || s.Slack
		default:
			return false, fmt.Errorf("features: enabled_by names %q, which is none of %s", name, strings.Join(Names, ", "))
		}
	}
	return enabled, nil
}

// read answers whether the feature variable NAME is on.
func read(getenv func(string) string, name string) (bool, error) {
	switch value := getenv(name); value {
	case On:
		return true, nil
	case Off, "":
		return false, nil
	default:
		return false, usersetup.Errorf("features: %s is %q, but only %q or %q turn a feature on or off", name, value, On, Off)
	}
}
