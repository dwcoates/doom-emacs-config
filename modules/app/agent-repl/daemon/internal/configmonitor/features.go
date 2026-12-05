package configmonitor

import (
	"errors"
	"fmt"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

// Description is what a Configuration Monitor notice says about one
// unconfigured feature (agentrepl.v1.UnconfiguredFeature).
type Description struct {
	// Key is the feature's arm name, the key a workspace is told once under
	// (wsm configuration_notices.feature).
	Key string
	// Name is the feature in the reader's words.
	Name string
	// Missing says what is not set up.
	Missing string
	// Effect says what meeting it left undone.
	Effect string
	// SetupRow names the row of the user guide's Setup table that sets it.
	SetupRow string
}

// ErrUnknownFeature is a feature whose arm this daemon does not name.
var ErrUnknownFeature = errors.New("configmonitor: the unconfigured feature names no arm this daemon knows")

// ErrMissingDetail is a feature whose arm lacks the detail its notice names.
var ErrMissingDetail = errors.New("configmonitor: the unconfigured feature lacks the detail its notice names")

// Describe answers the notice's words for FEATURE: THE ONE TABLE of every
// feature the Configuration Monitor knows. A feature with no arm set is
// ErrUnknownFeature, and an arm missing its detail is ErrMissingDetail.
func Describe(feature *agentreplv1.UnconfiguredFeature) (Description, error) {
	detail := func(key, value string) error {
		if value == "" {
			return fmt.Errorf("%w: %s", ErrMissingDetail, key)
		}
		return nil
	}
	switch f := feature.GetFeature().(type) {
	case *agentreplv1.UnconfiguredFeature_PersistentWifiHotspot:
		return Description{
			Key:      "persistent_wifi_hotspot",
			Name:     "persistent wifi's phone hotspot",
			Missing:  "`AGENT_REPL_PERSISTENT_WIFI_HOTSPOT` is unset, so no phone hotspot is named",
			Effect:   "persistent-wifi mode joined no hotspot, so a lost Wi-Fi connection with the lid closed stops every agent until the lid opens or macOS rejoins a saved network",
			SetupRow: "`AGENT_REPL_PERSISTENT_WIFI_HOTSPOT`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_PmsetSudoGrant:
		if err := detail("pmset_sudo_grant.refusal", f.PmsetSudoGrant.GetRefusal()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "pmset_sudo_grant",
			Name:     "the passwordless sudo grant for `pmset`",
			Missing:  "the sudo grant for the exact `pmset` invocations persistent wifi runs is missing or incomplete; sudo refused with: " + f.PmsetSudoGrant.GetRefusal(),
			Effect:   "persistent-wifi mode could not change the power settings, so the mode stayed as it was",
			SetupRow: "A passwordless `sudo` grant for `pmset`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_ChromeProfile:
		if err := detail("chrome_profile.account_email", f.ChromeProfile.GetAccountEmail()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "chrome_profile",
			Name:     "a Chrome profile for this workspace's account",
			Missing:  "no Chrome profile is signed in as " + f.ChromeProfile.GetAccountEmail(),
			Effect:   "a link this workspace opened was not opened",
			SetupRow: "A Chrome profile per account",
		}, nil
	case *agentreplv1.UnconfiguredFeature_SlackTeam:
		if err := detail("slack_team.subdomain", f.SlackTeam.GetSubdomain()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "slack_team",
			Name:     "opening Slack links in the Slack app",
			Missing:  "`AGENT_REPL_SLACK_TEAMS` names no team for the Slack workspace `" + f.SlackTeam.GetSubdomain() + ".slack.com`",
			Effect:   "a Slack link opened in the browser instead of the Slack app, and Slack's redirect page left its tab behind",
			SetupRow: "`AGENT_REPL_SLACK_TEAMS`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_GithubOwner:
		if err := detail("github_owner.config_dir", f.GithubOwner.GetConfigDir()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "github_owner",
			Name:     "linking `#<number>` pull request references",
			Missing:  "`AGENT_REPL_GITHUB_OWNERS` names no GitHub owner for the account `" + f.GithubOwner.GetConfigDir() + "`",
			Effect:   "this workspace's `#<number>` references stay plain text instead of linking to their pull requests",
			SetupRow: "`AGENT_REPL_GITHUB_OWNERS`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_MultiRepoRoot:
		if err := detail("multi_repo_root.refused", f.MultiRepoRoot.GetRefused()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "multi_repo_root",
			Name:     "the work repositories' root",
			Missing:  "`MULTI_REPO_ROOT` is unset, so the explanation-engine checkout has no known directory",
			Effect:   f.MultiRepoRoot.GetRefused() + " was refused",
			SetupRow: "`MULTI_REPO_ROOT`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_NotificationPermission:
		return Description{
			Key:      "notification_permission",
			Name:     "Zettel's notification permission",
			Missing:  "Zettel is not allowed to post notifications",
			Effect:   "this workspace's desktop banner was refused by macOS",
			SetupRow: "Zettel's notification permission",
		}, nil
	case *agentreplv1.UnconfiguredFeature_FocusAllowance:
		if err := detail("focus_allowance.focus", f.FocusAllowance.GetFocus()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "focus_allowance",
			Name:     "Zettel's notifications during a Focus",
			Missing:  "the Focus `" + f.FocusAllowance.GetFocus() + "` does not allow Zettel's notifications",
			Effect:   "this workspace's desktop banner went to Notification Center unseen",
			SetupRow: "Zettel's notification permission",
		}, nil
	case *agentreplv1.UnconfiguredFeature_ChesscomFeatures:
		if err := detail("chesscom_features.refused", f.ChesscomFeatures.GetRefused()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "chesscom_features",
			Name:     "the Chess.com features",
			Missing:  "`AGENT_REPL_CHESSCOM` is not `on`, so the Chess.com features are off",
			Effect:   f.ChesscomFeatures.GetRefused() + " was refused",
			SetupRow: "`AGENT_REPL_CHESSCOM`",
		}, nil
	case *agentreplv1.UnconfiguredFeature_SlackFeatures:
		if err := detail("slack_features.refused", f.SlackFeatures.GetRefused()); err != nil {
			return Description{}, err
		}
		return Description{
			Key:      "slack_features",
			Name:     "the Slack features",
			Missing:  "`AGENT_REPL_SLACK` is not `on`, so the Slack features are off",
			Effect:   f.SlackFeatures.GetRefused() + " was refused",
			SetupRow: "`AGENT_REPL_SLACK`",
		}, nil
	case nil:
		return Description{}, ErrUnknownFeature
	default:
		return Description{}, fmt.Errorf("%w (%T)", ErrUnknownFeature, f)
	}
}
