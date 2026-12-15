package configmonitor

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"sync"
	"testing"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/briefprompt"
	"agent-repld/internal/briefprompt/briefprompttest"
	"agent-repld/internal/dlog"
	"agent-repld/internal/feedid"
	"agent-repld/internal/ids"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/usersetup"
	"agent-repld/internal/wsm"
)

const ws = ids.WorkspaceID("ws-1")

// slack is a feature every delivery test reports.
func slack() *agentreplv1.UnconfiguredFeature {
	return &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackTeam{
		SlackTeam: &agentreplv1.UnconfiguredSlackTeam{Subdomain: "acme"},
	}}
}

// fakeStore is the registry and the claims.
type fakeStore struct {
	mu         sync.Mutex
	workspaces map[ids.WorkspaceID]wsm.Workspace
	readErr    error
	claims     map[string]bool
	claimErr   error
	releaseErr error
	released   []string
}

func (s *fakeStore) Workspace(_ context.Context, id wsm.WorkspaceID) (wsm.Workspace, error) {
	if s.readErr != nil {
		return wsm.Workspace{}, s.readErr
	}
	w, ok := s.workspaces[id]
	if !ok {
		return wsm.Workspace{}, fmt.Errorf("wsm: workspace %s: %w", id, wsm.ErrNotFound)
	}
	return w, nil
}

func (s *fakeStore) ClaimConfigurationNotice(_ context.Context, id wsm.WorkspaceID, feature string) (bool, error) {
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.claimErr != nil {
		return false, s.claimErr
	}
	key := string(id) + "/" + feature
	if s.claims[key] {
		return false, nil
	}
	s.claims[key] = true
	return true, nil
}

func (s *fakeStore) ReleaseConfigurationNotice(_ context.Context, id wsm.WorkspaceID, feature string) error {
	s.mu.Lock()
	defer s.mu.Unlock()
	key := string(id) + "/" + feature
	s.released = append(s.released, key)
	if s.releaseErr != nil {
		return s.releaseErr
	}
	delete(s.claims, key)
	return nil
}

// submission is one captured notice.
type submission struct {
	ws     ids.WorkspaceID
	text   string
	origin conversationv1.PromptOrigin
}

type fakePrompts struct {
	got []submission
	err error
}

var _ prompthandler.Submitter = (*fakePrompts)(nil)

func (p *fakePrompts) Submit(_ context.Context, ws ids.WorkspaceID, said *conversationv1.UserSaid, _ string, origin conversationv1.PromptOrigin, _ *ids.WorkspaceID, _ wsm.Delivery, _ *feedid.Ref) (prompthandler.Outcome, error) {
	if p.err != nil {
		return prompthandler.Outcome{}, p.err
	}
	p.got = append(p.got, submission{ws: ws, text: said.GetContent().GetBlocks()[0].GetText().GetText(), origin: origin})
	return prompthandler.Outcome{Turn: "turn-1"}, nil
}

type fixture struct {
	m        *Monitor
	store    *fakeStore
	prompts  *fakePrompts
	logs     *dlog.TestSurfaces
	meter    *briefprompttest.Meter
	briefErr error
}

func newFixture() *fixture {
	f := &fixture{
		store: &fakeStore{
			workspaces: map[ids.WorkspaceID]wsm.Workspace{ws: {ID: ws, Name: "one"}},
			claims:     map[string]bool{},
		},
		prompts: &fakePrompts{},
		logs:    dlog.NewTestSurfaces(),
		meter:   &briefprompttest.Meter{},
	}
	f.m = New(Deps{
		Store:   f.store,
		Notices: f.meter,
		Briefs: func(name string, values map[string]string) (string, error) {
			if f.briefErr != nil {
				return "", f.briefErr
			}
			if name != Brief {
				return "", fmt.Errorf("unknown brief %q", name)
			}
			return values["feature"] + "|" + values["missing"] + "|" + values["effect"] + "|" + values["setup"], nil
		},
		MintKey: func(prefix string) (string, error) { return prefix + "-1", nil },
		Log:     f.logs,
	})
	return f
}

// deliverNow runs one meeting through the delivery path synchronously.
func (f *fixture) deliverNow(t *testing.T, feature *agentreplv1.UnconfiguredFeature) {
	t.Helper()
	d, err := Describe(feature)
	if err != nil {
		t.Fatalf("Describe: %v", err)
	}
	f.m.deliver(context.Background(), f.prompts, meeting{ws: ws, feature: feature, description: d})
}

// drain runs the loop over everything reported so far and returns.
func (f *fixture) drain() {
	ctx, cancel := context.WithCancel(context.Background())
	cancel()
	f.m.Run(ctx, f.prompts)
}

// record finds the one record at LEVEL with MESSAGE.
func (f *fixture) record(t *testing.T, level, message string) dlog.Record {
	t.Helper()
	for _, r := range f.logs.Records() {
		if r.Level == level && r.Operation == op && r.Message == message {
			return r
		}
	}
	t.Fatalf("no %s record %q: %+v", level, message, f.logs.Records())
	return dlog.Record{}
}

func TestDescribeNamesEveryFeature(t *testing.T) {
	tests := []struct {
		name     string
		feature  *agentreplv1.UnconfiguredFeature
		key      string
		mentions string
		setupRow string
	}{
		{name: "persistent wifi hotspot", key: "persistent_wifi_hotspot", mentions: "AGENT_REPL_PERSISTENT_WIFI_HOTSPOT", setupRow: "`AGENT_REPL_PERSISTENT_WIFI_HOTSPOT`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_PersistentWifiHotspot{PersistentWifiHotspot: &agentreplv1.UnconfiguredPersistentWifiHotspot{}}}},
		{name: "pmset sudo grant", key: "pmset_sudo_grant", mentions: "a password is required", setupRow: "A passwordless `sudo` grant for `pmset`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_PmsetSudoGrant{PmsetSudoGrant: &agentreplv1.UnconfiguredPmsetSudoGrant{Refusal: "a password is required"}}}},
		{name: "chrome profile", key: "chrome_profile", mentions: "a@example.com", setupRow: "A Chrome profile per account",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_ChromeProfile{ChromeProfile: &agentreplv1.UnconfiguredChromeProfile{AccountEmail: "a@example.com"}}}},
		{name: "slack team", key: "slack_team", mentions: "acme.slack.com", setupRow: "`AGENT_REPL_SLACK_TEAMS`", feature: slack()},
		{name: "github owner", key: "github_owner", mentions: "/home/u/.claude", setupRow: "`AGENT_REPL_GITHUB_OWNERS`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_GithubOwner{GithubOwner: &agentreplv1.UnconfiguredGithubOwner{ConfigDir: "/home/u/.claude"}}}},
		{name: "multi repo root", key: "multi_repo_root", mentions: "SPC TAB O", setupRow: "`MULTI_REPO_ROOT`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_MultiRepoRoot{MultiRepoRoot: &agentreplv1.UnconfiguredMultiRepoRoot{Refused: "SPC TAB O"}}}},
		{name: "chesscom features", key: "chesscom_features", mentions: "the chess board of agent-a", setupRow: "`AGENT_REPL_CHESSCOM`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_ChesscomFeatures{ChesscomFeatures: &agentreplv1.UnconfiguredChesscomFeatures{Refused: "the chess board of agent-a"}}}},
		{name: "slack features", key: "slack_features", mentions: "following a Slack thread", setupRow: "`AGENT_REPL_SLACK`",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackFeatures{SlackFeatures: &agentreplv1.UnconfiguredSlackFeatures{Refused: "following a Slack thread"}}}},
		{name: "notification permission", key: "notification_permission", mentions: "Zettel", setupRow: "Zettel's notification permission",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_NotificationPermission{NotificationPermission: &agentreplv1.UnconfiguredNotificationPermission{}}}},
		{name: "focus allowance", key: "focus_allowance", mentions: "Work", setupRow: "Zettel's notification permission",
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_FocusAllowance{FocusAllowance: &agentreplv1.UnconfiguredFocusAllowance{Focus: "Work"}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			d, err := Describe(tt.feature)

			// Assert
			if err != nil {
				t.Fatalf("Describe = %v", err)
			}
			if d.Key != tt.key || d.SetupRow != tt.setupRow || d.Name == "" || d.Effect == "" {
				t.Fatalf("Describe = %+v, want key %q and setup row %q", d, tt.key, tt.setupRow)
			}
			if !strings.Contains(d.Missing+d.Effect, tt.mentions) {
				t.Fatalf("Describe = %+v, want it to mention %q", d, tt.mentions)
			}
		})
	}
}

func TestDescribeRefusesAFeatureItCannotName(t *testing.T) {
	tests := []struct {
		name    string
		feature *agentreplv1.UnconfiguredFeature
		want    error
	}{
		{name: "no feature at all", feature: nil, want: ErrUnknownFeature},
		{name: "a feature with no arm set", feature: &agentreplv1.UnconfiguredFeature{}, want: ErrUnknownFeature},
		{name: "a pmset grant naming no refusal", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_PmsetSudoGrant{PmsetSudoGrant: &agentreplv1.UnconfiguredPmsetSudoGrant{}}}},
		{name: "a chrome profile naming no email", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_ChromeProfile{ChromeProfile: &agentreplv1.UnconfiguredChromeProfile{}}}},
		{name: "a slack team naming no subdomain", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackTeam{SlackTeam: &agentreplv1.UnconfiguredSlackTeam{}}}},
		{name: "a github owner naming no config dir", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_GithubOwner{GithubOwner: &agentreplv1.UnconfiguredGithubOwner{}}}},
		{name: "a multi repo root naming nothing refused", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_MultiRepoRoot{MultiRepoRoot: &agentreplv1.UnconfiguredMultiRepoRoot{}}}},
		{name: "chesscom features naming nothing refused", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_ChesscomFeatures{ChesscomFeatures: &agentreplv1.UnconfiguredChesscomFeatures{}}}},
		{name: "slack features naming nothing refused", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_SlackFeatures{SlackFeatures: &agentreplv1.UnconfiguredSlackFeatures{}}}},
		{name: "a focus allowance naming no focus", want: ErrMissingDetail,
			feature: &agentreplv1.UnconfiguredFeature{Feature: &agentreplv1.UnconfiguredFeature_FocusAllowance{FocusAllowance: &agentreplv1.UnconfiguredFocusAllowance{}}}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			_, err := Describe(tt.feature)

			// Assert
			if !errors.Is(err, tt.want) {
				t.Fatalf("Describe = %v, want %v", err, tt.want)
			}
		})
	}
}

func TestValuesNameTheSetupRowOfTheUserGuide(t *testing.T) {
	// Arrange
	d, _ := Describe(slack())

	// Act
	got := Values(d)

	// Assert
	if got["setup"] != "the `AGENT_REPL_SLACK_TEAMS` row of "+usersetup.Doc {
		t.Fatalf("setup = %q", got["setup"])
	}
	if got["feature"] != d.Name || got["missing"] != d.Missing || got["effect"] != d.Effect {
		t.Fatalf("Values = %v, want the description's words", got)
	}
}

func TestDeliveringTellsTheWorkspaceOnce(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 1 {
		t.Fatalf("submitted %d notices, want one", len(f.prompts.got))
	}
	got := f.prompts.got[0]
	if got.ws != ws || got.origin != conversationv1.PromptOrigin_PROMPT_ORIGIN_CONFIGURATION_NOTICE {
		t.Fatalf("submitted %+v, want the workspace told under the configuration notice origin", got)
	}
	if !strings.Contains(got.text, "acme.slack.com") || !strings.Contains(got.text, usersetup.Doc) {
		t.Fatalf("notice %q does not name the gap and its setup row", got.text)
	}
	if !f.store.claims[string(ws)+"/slack_team"] {
		t.Fatalf("the notice was not claimed")
	}
	if observed := f.meter.ObservedNotices(); len(observed) != 1 || observed[0].Notice != Brief {
		t.Fatalf("observed %+v, want the notice measured", observed)
	}
	r := f.record(t, "info", "told the workspace it met an unconfigured feature")
	if r.Context["feature"] != "slack_team" || r.Context["turn"] != "turn-1" || r.Context[dlog.KeyWorkspaceID] != string(ws) {
		t.Fatalf("record context = %v", r.Context)
	}
}

func TestDeliveringAFeatureAlreadyToldSendsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.store.claims[string(ws)+"/slack_team"] = true

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 0 {
		t.Fatalf("submitted %d notices, want none", len(f.prompts.got))
	}
	f.record(t, "debug", "the workspace was told of this unconfigured feature already; it is not told again")
}

func TestDeliveringToAClosedWorkspaceSendsNothingAndForgetsTheReport(t *testing.T) {
	// Arrange
	f := newFixture()
	f.store.workspaces[ws] = wsm.Workspace{ID: ws, Finished: true}
	f.m.reported[reportKey{ws: ws, feature: "slack_team"}] = struct{}{}

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 0 || len(f.store.claims) != 0 {
		t.Fatalf("a closed workspace was told (%d) or claimed (%v)", len(f.prompts.got), f.store.claims)
	}
	f.record(t, "info", "the workspace that met an unconfigured feature is closed; it runs no session to tell")
	f.store.workspaces[ws] = wsm.Workspace{ID: ws}
	f.m.Report(ws, slack())
	f.drain()
	if len(f.prompts.got) != 1 {
		t.Fatalf("a reopened workspace meeting the feature again was told %d times, want once", len(f.prompts.got))
	}
}

func TestDeliveringToAWorkspaceThatIsGoneSendsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	delete(f.store.workspaces, ws)

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 0 || len(f.store.claims) != 0 {
		t.Fatalf("a gone workspace was told or claimed")
	}
	f.record(t, "info", "the workspace that met an unconfigured feature is gone; it is not told")
}

func TestAFailedWorkspaceReadIsLoggedAndSendsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.store.readErr = errors.New("disk gone")

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 0 || len(f.store.claims) != 0 {
		t.Fatalf("the workspace was told or claimed after a failed read")
	}
	r := f.record(t, "error", "could not read the workspace that met an unconfigured feature; it is not told")
	if r.Context["cause"] != "disk gone" || r.Context["feature"] != "slack_team" {
		t.Fatalf("record context = %v", r.Context)
	}
}

func TestAFailedClaimIsLoggedAndSendsNothing(t *testing.T) {
	// Arrange
	f := newFixture()
	f.store.claimErr = errors.New("locked")

	// Act
	f.deliverNow(t, slack())

	// Assert
	if len(f.prompts.got) != 0 {
		t.Fatalf("submitted %d notices after a failed claim, want none", len(f.prompts.got))
	}
	r := f.record(t, "error", "could not claim the workspace's configuration notice; it is not told")
	if r.Context["cause"] != "locked" {
		t.Fatalf("record context = %v", r.Context)
	}
}

func TestAFailedSubmissionReleasesTheClaim(t *testing.T) {
	tests := []struct {
		name     string
		briefErr error
		submit   error
		step     string
	}{
		{name: "the brief fails to compose", briefErr: errors.New("no brief"), step: "compose"},
		{name: "the prompt handler refuses", submit: errors.New("refused"), step: "submit"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture()
			f.briefErr, f.prompts.err = tt.briefErr, tt.submit

			// Act
			f.deliverNow(t, slack())

			// Assert
			if len(f.store.claims) != 0 || len(f.store.released) != 1 {
				t.Fatalf("claims %v, released %v: want the claim released", f.store.claims, f.store.released)
			}
			r := f.record(t, "error", "could not submit the configuration notice; the workspace is not told")
			if r.Context["step"] != tt.step || r.Context["feature"] != "slack_team" {
				t.Fatalf("record context = %v", r.Context)
			}
		})
	}
}

func TestAFailedReleaseIsLoggedBesideTheFailedSubmission(t *testing.T) {
	// Arrange
	f := newFixture()
	f.prompts.err = errors.New("refused")
	f.store.releaseErr = errors.New("locked")

	// Act
	f.deliverNow(t, slack())

	// Assert
	r := f.record(t, "error", "could not release the claim of a configuration notice that was never submitted; the workspace is not told of this feature again")
	if r.Context["cause"] != "locked" {
		t.Fatalf("record context = %v", r.Context)
	}
	f.record(t, "error", "could not submit the configuration notice; the workspace is not told")
}

func TestARepeatReportInOneDaemonLifeSkipsTheStore(t *testing.T) {
	// Arrange
	f := newFixture()
	f.m.Report(ws, slack())

	// Act
	f.m.Report(ws, slack())
	f.drain()

	// Assert
	if len(f.prompts.got) != 1 {
		t.Fatalf("submitted %d notices, want one", len(f.prompts.got))
	}
	f.record(t, "debug", "the workspace met an unconfigured feature it was already reported for; nothing more is sent")
}

func TestAReportAfterAFailedSubmissionIsDeliveredAgain(t *testing.T) {
	// Arrange
	f := newFixture()
	f.prompts.err = errors.New("refused")
	f.m.reported[reportKey{ws: ws, feature: "slack_team"}] = struct{}{}
	f.deliverNow(t, slack())
	f.prompts.err = nil

	// Act
	f.m.Report(ws, slack())
	f.drain()

	// Assert
	if len(f.prompts.got) != 1 {
		t.Fatalf("submitted %d notices, want one after the retry", len(f.prompts.got))
	}
}

func TestGapsReportToTheirWorkspace(t *testing.T) {
	// Arrange
	f := newFixture()

	// Act
	f.m.For(ws).Unconfigured(slack())
	f.drain()

	// Assert
	if len(f.prompts.got) != 1 || f.prompts.got[0].ws != ws {
		t.Fatalf("submitted %+v, want the workspace told", f.prompts.got)
	}
}

func TestReportingAFeatureNotBuiltWholePanics(t *testing.T) {
	// Arrange
	f := newFixture()
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatalf("Report accepted a feature with no arm")
		}
	}()

	// Act
	f.m.Report(ws, &agentreplv1.UnconfiguredFeature{})
}

func TestStepWordPanicsOnNoStep(t *testing.T) {
	defer func() {
		if recover() == nil {
			t.Fatalf("stepWord named a step briefprompt does not")
		}
	}()
	stepWord(briefprompt.Step(0))
}
