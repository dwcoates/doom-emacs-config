package wsm

import (
	"context"
	"errors"
	"testing"

	"zettel/daemon/internal/dlog"
)

// claim claims FEATURE for WS, failing the test on an error.
func claim(t *testing.T, s *store, ws WorkspaceID, feature string) bool {
	t.Helper()
	claimed, err := s.ClaimConfigurationNotice(context.Background(), ws, feature)
	if err != nil {
		t.Fatalf("ClaimConfigurationNotice(%q): %v", feature, err)
	}
	return claimed
}

func TestClaimingAConfigurationNotice(t *testing.T) {
	tests := []struct {
		name    string
		before  []string
		feature string
		want    bool
	}{
		{name: "a workspace never told claims the notice", feature: "slack_team", want: true},
		{name: "a workspace already told does not claim it again", before: []string{"slack_team"}, feature: "slack_team", want: false},
		{name: "another feature is its own notice", before: []string{"slack_team"}, feature: "github_owner", want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			ws := testWorkspace(t, s)
			for _, f := range tt.before {
				claim(t, s, ws.ID, f)
			}

			// Act
			got := claim(t, s, ws.ID, tt.feature)

			// Assert
			if got != tt.want {
				t.Fatalf("claimed = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestAClaimIsPerWorkspace(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	one, two := testWorkspace(t, s), testWorkspace(t, s)
	claim(t, s, one.ID, "slack_team")

	// Act
	got := claim(t, s, two.ID, "slack_team")

	// Assert
	if !got {
		t.Fatalf("a second workspace could not claim a feature another workspace was told of")
	}
}

func TestAReleasedClaimIsClaimedAgain(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)
	claim(t, s, ws.ID, "slack_team")

	// Act
	if err := s.ReleaseConfigurationNotice(context.Background(), ws.ID, "slack_team"); err != nil {
		t.Fatalf("ReleaseConfigurationNotice: %v", err)
	}

	// Assert
	if !claim(t, s, ws.ID, "slack_team") {
		t.Fatalf("a released claim could not be claimed again")
	}
}

func TestReleasingAClaimThatDoesNotStandIsNoError(t *testing.T) {
	// Arrange
	s, _ := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	err := s.ReleaseConfigurationNotice(context.Background(), ws.ID, "slack_team")

	// Assert
	if err != nil {
		t.Fatalf("ReleaseConfigurationNotice = %v, want nil", err)
	}
}

func TestAClaimOfAnUnknownWorkspaceIsNotFound(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	_, err := s.ClaimConfigurationNotice(context.Background(), "ws-gone", "slack_team")

	// Assert
	if !errors.Is(err, ErrNotFound) {
		t.Fatalf("ClaimConfigurationNotice = %v, want ErrNotFound", err)
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM configuration_notices`); n != 0 {
		t.Fatalf("%d claims stand after a refused claim, want none", n)
	}
}

func TestAClaimNamingNoFeatureIsRefusedAndLogged(t *testing.T) {
	// Arrange
	s, rec := testStore(t)
	ws := testWorkspace(t, s)

	// Act
	_, err := s.ClaimConfigurationNotice(context.Background(), ws.ID, "")

	// Assert
	if !errors.Is(err, errEmptyFeature) {
		t.Fatalf("ClaimConfigurationNotice = %v, want errEmptyFeature", err)
	}
	logged, ok := dlog.FindRecord(rec.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.wsm.claim_configuration_notice"})
	if !ok || logged.Context["workspace"] != string(ws.ID) {
		t.Fatalf("no error record naming the workspace: %+v", rec.Records())
	}
	if n := scalar[int](t, s, `SELECT count(*) FROM configuration_notices`); n != 0 {
		t.Fatalf("%d claims stand after a refused claim, want none", n)
	}
}
