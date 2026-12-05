package wsm

import (
	"context"
	"slices"
	"strings"
	"testing"

	"agent-repld/internal/dlog"
)

func TestIgnoredRecordKindMatchesItsOperationAndText(t *testing.T) {
	cases := []struct {
		name      string
		kind      IgnoredRecordKind
		operation string
		message   string
		want      bool
	}{
		{name: "a kind with no text matches every record of its operation", kind: IgnoredRecordKind{Operation: "op"}, operation: "op", message: "anything", want: true},
		{name: "a kind with text matches a message holding it", kind: IgnoredRecordKind{Operation: "op", MessageContains: "gone"}, operation: "op", message: "it is gone now", want: true},
		{name: "a kind with text passes a message without it", kind: IgnoredRecordKind{Operation: "op", MessageContains: "gone"}, operation: "op", message: "it broke"},
		{name: "another operation never matches", kind: IgnoredRecordKind{Operation: "op"}, operation: "op.other", message: "anything"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got := tc.kind.Matches(tc.operation, tc.message)

			// Assert
			if got != tc.want {
				t.Fatalf("Matches(%q, %q) = %v, want %v", tc.operation, tc.message, got, tc.want)
			}
		})
	}
}

func TestTheIgnoredRecordsStartWithTheKindsTheOwnerRuledIgnorable(t *testing.T) {
	// Arrange
	s, _ := testStore(t)

	// Act
	kinds, err := s.IgnoredRecordKinds(context.Background())

	// Assert
	var got []string
	for _, k := range kinds {
		got = append(got, k.Operation+"|"+k.MessageContains)
	}
	want := []string{
		"agent-repl.elisp-spell-no-reply-ws-s-buffer-s-word-s-process-s-pid-s-cause-s-outcome-reset|",
		"daemon.ghclient.post|Parent comment not found",
		"shim.engine.session|the vendor query could not be started",
		"shim.engine.session|the vendor query is gone",
	}
	if err != nil || strings.Join(got, "\n") != strings.Join(want, "\n") {
		t.Fatalf("IgnoredRecordKinds = (%v, %v), want %v", got, err, want)
	}
}

func TestAnIgnoredRecordKindIsRecordedRestatedAndWithdrawn(t *testing.T) {
	kind := IgnoredRecordKind{Operation: "daemon.shim", MessageContains: "tail lag", Why: "passes on its own", AddedAt: instant}
	steps := []struct {
		name string
		act  func(t *testing.T, s *store)
		// wantWhy is the kind's reason afterwards, empty when it is gone.
		wantWhy string
	}{
		{name: "a recorded kind is kept", act: func(t *testing.T, s *store) {}, wantWhy: "passes on its own"},
		{name: "recording it again takes the new reason and keeps one row", act: func(t *testing.T, s *store) {
			again := kind
			again.Why = "a network blip"
			if err := s.IgnoreRecordKind(context.Background(), again); err != nil {
				t.Fatal(err)
			}
		}, wantWhy: "a network blip"},
		{name: "withdrawing it removes it", act: func(t *testing.T, s *store) {
			if removed, err := s.UnignoreRecordKind(context.Background(), kind.Operation, kind.MessageContains); err != nil || !removed {
				t.Fatalf("UnignoreRecordKind = (%v, %v), want it removed", removed, err)
			}
		}},
		{name: "withdrawing one never recorded removes nothing", act: func(t *testing.T, s *store) {
			if removed, err := s.UnignoreRecordKind(context.Background(), kind.Operation, "another text"); err != nil || removed {
				t.Fatalf("UnignoreRecordKind = (%v, %v), want nothing removed", removed, err)
			}
		}, wantWhy: "passes on its own"},
	}
	for _, tc := range steps {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, _ := testStore(t)
			if err := s.IgnoreRecordKind(context.Background(), kind); err != nil {
				t.Fatal(err)
			}

			// Act
			tc.act(t, s)

			// Assert
			kinds, err := s.IgnoredRecordKinds(context.Background())
			if err != nil {
				t.Fatal(err)
			}
			var why string
			matches := 0
			for _, k := range kinds {
				if k.Operation == kind.Operation && k.MessageContains == kind.MessageContains {
					why = k.Why
					matches++
				}
			}
			if why != tc.wantWhy || matches > 1 {
				t.Fatalf("the kind's reason is %q in %d rows, want %q in at most one", why, matches, tc.wantWhy)
			}
		})
	}
}

func TestRecordingAnIgnoredRecordKindRefusesAnIncompleteOne(t *testing.T) {
	cases := []struct {
		name string
		kind IgnoredRecordKind
	}{
		{name: "no operation", kind: IgnoredRecordKind{Why: "w", AddedAt: instant}},
		{name: "no reason", kind: IgnoredRecordKind{Operation: "op", Why: " ", AddedAt: instant}},
		{name: "no time", kind: IgnoredRecordKind{Operation: "op", Why: "w"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			s, log := testStore(t)
			before, _ := s.IgnoredRecordKinds(context.Background())

			// Act
			err := s.IgnoreRecordKind(context.Background(), tc.kind)

			// Assert
			after, _ := s.IgnoredRecordKinds(context.Background())
			if err == nil || len(after) != len(before) {
				t.Fatalf("IgnoreRecordKind = %v with %d kinds after %d, want a refusal and nothing recorded", err, len(after), len(before))
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: "daemon.wsm.ignore_record_kind", Message: "refused an ignored record kind that names no operation, reason or time"}); !ok {
				t.Fatalf("records = %+v, want the refusal recorded", log.Records())
			}
		})
	}
}

func TestAJoiningDaemonReadsTheIgnoredRecordKindsWhileItsIncumbentStillServes(t *testing.T) {
	// Arrange: the build ends at the step that creates the table, and the
	// file stands one step behind it.
	step := slices.IndexFunc(migrations, func(m migration) bool { return m.Name == "deploy_ignored_records" })
	if step < 0 {
		t.Fatal("no migration step is named deploy_ignored_records")
	}
	withSteps(t, slices.Clone(migrations[:step+1])...)
	path := fixtureAt(t, LayoutVersion-1)

	// Act: join beside the incumbent, and read before any contract step runs.
	joined, err := OpenJoining(context.Background(), path, WithUnsyncedWrites())
	if err != nil {
		t.Fatalf("OpenJoining: %v", err)
	}
	t.Cleanup(func() { joined.Close() })
	kinds, err := joined.IgnoredRecordKinds(context.Background())

	// Assert
	if err != nil || len(kinds) == 0 {
		t.Fatalf("IgnoredRecordKinds on a joined handle = %d kind(s), %v; want the seeded kinds, read while the incumbent serves", len(kinds), err)
	}
}

// seedRenamedKinds holds, in the file at PATH, a kind under a renamed
// operation, a kind recorded under both an operation's old and new names,
// and a kind of an operation the rename left alone.
func seedRenamedKinds(t *testing.T, path string) {
	t.Helper()
	execRaw(t, path, `DELETE FROM deploy_ignored_records`)
	execRaw(t, path, `INSERT INTO deploy_ignored_records (operation, message_contains, why, added_at) VALUES
		('daemon.merge.mediation', 'turn could not be awaited', 'a gone workspace', 1),
		('daemon.wsm.owe_mediation', '', 'the old row', 2),
		('daemon.wsm.owe_deploy_check', '', 'the new row', 3),
		('daemon.merge.remediate', '', 'not renamed', 4)`)
}

// ignoredKindsIn spells every kind in the file at PATH, in order.
func ignoredKindsIn(t *testing.T, path string) string {
	t.Helper()
	return rawScalar[string](t, path, `SELECT group_concat(operation || '|' || message_contains || '|' || why, ';') FROM
		(SELECT * FROM deploy_ignored_records ORDER BY operation, message_contains)`)
}

func TestAJoiningDaemonCopiesTheRenamedOperationsKindsAndKeepsTheOldOnes(t *testing.T) {
	// Arrange: a layout-247 file, joined beside the incumbent that still
	// writes its records under the old operation names.
	path := fixtureAt(t, 247)
	seedRenamedKinds(t, path)

	// Act
	joined, err := OpenJoining(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("OpenJoining on a layout-247 database: %v", err)
	}
	joined.Close()

	// Assert: both names match, so both builds keep leaving the kind out.
	want := "daemon.merge.deploy_check|turn could not be awaited|a gone workspace;" +
		"daemon.merge.mediation|turn could not be awaited|a gone workspace;" +
		"daemon.merge.remediate||not renamed;" +
		"daemon.wsm.owe_deploy_check||the new row;" +
		"daemon.wsm.owe_mediation||the old row"
	if got := ignoredKindsIn(t, path); got != want {
		t.Fatalf("ignored kinds = %q, want %q", got, want)
	}
	if copied, retired := migrationTo(t, 248), migrationTo(t, 249); copied.Kind != MigrationAdditive || retired.Kind != MigrationContract {
		t.Fatalf("migrations 248 and 249 are %v and %v, want additive then a contract", copied.Kind, retired.Kind)
	}
}

func TestTheRenamedOperationsOldKindsGoOnceTheIncumbentHasEnded(t *testing.T) {
	// Arrange
	path := fixtureAt(t, 247)
	seedRenamedKinds(t, path)

	// Act: the last daemon of the state root runs the contract too.
	handle, err := Open(context.Background(), path, WithUnsyncedWrites(), WithLogger(dlog.NewTestLogger()))
	if err != nil {
		t.Fatalf("Open on a layout-247 database: %v", err)
	}
	handle.Close()

	// Assert
	want := "daemon.merge.deploy_check|turn could not be awaited|a gone workspace;daemon.merge.remediate||not renamed;daemon.wsm.owe_deploy_check||the new row"
	if got := ignoredKindsIn(t, path); got != want {
		t.Fatalf("ignored kinds = %q, want %q", got, want)
	}
}
