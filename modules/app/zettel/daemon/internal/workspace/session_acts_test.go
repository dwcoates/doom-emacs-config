package workspace

import (
	conversationv1 "zettel/proto/conversation/v1"

	"context"
	"errors"
	"fmt"
	"testing"

	"zettel/daemon/internal/bounce"
	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

func TestSetModelGoesThroughTheQueue(t *testing.T) {
	// Arrange: a model change that jumped the queue would run the queued prompt
	// on a model the user did not choose for it.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.models, f.cards.hasModels = []string{"opus", "sonnet"}, true

	// Act.
	if err := f.verbs.SetModel(context.Background(), "w1", "opus"); err != nil {
		t.Fatalf("SetModel: %v", err)
	}

	// Assert.
	acts := f.queue.acts["w1"]
	if len(acts) != 1 || acts[0].Kind != actSetModel || acts[0].Value != "opus" || acts[0].AwaitApplied {
		t.Fatalf("session acts = %+v, want one set_model act naming opus, answered once queued", acts)
	}
}

func TestApplyModelAwaitsTheSwitchThroughTheQueue(t *testing.T) {
	// Arrange: the merge's enqueue switch is answered only once the session
	// runs on the model, so the merge is never put in line ahead of it.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.models, f.cards.hasModels = []string{"opus", "sonnet"}, true

	// Act.
	if err := f.verbs.ApplyModel(context.Background(), "w1", "sonnet"); err != nil {
		t.Fatalf("ApplyModel: %v", err)
	}

	// Assert.
	acts := f.queue.acts["w1"]
	if len(acts) != 1 || acts[0].Kind != actSetModel || acts[0].Value != "sonnet" || !acts[0].AwaitApplied {
		t.Fatalf("session acts = %+v, want one awaited set_model act naming sonnet", acts)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opSetModel, Message: "the model change was applied"}); !ok {
		t.Fatalf("records = %v, want the applied switch recorded", f.log.logger.Records())
	}
}

func TestApplyModelRefusesAModelOutsideTheServedCatalog(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.models, f.cards.hasModels = []string{"opus"}, true

	// Act.
	err := f.verbs.ApplyModel(context.Background(), "w1", "sonnet")

	// Assert.
	asRefusal(t, err, ArmNotInCatalog)
	if acts := f.queue.acts["w1"]; len(acts) != 0 {
		t.Fatalf("session acts = %+v, want none for a model outside the catalog", acts)
	}
}

func TestApplyModelFailureIsRecordedByItsCause(t *testing.T) {
	cancelled, cancel := context.WithCancel(context.Background())
	cancel()
	dropped := errors.New("the held act was retired dropped without being applied")
	tests := []struct {
		name    string
		ctx     context.Context
		actErr  error
		level   string
		message string
	}{
		{name: "the queue refuses the switch", ctx: context.Background(), actErr: dropped, level: dlog.LevelError, message: "the model change was not accepted"},
		{name: "the caller withdrew while it waited", ctx: cancelled, actErr: dropped, level: dlog.LevelInfo, message: "the model change was withdrawn before it was applied"},
		{name: "the workspace moved off this daemon", ctx: context.Background(), actErr: fmt.Errorf("session act on w1: %w", bounce.ErrMovedAway), level: dlog.LevelInfo, message: "the workspace was moved off this daemon; the model change is refused so it is asked of the daemon it moved to"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.cards.models, f.cards.hasModels = []string{"sonnet"}, true
			f.queue.actErr = tt.actErr

			// Act.
			err := f.verbs.ApplyModel(tt.ctx, "w1", "sonnet")

			// Assert.
			if !errors.Is(err, tt.actErr) {
				t.Fatalf("ApplyModel() = %v, want the failure surfaced wrapping %v", err, tt.actErr)
			}
			rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: tt.level, Operation: opSetModel, Message: tt.message})
			if !ok || rec.Context["model"] != "sonnet" || rec.Context["awaited"] != true {
				t.Fatalf("records = %v, want %s %q naming the awaited model", f.log.logger.Records(), tt.level, tt.message)
			}
		})
	}
}

// TestSetModelRefusesAModelOutsideTheServedCatalog covers the selector's
// contract: the daemon accepts only the tokens it offered, so a model nobody
// was shown never reaches the vendor.
func TestSetModelRefusesAModelOutsideTheServedCatalog(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.models, f.cards.hasModels = []string{"opus", "sonnet"}, true

	// Act.
	err := f.verbs.SetModel(context.Background(), "w1", "not-a-real-model")

	// Assert.
	asRefusal(t, err, ArmNotInCatalog)
	if acts := f.queue.acts["w1"]; len(acts) != 0 {
		t.Fatalf("session acts = %+v, want none for a model outside the catalog", acts)
	}
}

// TestSetModelRefusesWhenNoCatalogWasServed covers the other half: with no
// catalog served there is nothing the daemon offered, so there is nothing it
// can accept.
func TestSetModelRefusesWhenNoCatalogWasServed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.SetModel(context.Background(), "w1", "opus")

	// Assert.
	asRefusal(t, err, ArmNotInCatalog)
}

func TestSetModelRefusesAnEmptyModel(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.SetModel(context.Background(), "w1", "")

	// Assert.
	asRefusal(t, err, ArmUnservedAnswer)
}

func TestSetModelSurfacesAQueueFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.queue.actErr = errors.New("the merge lease refuses new work")

	// Act.
	err := f.verbs.SetModel(context.Background(), "w1", "opus")

	// Assert.
	if err == nil {
		t.Fatal("SetModel() = nil error, want the queue refusal surfaced")
	}
}

// TestRestoreModelQueuesARecordedModelTheCatalogDoesNotList covers the
// handback's restore: a recorded model is often the transcript's resolved id,
// which the selector's aliases never list, and it is queued all the same,
// answered once queued.
func TestRestoreModelQueuesARecordedModelTheCatalogDoesNotList(t *testing.T) {
	tests := []struct {
		name      string
		models    []string
		hasModels bool
	}{
		{name: "a catalog of aliases without the resolved id", models: []string{"opus", "sonnet", "claude-opus-5"}, hasModels: true},
		{name: "no catalog served", hasModels: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.cards.models, f.cards.hasModels = tt.models, tt.hasModels

			// Act.
			err := f.verbs.RestoreModel(context.Background(), "w1", "claude-opus-5-5")

			// Assert.
			if err != nil {
				t.Fatalf("RestoreModel: %v", err)
			}
			acts := f.queue.acts["w1"]
			if len(acts) != 1 || acts[0].Kind != actSetModel || acts[0].Value != "claude-opus-5-5" || acts[0].AwaitApplied {
				t.Fatalf("session acts = %+v, want one set_model act naming claude-opus-5-5, answered once queued", acts)
			}
			if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opSetModel, Message: "queued the model change"}); !ok {
				t.Fatalf("records = %v, want the queued switch recorded", f.log.logger.Records())
			}
		})
	}
}

func TestRestoreModelRefusesAnEmptyModel(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.RestoreModel(context.Background(), "w1", "")

	// Assert.
	asRefusal(t, err, ArmUnservedAnswer)
	if acts := f.queue.acts["w1"]; len(acts) != 0 {
		t.Fatalf("session acts = %+v, want none for an empty model", acts)
	}
}

func TestRestoreModelSurfacesAndRecordsAQueueFailure(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	refused := errors.New("the merge lease refuses new work")
	f.queue.actErr = refused

	// Act.
	err := f.verbs.RestoreModel(context.Background(), "w1", "claude-opus-5-5")

	// Assert.
	if !errors.Is(err, refused) {
		t.Fatalf("RestoreModel() = %v, want the queue refusal surfaced", err)
	}
	rec, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opSetModel, Message: "the model change was not accepted"})
	if !ok || rec.Context["model"] != "claude-opus-5-5" || rec.Context["awaited"] != false {
		t.Fatalf("records = %v, want the refusal recorded naming the model, not awaited", f.log.logger.Records())
	}
}

func TestSetPermissionModeAcceptsAServedMode(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.modes, f.cards.hasModes = []string{"default", "plan"}, true

	// Act.
	if err := f.verbs.SetPermissionMode(context.Background(), "w1", "plan"); err != nil {
		t.Fatalf("SetPermissionMode: %v", err)
	}

	// Assert.
	acts := f.queue.acts["w1"]
	if len(acts) != 1 || acts[0].Kind != actSetPermissionMode || acts[0].Value != "plan" {
		t.Fatalf("session acts = %+v, want one set_permission_mode act naming plan", acts)
	}
}

func TestSetPermissionModeRefusesAModeThePickerNeverServed(t *testing.T) {
	// Arrange: the daemon accepts only what it offered.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.modes, f.cards.hasModes = []string{"default", "plan"}, true

	// Act.
	err := f.verbs.SetPermissionMode(context.Background(), "w1", "acceptEdits")

	// Assert.
	asRefusal(t, err, ArmModeNotServed)
}

func TestSetPermissionModeRefusesWhenNoPickerWasServed(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.SetPermissionMode(context.Background(), "w1", "plan")

	// Assert.
	asRefusal(t, err, ArmModeNotServed)
}

func TestSetPermissionModeRefusesAnUngatedModeWithoutRecordedConsent(t *testing.T) {
	// Arrange: consenting once, at creation, is what buys an ungated session.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.modes, f.cards.hasModes = []string{"default", "bypassPermissions"}, true
	f.db.jobs["w1"] = wsm.CreationJob{Workspace: "w1"}

	// Act.
	err := f.verbs.SetPermissionMode(context.Background(), "w1", "bypassPermissions")

	// Assert.
	asRefusal(t, err, ArmUngatedWithoutConsent)
}

func TestSetPermissionModeAcceptsAnUngatedModeWithRecordedConsent(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.cards.modes, f.cards.hasModes = []string{"default", "bypassPermissions"}, true
	f.db.jobs["w1"] = wsm.CreationJob{Workspace: "w1", ConsentedUngatedMode: "bypassPermissions"}

	// Act.
	if err := f.verbs.SetPermissionMode(context.Background(), "w1", "bypassPermissions"); err != nil {
		t.Fatalf("SetPermissionMode: %v", err)
	}

	// Assert.
	if len(f.queue.acts["w1"]) != 1 {
		t.Fatalf("session acts = %+v, want exactly one", f.queue.acts["w1"])
	}
}

func TestSetPermissionModeRefusesAnEmptyMode(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act.
	err := f.verbs.SetPermissionMode(context.Background(), "w1", "")

	// Assert.
	asRefusal(t, err, ArmModeNotServed)
}

func TestRequireServedModel(t *testing.T) {
	cases := []struct {
		name      string
		catalog   []string
		hasModels bool
		model     string
		wantArm   string
	}{
		{name: "a served model passes", catalog: []string{"opus", "sonnet"}, hasModels: true, model: "sonnet"},
		{name: "an unserved model is not in the catalog", catalog: []string{"opus"}, hasModels: true, model: "gpt", wantArm: ArmNotInCatalog},
		{name: "no catalog is the caller's own arm", model: "opus", wantArm: ArmNoSession},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.cards.models, f.cards.hasModels = tc.catalog, tc.hasModels

			// Act
			err := f.verbs.(*verbs).requireServedModel(f.log.Global(), "Verb", "w1", tc.model, ArmNoSession)

			// Assert
			if tc.wantArm == "" {
				if err != nil {
					t.Fatalf("requireServedModel = %v, want nil", err)
				}
				return
			}
			asRefusal(t, err, tc.wantArm)
		})
	}
}

// TestEveryModelVerbChecksTheCatalogThroughRequireServedModel pins that
// SetModel and SetDefaultModel refuse an unserved model with the shared
// helper's own reason, so a hand-rolled check that drifted fails here.
func TestEveryModelVerbChecksTheCatalogThroughRequireServedModel(t *testing.T) {
	calls := map[string]func(*fixture) error{
		"SetModel":        func(f *fixture) error { return f.verbs.SetModel(context.Background(), "w1", "gpt") },
		"SetDefaultModel": func(f *fixture) error { return f.verbs.SetDefaultModel(context.Background(), "w1", "gpt") },
	}
	for name, call := range calls {
		t.Run(name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.cards.models, f.cards.hasModels = []string{"opus"}, true
			want := asRefusal(t, f.verbs.(*verbs).requireServedModel(f.log.Global(), name, "w1", "gpt", ArmNoSession), ArmNotInCatalog)

			// Act
			got := asRefusal(t, call(f), ArmNotInCatalog)

			// Assert
			if got.Reason != want.Reason {
				t.Fatalf("%s reason = %q, want the shared helper's %q", name, got.Reason, want.Reason)
			}
		})
	}
}

// TestModelVerbsSubmitTheOriginTheMergesLeaseKeysOn covers the merge's own
// acts carrying a merge origin, so its holding lease exempts them, and the
// picker's carrying none.
func TestModelVerbsSubmitTheOriginTheMergesLeaseKeysOn(t *testing.T) {
	tests := []struct {
		name string
		call func(f *fixture) error
		want conversationv1.PromptOrigin
	}{
		{"ApplyModel is the merge's own switch", func(f *fixture) error { return f.verbs.ApplyModel(context.Background(), "w1", "sonnet") }, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH},
		{"RestoreModel is the merge's own switch back", func(f *fixture) error { return f.verbs.RestoreModel(context.Background(), "w1", "opus") }, conversationv1.PromptOrigin_PROMPT_ORIGIN_MERGE_MODEL_SWITCH},
		{"SetModel is the picker's and carries no origin", func(f *fixture) error { return f.verbs.SetModel(context.Background(), "w1", "opus") }, conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.cards.models, f.cards.hasModels = []string{"opus", "sonnet"}, true

			// Act
			err := tt.call(f)

			// Assert
			if err != nil {
				t.Fatalf("call: %v", err)
			}
			acts := f.queue.acts["w1"]
			if len(acts) != 1 || acts[0].Origin != tt.want {
				t.Fatalf("session acts = %+v, want one act of origin %v", acts, tt.want)
			}
		})
	}
}
