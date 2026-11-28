package wssummary

import (
	"context"
	"errors"
	"reflect"
	"testing"

	"agent-repld/internal/textline"
)

const footerActivity = "Moved the footer's stall detail into its own row."

func TestValidateActivityAcceptsOneShortSentence(t *testing.T) {
	tests := []struct {
		name     string
		activity string
	}{
		{name: "a sentence with its period", activity: footerActivity},
		{name: "two words", activity: "Fixed tests."},
		{name: "fifteen words", activity: "One two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen."},
		{name: "a clause-joining comma", activity: "Fixed the footer, then the topbar."},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := ValidateActivity(tt.activity)

			// Assert
			if err != nil {
				t.Fatalf("ValidateActivity(%q) = %v, want nil", tt.activity, err)
			}
		})
	}
}

func TestValidateActivityRefusesWhatTheChildRowDoesNotDraw(t *testing.T) {
	tests := []struct {
		name     string
		activity string
	}{
		{name: "one word", activity: "Fixed."},
		{name: "sixteen words", activity: "One two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen."},
		{name: "two sentences", activity: "Fixed the footer. Then the topbar."},
		{name: "a line break", activity: "Fixed the\nfooter."},
		{name: "leading whitespace", activity: " Fixed the footer."},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := ValidateActivity(tt.activity)

			// Assert
			if err == nil {
				t.Fatalf("ValidateActivity(%q) = nil, want a refusal", tt.activity)
			}
		})
	}
}

func TestValidateActivitySharesTheOneSentenceRule(t *testing.T) {
	// Arrange — an activity breaking the shared rule.
	activity := "Fixed the footer. Then the topbar"

	// Act
	got := ValidateActivity(activity)

	// Assert — the refusal is textline.OneSentence's own, never a second
	// spelling of the rule.
	want := textline.OneSentence("activity", activity, ActivityMinWords, ActivityMaxWords)
	if got == nil || want == nil || got.Error() != want.Error() {
		t.Fatalf("ValidateActivity = %v, want textline.OneSentence's %v", got, want)
	}
}

func TestSetActivityRecordsAndDrawsTheActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	err := h.k.SetActivity(context.Background(), testWS, footerActivity)

	// Assert
	if err != nil {
		t.Fatalf("SetActivity: %v", err)
	}
	if h.store.activities[testWS] != footerActivity {
		t.Fatalf("stored %q, want the activity", h.store.activities[testWS])
	}
	if !reflect.DeepEqual(h.activities.installed, []string{footerActivity}) {
		t.Fatalf("installed %+v, want the activity", h.activities.installed)
	}
	if rec := h.recorded(t, "info", opActivity); rec.Context["activity"] != footerActivity {
		t.Fatalf("the record = %+v, want the activity", rec.Context)
	}
}

func TestAFailedSetActivityDrawsNothingAndIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activityPutErr = errors.New("the state database is locked")

	// Act
	err := h.k.SetActivity(context.Background(), testWS, footerActivity)

	// Assert
	if !errors.Is(err, h.store.activityPutErr) {
		t.Fatalf("SetActivity = %v, want the write's failure", err)
	}
	if len(h.activities.installed) != 0 {
		t.Fatalf("installed %+v after a failed write, want nothing", h.activities.installed)
	}
	if rec := h.recorded(t, "error", opActivity); rec.Context["activity"] != footerActivity || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the activity and the cause", rec.Context)
	}
}

func TestRestoreDrawsTheStoredActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activities[testWS] = footerActivity

	// Act
	err := h.k.Restore(context.Background(), testWS)

	// Assert
	if err != nil {
		t.Fatalf("Restore: %v", err)
	}
	if !reflect.DeepEqual(h.activities.installed, []string{footerActivity}) {
		t.Fatalf("installed %+v, want the stored activity", h.activities.installed)
	}
}

func TestRestoreWithNoActivityDrawsNoActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	err := h.k.Restore(context.Background(), testWS)

	// Assert
	if err != nil {
		t.Fatalf("Restore: %v", err)
	}
	if len(h.activities.installed) != 0 {
		t.Fatalf("installed %+v, want nothing", h.activities.installed)
	}
	h.recorded(t, "debug", opRestoreActivity)
}

func TestAFailedActivityRestoreIsSurfacedAndLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.summaries[testWS] = footerSummary
	h.store.activityReadErr = errors.New("the state database is locked")

	// Act
	err := h.k.Restore(context.Background(), testWS)

	// Assert
	if !errors.Is(err, h.store.activityReadErr) {
		t.Fatalf("Restore = %v, want the read's failure", err)
	}
	if len(h.activities.installed) != 0 || len(h.topbar.installed) != 0 {
		t.Fatalf("installed %+v and %+v after a failed read, want nothing", h.activities.installed, h.topbar.installed)
	}
	if rec := h.recorded(t, "error", opRestoreActivity); rec.Context["workspace"] != string(testWS) || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the workspace and the cause", rec.Context)
	}
}

func TestAClearDropsAndRetractsTheActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activities[testWS] = footerActivity

	// Act
	h.k.OnContextReset(testWS)

	// Assert
	if _, stands := h.store.activities[testWS]; stands {
		t.Fatalf("the activity still stands after a /clear")
	}
	if !reflect.DeepEqual(h.activities.installed, []string{""}) {
		t.Fatalf("installed %+v, want the retraction", h.activities.installed)
	}
	if rec := h.recorded(t, "info", opResetActivity); rec.Context["dropped"] != true {
		t.Fatalf("the record = %+v, want dropped=true", rec.Context)
	}
}

func TestAFailedClearActivityDropKeepsItDrawnAndIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activities[testWS] = footerActivity
	h.store.activityDropErr = errors.New("the state database is locked")

	// Act
	h.k.OnContextReset(testWS)

	// Assert
	if len(h.activities.installed) != 0 {
		t.Fatalf("installed %+v after a failed drop, want the activity left drawn", h.activities.installed)
	}
	if h.store.activities[testWS] != footerActivity {
		t.Fatalf("the activity was lost by a failed drop")
	}
	if rec := h.recorded(t, "error", opResetActivity); rec.Context["workspace"] != string(testWS) || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the workspace and the cause", rec.Context)
	}
}
