package wssummary

import (
	"context"
	"errors"
	"slices"
	"testing"

	"zettel/daemon/internal/textline"
)

const turnActivity = "Moved the footer's stall detail into its own row."

func TestValidateActivityAcceptsOneShortSentence(t *testing.T) {
	tests := []struct {
		name     string
		activity string
	}{
		{name: "a sentence with its period", activity: turnActivity},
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

func TestValidateActivityRefusesWhatIsNotOneShortSentence(t *testing.T) {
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

func TestSetActivityRecordsTheActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)

	// Act
	err := h.k.SetActivity(context.Background(), testWS, turnActivity)

	// Assert
	if err != nil {
		t.Fatalf("SetActivity: %v", err)
	}
	if h.store.activities[testWS] != turnActivity {
		t.Fatalf("stored %q, want the activity", h.store.activities[testWS])
	}
	if rec := h.recorded(t, "info", opActivity); rec.Context["activity"] != turnActivity {
		t.Fatalf("the record = %+v, want the activity", rec.Context)
	}
}

func TestAFailedSetActivityStoresNothingAndIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activityPutErr = errors.New("the state database is locked")

	// Act
	err := h.k.SetActivity(context.Background(), testWS, turnActivity)

	// Assert
	if !errors.Is(err, h.store.activityPutErr) {
		t.Fatalf("SetActivity = %v, want the write's failure", err)
	}
	if _, stands := h.store.activities[testWS]; stands {
		t.Fatalf("an activity stands after a failed write")
	}
	if len(h.footer.installed) != 0 {
		t.Fatalf("the footer was handed %q by a failed write, want nothing", h.footer.installed)
	}
	if rec := h.recorded(t, "error", opActivity); rec.Context["activity"] != turnActivity || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the activity and the cause", rec.Context)
	}
}

func TestAClearDropsTheActivity(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activities[testWS] = turnActivity

	// Act
	h.k.OnContextReset(testWS)

	// Assert
	if _, stands := h.store.activities[testWS]; stands {
		t.Fatalf("the activity still stands after a /clear")
	}
	if rec := h.recorded(t, "info", opResetActivity); rec.Context["dropped"] != true {
		t.Fatalf("the record = %+v, want dropped=true", rec.Context)
	}
}

func TestAFailedClearActivityDropKeepsItAndIsLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activities[testWS] = turnActivity
	h.store.activityDropErr = errors.New("the state database is locked")

	// Act
	h.k.OnContextReset(testWS)

	// Assert
	if h.store.activities[testWS] != turnActivity {
		t.Fatalf("the activity was lost by a failed drop")
	}
	if len(h.footer.installed) != 0 {
		t.Fatalf("the footer was handed %q by a failed drop, want nothing", h.footer.installed)
	}
	if rec := h.recorded(t, "error", opResetActivity); rec.Context["workspace"] != string(testWS) || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the workspace and the cause", rec.Context)
	}
}

func TestTheFooterDrawsTheActivity(t *testing.T) {
	tests := []struct {
		name   string
		stored string
		act    func(*harness) error
		want   []string
	}{
		{name: "one the workspace sets", want: []string{turnActivity},
			act: func(h *harness) error { return h.k.SetActivity(context.Background(), testWS, turnActivity) }},
		{name: "none after a clear", stored: turnActivity, want: []string{""},
			act: func(h *harness) error { h.k.OnContextReset(testWS); return nil }},
		{name: "the stored one on a restore", stored: turnActivity, want: []string{turnActivity},
			act: func(h *harness) error { return h.k.Restore(context.Background(), testWS) }},
		{name: "nothing on a restore with none stored",
			act: func(h *harness) error { return h.k.Restore(context.Background(), testWS) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			if tt.stored != "" {
				h.store.activities[testWS] = tt.stored
			}

			// Act
			err := tt.act(h)

			// Assert
			if err != nil {
				t.Fatalf("the act failed: %v", err)
			}
			if !slices.Equal(h.footer.installed, tt.want) {
				t.Fatalf("the footer was handed %q, want %q", h.footer.installed, tt.want)
			}
		})
	}
}

func TestARestoreWhoseActivityReadFailsIsReturnedAndLogged(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.store.activityReadErr = errors.New("the state database is locked")

	// Act
	err := h.k.Restore(context.Background(), testWS)

	// Assert
	if !errors.Is(err, h.store.activityReadErr) {
		t.Fatalf("Restore = %v, want the read's failure", err)
	}
	if len(h.footer.installed) != 0 {
		t.Fatalf("the footer was handed %q, want nothing", h.footer.installed)
	}
	if rec := h.recorded(t, "error", opRestoreActivity); rec.Context["workspace"] != string(testWS) || rec.Context["cause"] == nil {
		t.Fatalf("the record = %+v, want the workspace and the cause", rec.Context)
	}
}
