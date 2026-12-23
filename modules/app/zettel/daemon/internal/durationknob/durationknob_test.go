package durationknob

import (
	"testing"
	"time"
)

func TestParse(t *testing.T) {
	for _, tc := range []struct {
		name, value string
		want        time.Duration
		wantErr     string
	}{
		{"a duration", "250ms", 250 * time.Millisecond, ""},
		{"a malformed value names the knob", "soon", 0, `KNOB="soon" is not a duration: time: invalid duration "soon"`},
		{"zero", "0s", 0, `KNOB="0s" is not a positive duration`},
		{"a negative value", "-1s", 0, `KNOB="-1s" is not a positive duration`},
	} {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, err := Parse("KNOB", tc.value)

			// Assert
			if tc.wantErr == "" && (err != nil || got != tc.want) {
				t.Fatalf("Parse(%q) = (%v, %v), want %v", tc.value, got, err, tc.want)
			}
			if tc.wantErr != "" && (err == nil || err.Error() != tc.wantErr) {
				t.Fatalf("Parse(%q) = %v, want %q", tc.value, err, tc.wantErr)
			}
		})
	}
}

func TestResolve(t *testing.T) {
	for _, tc := range []struct {
		name, value string
		want        time.Duration
	}{
		{"unset answers the fallback", "", time.Minute},
		{"blank answers the fallback", "  ", time.Minute},
		{"a set value is parsed", "3s", 3 * time.Second},
	} {
		t.Run(tc.name, func(t *testing.T) {
			got, err := Resolve("KNOB", tc.value, time.Minute)

			if err != nil || got != tc.want {
				t.Fatalf("Resolve(%q) = (%v, %v), want %v", tc.value, got, err, tc.want)
			}
		})
	}
}

func TestResolveRefusesInParsesWords(t *testing.T) {
	_, want := Parse("KNOB", "soon")

	_, got := Resolve("KNOB", "soon", time.Minute)

	if got == nil || got.Error() != want.Error() {
		t.Fatalf("Resolve refused with %v, want Parse's %v", got, want)
	}
}
