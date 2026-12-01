package newsdigest

import (
	"strings"
	"testing"
	"time"
)

func TestWindowsFromEnv(t *testing.T) {
	tests := []struct {
		name    string
		env     map[string]string
		want    Windows
		wantErr string
	}{
		{name: "nothing set is the production windows", env: nil,
			want: Windows{Every: DefaultEvery, StartDelay: DefaultStartDelay, Recheck: DefaultRecheck}},
		{name: "each knob replaces its own window", env: map[string]string{EnvEvery: "3s", EnvStartDelay: "1s", EnvRecheck: "500ms"},
			want: Windows{Every: 3 * time.Second, StartDelay: time.Second, Recheck: 500 * time.Millisecond}},
		{name: "a blank value is unset", env: map[string]string{EnvEvery: "  "},
			want: Windows{Every: DefaultEvery, StartDelay: DefaultStartDelay, Recheck: DefaultRecheck}},
		{name: "a malformed value is refused naming the knob", env: map[string]string{EnvRecheck: "soon"}, wantErr: EnvRecheck},
		{name: "a zero value is refused", env: map[string]string{EnvEvery: "0s"}, wantErr: EnvEvery},
		{name: "a negative value is refused", env: map[string]string{EnvStartDelay: "-1s"}, wantErr: EnvStartDelay},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := WindowsFromEnv(func(k string) string { return tt.env[k] })
			// Assert
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("WindowsFromEnv = %v, want a refusal naming %s", err, tt.wantErr)
				}
				return
			}
			if err != nil || got != tt.want {
				t.Fatalf("WindowsFromEnv = %+v, %v, want %+v", got, err, tt.want)
			}
		})
	}
}

func TestMintIDIsOpaqueAndUnique(t *testing.T) {
	// Act
	a, b := MintID(), MintID()
	// Assert
	if len(a) != 32 || a == b {
		t.Fatalf("MintID = %q, %q, want two distinct 32-character ids", a, b)
	}
}
