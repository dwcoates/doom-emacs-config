package hotspotdata

import (
	"context"
	"errors"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
)

func fixed(out string, err error, calls *[][]string) Exec {
	return func(_ context.Context, argv []string) (string, error) {
		if calls != nil {
			*calls = append(*calls, argv)
		}
		return out, err
	}
}

func TestCheckLinux(t *testing.T) {
	boom := errors.New("no such connection")
	tests := []struct {
		name      string
		hotspot   string
		out       string
		err       error
		want      State
		wantErr   string
		wantInOut string
	}{
		{name: "yes is ok", hotspot: "Phone", out: "yes\n", want: OK, wantInOut: "metered"},
		{name: "no can be set", hotspot: "Phone", out: "no\n", want: Unset},
		{name: "unknown can be set", hotspot: "Phone", out: "unknown\n", want: Unset},
		{name: "a guessed yes is not explicit", hotspot: "Phone", out: "yes (guessed)\n", want: Unset},
		{name: "an unnamed hotspot needs the owner", hotspot: "", want: NeedsUser, wantInOut: EnvHotspot},
		{name: "nmcli failing is an error", hotspot: "Phone", err: boom, wantErr: "no such connection"},
		{name: "an undocumented value is an error", hotspot: "Phone", out: "maybe\n", wantErr: "not a value it documents"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var calls [][]string
			res, err := Check(context.Background(), "linux", tt.hotspot, t.TempDir(), fixed(tt.out, tt.err, &calls))
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want %q", err, tt.wantErr)
				}
				return
			}
			if err != nil || res.State != tt.want || !strings.Contains(res.Detail, tt.wantInOut) {
				t.Fatalf("got %+v, %v", res, err)
			}
			if tt.hotspot != "" && !reflect.DeepEqual(calls, [][]string{{"nmcli", "-g", "connection.metered", "connection", "show", "Phone"}}) {
				t.Fatalf("calls = %v", calls)
			}
		})
	}
}

func TestCheckDarwinReadsTheOwnersConfirmation(t *testing.T) {
	tests := []struct {
		name    string
		write   string
		want    State
		wantIn  string
		unread  bool
		wantErr bool
	}{
		{name: "no confirmation needs the owner", want: NeedsUser, wantIn: "System Settings"},
		{name: "a confirmation of this hotspot is ok", write: "Phone\n", want: OK},
		{name: "a confirmation of another hotspot needs the owner", write: "Other\n", want: NeedsUser, wantIn: "not \"Phone\""},
		{name: "an unreadable confirmation is an error", unread: true, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			dir := t.TempDir()
			switch {
			case tt.unread:
				// A directory where the file should be cannot be read as one.
				if err := os.Mkdir(filepath.Join(dir, ConfirmFile), 0o700); err != nil {
					t.Fatal(err)
				}
			case tt.write != "":
				if err := os.WriteFile(filepath.Join(dir, ConfirmFile), []byte(tt.write), 0o600); err != nil {
					t.Fatal(err)
				}
			}
			res, err := Check(context.Background(), "darwin", "Phone", dir, nil)
			if tt.wantErr {
				if err == nil {
					t.Fatalf("got %+v, want an error", res)
				}
				return
			}
			if err != nil || res.State != tt.want || !strings.Contains(res.Detail, tt.wantIn) {
				t.Fatalf("got %+v, %v", res, err)
			}
		})
	}
}

func TestSet(t *testing.T) {
	boom := errors.New("denied")
	tests := []struct {
		name    string
		goos    string
		hotspot string
		runErr  error
		wantErr string
		want    [][]string
	}{
		{name: "linux marks the connection metered", goos: "linux", hotspot: "Phone", want: [][]string{{"nmcli", "connection", "modify", "Phone", "connection.metered", "yes"}}},
		{name: "nmcli failing is an error", goos: "linux", hotspot: "Phone", runErr: boom, wantErr: "denied", want: [][]string{{"nmcli", "connection", "modify", "Phone", "connection.metered", "yes"}}},
		{name: "macOS is refused", goos: "darwin", hotspot: "Phone", wantErr: ErrNotSettable.Error()},
		{name: "an unnamed hotspot is refused", goos: "linux", wantErr: EnvHotspot},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			var calls [][]string
			err := Set(context.Background(), tt.goos, tt.hotspot, fixed("", tt.runErr, &calls))
			if tt.wantErr != "" {
				if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
					t.Fatalf("err = %v, want %q", err, tt.wantErr)
				}
			} else if err != nil {
				t.Fatal(err)
			}
			if !reflect.DeepEqual(calls, tt.want) {
				t.Fatalf("calls = %v, want %v", calls, tt.want)
			}
		})
	}
	t.Run("macOS refusal is ErrNotSettable", func(t *testing.T) {
		if err := Set(context.Background(), "darwin", "Phone", nil); !errors.Is(err, ErrNotSettable) {
			t.Fatalf("err = %v", err)
		}
	})
}

func TestConfirmRefusesAnUnnamedHotspot(t *testing.T) {
	if err := Confirm("", t.TempDir()); err == nil || !strings.Contains(err.Error(), EnvHotspot) {
		t.Fatalf("err = %v", err)
	}
}
