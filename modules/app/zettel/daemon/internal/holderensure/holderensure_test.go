package holderensure

import (
	"context"
	"errors"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"testing"

	"zettel/logging/sockethold"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/features"
	"zettel/logging/zettelhome"
)

// writeManifests writes the root manifest and its includes under a fresh
// module root, answering it.
func writeManifests(t *testing.T, files map[string]string) string {
	t.Helper()
	root := t.TempDir()
	for rel, body := range files {
		path := filepath.Join(root, rel)
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(body), 0o600); err != nil {
			t.Fatal(err)
		}
	}
	return root
}

func TestDeclaredReadsEveryHolderTheManifestsDeclareForThisPlatform(t *testing.T) {
	other := "linux"
	if runtime.GOOS == "linux" {
		other = "darwin"
	}
	tests := []struct {
		name    string
		files   map[string]string
		on      features.Set
		want    []Holder
		wantErr bool
	}{
		{name: "a holder of a feature that is off is passed over", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "enabled_by": ["chesscom"], "kind": "socket_holder", "control": "/c.sock", "sockets": [{"name": "d", "tcp": "127.0.0.1"}]}]}`,
		}, on: features.Set{Slack: true}},
		{name: "a holder of a feature that is on is read", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "enabled_by": ["chesscom"], "kind": "socket_holder", "control": "/c.sock", "sockets": [{"name": "d", "tcp": "127.0.0.1"}]}]}`,
		}, on: features.Set{Chesscom: true}, want: []Holder{{ID: "h", Control: "/c.sock", Service: "sockethold-d"}}},
		{name: "a holder naming no known feature is an error", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "enabled_by": ["chess"], "kind": "socket_holder", "control": "/c.sock", "sockets": [{"name": "d", "tcp": "127.0.0.1"}]}]}`,
		}, wantErr: true},
		{name: "a holder in an included manifest is read with its control expanded", files: map[string]string{
			"requirements.json":   `{"includes": ["d/requirements.json"], "requirements": []}`,
			"d/requirements.json": `{"requirements": [{"id": "h", "kind": "socket_holder", "label": "com.x.h", "control": "{zettel}/c.sock", "sockets": [{"name": "s", "unix": "{zettel}/s.sock"}, {"name": "t", "tcp": "127.0.0.1"}]}]}`,
		}, want: []Holder{{ID: "h", Control: "/z/c.sock", Sockets: []string{"/z/s.sock"}, Label: "com.x.h", Service: "sockethold-s"}}},
		{name: "a holder in the root manifest is read", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "kind": "socket_holder", "platforms": ["` + runtime.GOOS + `"], "control": "/c.sock", "sockets": [{"name": "d", "tcp": "127.0.0.1"}]}]}`,
		}, want: []Holder{{ID: "h", Control: "/c.sock", Service: "sockethold-d"}}},
		{name: "a holder that holds no socket is an error", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "kind": "socket_holder", "control": "/c.sock"}]}`,
		}, wantErr: true},
		{name: "every other kind is passed over", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "s", "kind": "service", "control": "/c.sock"}]}`,
		}},
		{name: "a holder of another platform is passed over", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "kind": "socket_holder", "platforms": ["` + other + `"], "control": "/c.sock"}]}`,
		}},
		{name: "an include that does not exist is an error", files: map[string]string{
			"requirements.json": `{"includes": ["gone/requirements.json"]}`,
		}, wantErr: true},
		{name: "a manifest that is no JSON is an error", files: map[string]string{
			"requirements.json": `{`,
		}, wantErr: true},
		{name: "a relative control socket is an error", files: map[string]string{
			"requirements.json": `{"requirements": [{"id": "h", "kind": "socket_holder", "control": "c.sock"}]}`,
		}, wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			root := writeManifests(t, tt.files)

			// Act
			got, err := Declared(root, zettelhome.At("/z"), tt.on)

			// Assert
			if (err != nil) != tt.wantErr || fmt.Sprint(got) != fmt.Sprint(tt.want) {
				t.Fatalf("Declared = (%v, %v), want %v (error %v)", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestDeclaredReadsWithNoRootManifestIsAnError(t *testing.T) {
	// Act
	_, err := Declared(t.TempDir(), zettelhome.At("/z"), features.Set{})

	// Assert
	if err == nil {
		t.Fatal("Declared = nil, want the missing root manifest")
	}
}

func TestControlOfFindsTheHolderByID(t *testing.T) {
	holders := []Holder{{ID: "a", Control: "/a.sock"}, {ID: "b", Control: "/b.sock"}}
	tests := []struct {
		name    string
		id      string
		want    string
		wantErr bool
	}{
		{name: "a declared holder answers its control socket", id: "b", want: "/b.sock"},
		{name: "an undeclared holder is an error", id: "c", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := ControlOf(holders, tt.id)

			// Assert
			if got != tt.want || (err != nil) != tt.wantErr {
				t.Fatalf("ControlOf = (%q, %v), want %q (error %v)", got, err, tt.want, tt.wantErr)
			}
		})
	}
}

func TestEnsure(t *testing.T) {
	missing := fmt.Errorf("%w: dial", sockethold.ErrNoHolder)
	hung := errors.New("read: i/o timeout")
	tests := []struct {
		name        string
		control     string
		probe       error
		install     error
		holdersErr  error
		wantErr     bool
		wantInstall string
		wantRecord  dlog.RecordQuery
	}{
		{name: "a served control socket installs nothing", control: "/d.sock",
			wantRecord: dlog.RecordQuery{Level: "debug", Message: "a holder serves the control socket"}},
		{name: "a declared holder no holder serves is installed", control: "/d.sock", probe: missing, wantInstall: "daemon-holder",
			wantRecord: dlog.RecordQuery{Level: "info", Message: "installed the holder"}},
		{name: "an install that fails fails the ensure", control: "/d.sock", probe: missing, install: errors.New("exit 1"), wantErr: true, wantInstall: "daemon-holder",
			wantRecord: dlog.RecordQuery{Level: "error", Message: "the holder could not be installed"}},
		{name: "an undeclared control socket no holder serves is never installed", control: "/test.sock", probe: missing, wantErr: true,
			wantRecord: dlog.RecordQuery{Level: "error", Message: "no holder serves the control socket, and no requirement declares a holder there, so none is installed"}},
		{name: "a holder that fails its probe is never reinstalled", control: "/d.sock", probe: hung, wantErr: true,
			wantRecord: dlog.RecordQuery{Level: "error", Message: "the holder's control socket did not answer its probe; it is the holder's failure, and nothing was installed"}},
		{name: "declared holders that cannot be read install nothing", control: "/d.sock", probe: missing, holdersErr: errors.New("parse the manifest"), wantErr: true,
			wantRecord: dlog.RecordQuery{Level: "error", Message: "the declared socket holders could not be read; nothing is installed"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			var installed string
			var bounded bool
			e := &Ensurer{
				Holders: func() ([]Holder, error) {
					return []Holder{{ID: "daemon-holder", Control: "/d.sock"}}, tt.holdersErr
				},
				Probe: func(context.Context, string) error { return tt.probe },
				Install: func(ctx context.Context, id string) error {
					_, bounded = ctx.Deadline()
					installed = id
					return tt.install
				},
				Log: log,
			}

			// Act
			err := e.Ensure(context.Background(), tt.control)

			// Assert
			if (err != nil) != tt.wantErr || installed != tt.wantInstall || (installed != "" && !bounded) {
				t.Fatalf("Ensure = %v, installed %q (bounded %v); want error %v, installed %q", err, installed, bounded, tt.wantErr, tt.wantInstall)
			}
			q := tt.wantRecord
			q.Operation = op
			rec, ok := dlog.FindRecord(log.Records(), q)
			if !ok || rec.Context["control"] != tt.control {
				t.Fatalf("records = %+v, want %+v naming the control socket", log.Records(), q)
			}
		})
	}
}

func TestEnsureIDEnsuresTheDeclaredHoldersControlSocket(t *testing.T) {
	tests := []struct {
		name      string
		id        string
		wantProbe string
		wantErr   bool
	}{
		{name: "a declared holder's control socket is probed", id: "store-holder", wantProbe: "/s.sock"},
		{name: "an undeclared holder is an error, and nothing is probed", id: "nothing", wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			var probed string
			e := &Ensurer{
				Holders: declaredAs(Holder{ID: "store-holder", Control: "/s.sock"}),
				Probe:   func(_ context.Context, control string) error { probed = control; return nil },
				Install: func(context.Context, string) error { return errors.New("never installed") },
				Log:     log,
			}

			// Act
			err := e.EnsureID(context.Background(), tt.id)

			// Assert
			if (err != nil) != tt.wantErr || probed != tt.wantProbe {
				t.Fatalf("EnsureID = %v, probed %q; want error %v, probed %q", err, probed, tt.wantErr, tt.wantProbe)
			}
			if tt.wantErr {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: op, Message: "the holder to ensure is one no requirement declares"}); !ok {
					t.Fatalf("records = %+v, want the undeclared holder at ERROR", log.Records())
				}
			}
		})
	}
}

func TestEnsureIDReadsTheDeclaredHoldersAtEachCall(t *testing.T) {
	tests := []struct {
		name        string
		latest      []Holder
		latestErr   error
		wantInstall string
		wantErr     bool
		wantRecord  string
	}{
		{name: "a holder only the latest read declares is installed",
			latest:      []Holder{{ID: "old-holder", Control: "/old.sock"}, {ID: "new-holder", Control: "/new.sock"}},
			wantInstall: "new-holder", wantRecord: "installed the holder"},
		{name: "a failed read is surfaced and nothing is installed",
			latestErr: errors.New("parse the manifest"), wantErr: true,
			wantRecord: "the declared socket holders could not be read; nothing is installed"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: the first read predates the new holder; the second is
			// the checkout as it stands at the ensure.
			log := dlog.NewTestLogger()
			read := func() ([]Holder, error) { return []Holder{{ID: "old-holder", Control: "/old.sock"}}, nil }
			var installed string
			e := &Ensurer{
				Holders: func() ([]Holder, error) { return read() },
				Probe:   func(context.Context, string) error { return fmt.Errorf("%w: dial", sockethold.ErrNoHolder) },
				Install: func(_ context.Context, id string) error { installed = id; return nil },
				Log:     log,
			}
			if err := e.EnsureID(context.Background(), "old-holder"); err != nil {
				t.Fatalf("first EnsureID: %v", err)
			}
			installed = ""
			read = func() ([]Holder, error) { return tt.latest, tt.latestErr }

			// Act
			err := e.EnsureID(context.Background(), "new-holder")

			// Assert
			if (err != nil) != tt.wantErr || installed != tt.wantInstall {
				t.Fatalf("EnsureID = %v, installed %q; want error %v, installed %q", err, installed, tt.wantErr, tt.wantInstall)
			}
			if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Operation: op, Message: tt.wantRecord, Match: func(r dlog.Record) bool {
				return r.Context["holder"] == "new-holder"
			}}); !ok {
				t.Fatalf("records = %+v, want %q naming the new holder", log.Records(), tt.wantRecord)
			}
		})
	}
}

func TestHolderOfSocketFindsTheHolderThatHoldsIt(t *testing.T) {
	holders := []Holder{{ID: "store-holder", Control: "/c.sock", Sockets: []string{"/store.sock", "/store-read.sock"}}}
	tests := []struct {
		name   string
		socket string
		want   string
		wantOK bool
	}{
		{name: "a held socket names its holder", socket: "/store-read.sock", want: "store-holder", wantOK: true},
		{name: "a socket no holder declares names none", socket: "/tmp/test-store.sock"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, ok := HolderOfSocket(holders, tt.socket)

			// Assert
			if got != tt.want || ok != tt.wantOK {
				t.Fatalf("HolderOfSocket = (%q, %v), want (%q, %v)", got, ok, tt.want, tt.wantOK)
			}
		})
	}
}

func TestServingIDProbesAndInstallsNothing(t *testing.T) {
	tests := []struct {
		name        string
		id          string
		probe       error
		holdersErr  error
		wantServing bool
		wantErr     bool
	}{
		{name: "a holder that answers serves", id: "h", wantServing: true},
		{name: "a control socket nothing serves is not served", id: "h", probe: fmt.Errorf("%w: dial", sockethold.ErrNoHolder)},
		{name: "a holder that fails its probe is an error", id: "h", probe: errors.New("i/o timeout"), wantErr: true},
		{name: "an undeclared holder is an error", id: "nothing", wantErr: true},
		{name: "declared holders that cannot be read are an error", id: "h", holdersErr: errors.New("parse the manifest"), wantErr: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			installed := false
			e := &Ensurer{
				Holders: func() ([]Holder, error) { return []Holder{{ID: "h", Control: "/h.sock"}}, tt.holdersErr },
				Probe:   func(context.Context, string) error { return tt.probe },
				Install: func(context.Context, string) error { installed = true; return nil },
				Log:     dlog.NewTestLogger(),
			}

			// Act
			serving, err := e.ServingID(context.Background(), tt.id)

			// Assert
			if serving != tt.wantServing || (err != nil) != tt.wantErr || installed {
				t.Fatalf("ServingID = (%v, %v), installed %v; want (%v, error %v) and nothing installed", serving, err, installed, tt.wantServing, tt.wantErr)
			}
		})
	}
}

func TestInstallBoundIsTwoToThreeTimesTheMeasuredInstall(t *testing.T) {
	// Arrange
	low, high := 2*InstallMeasured, 3*InstallMeasured

	// Act
	bound := InstallBound

	// Assert
	if bound < low || bound > high {
		t.Fatalf("InstallBound = %v, want between %v and %v (2x to 3x InstallMeasured %v)", bound, low, high, InstallMeasured)
	}
}

// declaredAs is an Ensurer's Holders answering HOLDERS at every read.
func declaredAs(holders ...Holder) func() ([]Holder, error) {
	return func() ([]Holder, error) { return holders, nil }
}
