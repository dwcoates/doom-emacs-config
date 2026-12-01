package deploy

import (
	"context"
	"errors"
	"fmt"
	"path/filepath"
	"strings"
	"testing"
)

// heldStandalones are the standalone services that take their socket from a
// socket holder, each with the holder id a harness declares for it.
var heldStandalones = []struct {
	service Standalone
	holder  string
}{
	{service: Wifi, holder: "wifi-holder"},
	{service: Watcher, holder: "watcher-holder"},
	{service: Login, holder: "login-holder"},
	{service: Resources, holder: "resources-holder"},
}

// held makes the harness's standalone service S loaded from its definition,
// and every held standalone's socket one its own declared holder holds.
func held(t *testing.T, h *restarterHarness, s Standalone) {
	t.Helper()
	writeFile(t, filepath.Join(h.services.dir, s.Label+".plist"), "<plist/>")
	h.services.loaded[s.Label] = true
	h.r.Holders = map[Component]string{}
	for _, hs := range heldStandalones {
		h.r.Holders[hs.service.Component] = hs.holder
	}
}

func TestAHeldStandaloneIsRestartedAfterItsOwnSocketHolderIsEnsured(t *testing.T) {
	for _, hs := range heldStandalones {
		t.Run(hs.service.Short, func(t *testing.T) {
			// Arrange
			h := newRestarter(t)
			held(t, h, hs.service)

			// Act
			err := h.r.RestartStandalone(context.Background(), hs.service)

			// Assert
			if want := []string{"ensure-holder " + hs.holder, "define " + hs.service.Label, "restart " + hs.service.Label}; err != nil || fmt.Sprint(h.acts()) != fmt.Sprint(want) {
				t.Fatalf("RestartStandalone = %v, acts %v; want %v", err, h.acts(), want)
			}
			if fmt.Sprint(h.ensuredHolders) != "["+hs.holder+"]" {
				t.Fatalf("ensured holders %v, want the service's own holder once", h.ensuredHolders)
			}
		})
	}
}

func TestAHeldStandaloneIsNotRestartedWhenItsHolderCannotBeEnsured(t *testing.T) {
	for _, hs := range heldStandalones {
		t.Run(hs.service.Short, func(t *testing.T) {
			// Arrange
			h := newRestarter(t)
			held(t, h, hs.service)
			h.holderErr = errors.New("no holder serves")

			// Act
			err := h.r.RestartStandalone(context.Background(), hs.service)

			// Assert: the refusal names the service and its holder, and nothing was started or restarted.
			if err == nil || !strings.Contains(err.Error(), hs.holder) || !strings.Contains(err.Error(), hs.service.Display) {
				t.Fatalf("RestartStandalone = %v, want the holder's failure naming the service and the holder", err)
			}
			if fmt.Sprint(h.acts()) != "[ensure-holder "+hs.holder+"]" {
				t.Fatalf("acts %v, want only the holder's failed ensure, and no service act", h.acts())
			}
		})
	}
}

func TestEnsuringAHeldStandaloneLoadedEnsuresItsHolderFirst(t *testing.T) {
	for _, hs := range heldStandalones {
		t.Run(hs.service.Short, func(t *testing.T) {
			// Arrange: the service is unloaded, its definition written.
			h := newRestarter(t)
			held(t, h, hs.service)
			h.services.loaded[hs.service.Label] = false

			// Act
			err := h.r.EnsureStandaloneLoaded(context.Background(), hs.service)

			// Assert
			if err != nil || fmt.Sprint(h.ensuredHolders) != "["+hs.holder+"]" {
				t.Fatalf("EnsureStandaloneLoaded = %v, holders %v; want the holder ensured", err, h.ensuredHolders)
			}
		})
	}
}

func TestAStandaloneWithNoHeldSocketEnsuresNoHolder(t *testing.T) {
	// Arrange: the test service takes no holder's socket.
	h := newRestarter(t)
	testsLoaded(t, h)
	h.r.Holders = map[Component]string{ComponentTests: "tests-holder", ComponentPersistentWifi: "wifi-holder"}

	// Act
	err := h.r.RestartStandalone(context.Background(), Tests)

	// Assert
	if err != nil || len(h.ensuredHolders) != 0 {
		t.Fatalf("RestartStandalone = %v, holders %v; want no holder ensured for a service that is not Held", err, h.ensuredHolders)
	}
}

func TestAHeldStandaloneWhoseSocketNoDeclaredHolderHoldsEnsuresNoHolder(t *testing.T) {
	for _, hs := range heldStandalones {
		t.Run(hs.service.Short, func(t *testing.T) {
			// Arrange: a harness's own socket, no declared holder for this
			// service, while the other held service keeps its own.
			h := newRestarter(t)
			held(t, h, hs.service)
			delete(h.r.Holders, hs.service.Component)

			// Act
			err := h.r.RestartStandalone(context.Background(), hs.service)

			// Assert
			if err != nil || len(h.ensuredHolders) != 0 {
				t.Fatalf("RestartStandalone = %v, holders %v; want no holder ensured", err, h.ensuredHolders)
			}
		})
	}
}
