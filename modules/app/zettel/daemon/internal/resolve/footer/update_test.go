package footer

import (
	"testing"

	frontendv1 "zettel/proto/frontend/v1"

	"zettel/daemon/internal/deployprogress"
	"zettel/daemon/internal/ids"
)

// updatePhase names the drawn update line's phase arm, "" when none stands.
func updatePhase(strip *frontendv1.FooterStrip) string {
	switch strip.GetDeploy().GetPhase().(type) {
	case *frontendv1.FooterStatusActivityUpdate_Building:
		return "building"
	case *frontendv1.FooterStatusActivityUpdate_Installing:
		return "installing"
	case *frontendv1.FooterStatusActivityUpdate_RestartingServices:
		return "restarting_services"
	case *frontendv1.FooterStatusActivityUpdate_HandingOver:
		return "handing_over"
	case *frontendv1.FooterStatusActivityUpdate_Waiting:
		return "waiting"
	default:
		return ""
	}
}

func TestEachDeployPhaseDrawsItsOwnArm(t *testing.T) {
	tests := []struct {
		name  string
		phase deployprogress.Phase
		want  string
	}{
		{"the build", deployprogress.Building, "building"},
		{"the install", deployprogress.Installing, "installing"},
		{"the service restarts", deployprogress.RestartingServices, "restarting_services"},
		{"the handover", deployprogress.HandingOver, "handing_over"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			connected(h)

			// Act
			h.r.SetDeployProgress(&deployprogress.Progress{Phase: tt.phase})

			// Assert
			if got := updatePhase(h.view(t).GetStrip()); got != tt.want {
				t.Fatalf("update phase = %q, want %q", got, tt.want)
			}
		})
	}
}

func TestTheUpdateLineStandsOnEveryWorkspacesStrip(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	other := ids.WorkspaceID("ws-2")
	if err := h.r.SetWorkspaceDir(other, t.TempDir()); err != nil {
		t.Fatalf("SetWorkspaceDir: %v", err)
	}
	h.r.Prime(other)

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Installing})

	// Assert
	for _, ws := range []ids.WorkspaceID{testWS, other} {
		view, ok := h.r.Topic(ws).Latest()
		if !ok || updatePhase(view.GetStrip()) != "installing" {
			t.Fatalf("workspace %s drew %+v, want the installing line", ws, view.GetStrip().GetStatus())
		}
	}
}

func TestTheBuildNamesEveryComponentItBuilds(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	components := deployprogress.All()

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Building, Components: components})

	// Assert
	drawn := h.view(t).GetStrip().GetDeploy().GetBuilding().GetComponents()
	if len(drawn) != len(components) {
		t.Fatalf("components = %d, want %d", len(drawn), len(components))
	}
	for i, c := range drawn {
		if c.GetComponent() == nil {
			t.Fatalf("component %d (%s) drew no arm", i, components[i])
		}
	}
}

func TestTheServiceRestartNamesTheServices(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{
		Phase:      deployprogress.RestartingServices,
		Components: []deployprogress.Component{deployprogress.Store, deployprogress.Sidecar},
	})

	// Assert
	services := h.view(t).GetStrip().GetDeploy().GetRestartingServices().GetServices()
	if len(services) != 2 || services[0].GetStore() == nil || services[1].GetSidecar() == nil {
		t.Fatalf("services = %+v, want the store then the sidecar", services)
	}
}

func TestABusyWorkspaceUnderADrainingMoveDrawsWaitingWithItsCounts(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})
	h.r.OnLiveWorkChanged(testWS, liveSet([]string{"agent-1"}, []string{"shell-1"}, nil))

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver, Draining: true})

	// Assert
	waiting := h.view(t).GetStrip().GetDeploy().GetWaiting()
	if waiting == nil || waiting.GetTurns() != 1 || waiting.GetBackground() != 2 {
		t.Fatalf("waiting = %+v, want one turn and two background items", waiting)
	}
}

func TestTheWaitingCountsFallAsTheWorkDrains(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnLiveWorkChanged(testWS, liveSet(nil, []string{"shell-1", "shell-2"}, nil))
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver, Draining: true})

	// Act
	h.r.OnLiveWorkChanged(testWS, liveSet(nil, []string{"shell-2"}, nil))

	// Assert
	waiting := h.view(t).GetStrip().GetDeploy().GetWaiting()
	if waiting.GetBackground() != 1 || waiting.GetTurns() != 0 {
		t.Fatalf("waiting = %+v, want the one shell still running", waiting)
	}
}

func TestADrainedWorkspaceDrawsTheHandoverAgain(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.OnLiveWorkChanged(testWS, liveSet(nil, []string{"shell-1"}, nil))
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver, Draining: true})

	// Act
	h.r.OnLiveWorkChanged(testWS, LiveWorkSet{})

	// Assert
	if got := updatePhase(h.view(t).GetStrip()); got != "handing_over" {
		t.Fatalf("update phase = %q, want handing_over once nothing is left to wait on", got)
	}
}

func TestAForcedMoveNeverDrawsWaiting(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetTurn(testWS, &TurnStarted{At: instant})

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver})

	// Assert
	if got := updatePhase(h.view(t).GetStrip()); got != "handing_over" {
		t.Fatalf("update phase = %q, want handing_over: a forced move waits on nothing", got)
	}
}

func TestANilProgressClearsTheLine(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver})

	// Act
	h.r.SetDeployProgress(nil)

	// Assert
	if got := updatePhase(h.view(t).GetStrip()); got != "" {
		t.Fatalf("update phase = %q, want no update line", got)
	}
}

func TestAProgressWithNoPhaseIsRefusedAtError(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{})

	// Assert
	if got := updatePhase(h.view(t).GetStrip()); got != "" {
		t.Fatalf("update phase = %q, want nothing drawn", got)
	}
	if !hasLevel(h.log.Records(), "error", opDeployProgress) {
		t.Fatalf("no ERROR %s was recorded", opDeployProgress)
	}
}

func TestEveryUpdateLineChangeIsRecordedAtInfo(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Installing})

	// Assert
	for _, rec := range h.log.Records() {
		if rec.Operation == "daemon.footer.activity_line_changed" && rec.Level == "info" &&
			rec.Context["kind"] == deployLineKind && rec.Context["cause"] == opDeployProgress {
			return
		}
	}
	t.Fatalf("no INFO activity_line_changed record named the update line")
}

// TestEveryComponentDrawsAnArm walks the whole vocabulary, so a component
// added to deployprogress without an arm here fails it. Each component draws
// the arm its own spelling names: the vocabulary is spelled as the wire's
// component arms.
func TestEveryComponentDrawsAnArm(t *testing.T) {
	for _, c := range deployprogress.All() {
		t.Run(string(c), func(t *testing.T) {
			// Arrange
			component := c

			// Act
			drawn := updateComponent(component)

			// Assert
			if drawn.GetComponent() == nil {
				t.Fatalf("component %q drew no arm", component)
			}
			message := drawn.ProtoReflect()
			arm := message.WhichOneof(message.Descriptor().Oneofs().ByName("component"))
			if got := string(arm.Name()); got != string(component) {
				t.Fatalf("component %q drew the %q arm, want the arm it spells", component, got)
			}
		})
	}
}

func TestAFinishedDeployTakesTheUpdateLineDown(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.HandingOver})

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{Phase: deployprogress.Updated})

	// Assert
	if got := updatePhase(h.view(t).GetStrip()); got != "" {
		t.Fatalf("update phase = %q, want no update line once the deploy is done", got)
	}
}

func TestAFinishedDeployIsRecordedWithTheStepsLeftForLater(t *testing.T) {
	// Arrange
	h := newHarness(t)
	connected(h)

	// Act
	h.r.SetDeployProgress(&deployprogress.Progress{
		Phase: deployprogress.Updated,
		Notes: map[ids.WorkspaceID][]deployprogress.Note{testWS: {deployprogress.ShimWhenIdle}},
	})

	// Assert
	got := eventsOf(h, eventUpdated)
	if len(got) != 1 || got[0].said != "a deploy finished with 1 of this workspace's steps left for later" {
		t.Fatalf("events = %+v, want the finished deploy with its one step left", got)
	}
}
