package topbar

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// THE PRODUCTION-CHECKS CHIP is the daemon's view of the workspace's
// repository's production checks (agentrepl.v1.UpdateProductionPause). It
// rides the naming (Naming.ProductionChecks) so the strip the naming
// completes already draws it, and a pause or a resume is stated alone
// (SetProductionChecks) for every workspace of the repository, since the
// standing is the repository's.

// SetProductionChecks replaces the workspace's production-checks chip
// standing, leaving the rest of the naming as it is.
func (r *resolver) SetProductionChecks(ws ids.WorkspaceID, chip ProductionChecks) {
	r.mutate(ws, "daemon.topbar.set_production_checks", "the topbar took the workspace's repository's production-check standing",
		dlog.Context{"on": chip.On, "paused": chip.Paused, "mediator": chip.Mediator, "repository": chip.RepositoryDir},
		func(s *wsState) {
			s.naming.ProductionChecks = chip
		})
}

// productionChecksChip projects the standing onto the chip: nil when the
// repository checks no production, else its arm, the repository a click acts
// on, the hover naming the mediator, and the menu a click opens: the auto row
// that pauses or resumes the automatic checks, and the run row.
func productionChecksChip(chip ProductionChecks) *frontendv1.TopbarProductionChecks {
	if !chip.On {
		return nil
	}
	reviewer := "its production mediator, not made yet"
	if chip.Mediator != "" {
		reviewer = chip.Mediator
	}
	out := &frontendv1.TopbarProductionChecks{
		Repository: &workspacev1.RepositoryRef{Id: string(chip.Repository), Dir: chip.RepositoryDir},
		Menu: &frontendv1.TopbarProductionChecksMenu{
			Auto: productionChecksAutoRow(chip.Paused),
			Run: &frontendv1.TopbarProductionChecksRun{
				Label:  &frontendv1.TopbarProductionChecksOptionLabel{Text: "run"},
				Detail: &frontendv1.TopbarProductionChecksOptionDetail{Text: fmt.Sprintf("review everything production logged now: %s proposes fixes for you to approve", reviewer)},
			},
		},
	}
	if chip.Paused {
		out.Standing = &frontendv1.TopbarProductionChecks_Paused{Paused: &frontendv1.TopbarProductionChecksPaused{}}
		out.Tooltip = &frontendv1.TopbarProductionChecksTooltip{Text: fmt.Sprintf("Automatic production checks are off: %s is told no span · click to choose auto or run", reviewer)}
		return out
	}
	out.Standing = &frontendv1.TopbarProductionChecks_Running{Running: &frontendv1.TopbarProductionChecksRunning{}}
	out.Tooltip = &frontendv1.TopbarProductionChecksTooltip{Text: fmt.Sprintf("Automatic production checks are on, reviewed by %s · click to choose auto or run", reviewer)}
	return out
}

// productionChecksAutoRow is the menu's auto row: selected while the
// automatic checks run, and saying what a click does from there.
func productionChecksAutoRow(paused bool) *frontendv1.TopbarProductionChecksAuto {
	row := &frontendv1.TopbarProductionChecksAuto{Label: &frontendv1.TopbarProductionChecksOptionLabel{Text: "auto"}}
	if paused {
		row.Standing = &frontendv1.TopbarProductionChecksAuto_Off{Off: &frontendv1.TopbarProductionChecksAutoOff{}}
		row.Detail = &frontendv1.TopbarProductionChecksOptionDetail{Text: "off: no span between landings is reviewed · click to turn on"}
		return row
	}
	row.Standing = &frontendv1.TopbarProductionChecksAuto_On{On: &frontendv1.TopbarProductionChecksAutoOn{}}
	row.Detail = &frontendv1.TopbarProductionChecksOptionDetail{Text: "on: each span between landings is reviewed · click to turn off"}
	return row
}
