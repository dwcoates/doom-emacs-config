package footer

import (
	"fmt"

	frontendv1 "agentrepl/proto/frontend/v1"

	"agentrepl/logging/logsite"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// THE ⇉ CHIP AND ITS PANEL ARE THE WORKSPACES THIS WORKSPACE IS SUBSCRIBED TO
// (frontend.v1.FooterExpandedSubscriptions). The children tracker hands the
// footer each subscriber's followed workspaces WHOLE on every change
// (SetSubscriptions), each as an OpenChild: a subscription row is a child row,
// drawn by the same code, whose OpenedAt is when the subscription began.

// SetSubscriptions installs SUBSCRIBER's followed workspaces WHOLE, oldest
// subscription first. An empty list retires the chip and empties the panel.
// Every row has a status mark, as a child's does, or is Settled and has none.
func (r *resolver) SetSubscriptions(subscriber ids.WorkspaceID, followed []OpenChild) {
	for _, row := range followed {
		if (row.Mark.GetArm().GetName() != "") != row.Settled {
			continue
		}
		r.mu.Lock()
		log := r.logOf(subscriber, r.stateLocked(subscriber))
		r.mu.Unlock()
		log.Error("daemon.footer.set_subscriptions", "a subscribed workspace was handed to the footer with neither a status mark nor the settled flag, or with both",
			dlog.Context{
				"subscriber":          string(subscriber),
				"followed_id":         row.Ref.GetId(),
				"followed_name":       row.Name,
				"mark":                row.Mark.String(),
				"settled":             row.Settled,
				"invariant_violation": "the children tracker hands only subscriptions whose status is decided",
			})
		panic(fmt.Sprintf("footer: subscribed workspace %q of %q handed with neither a status mark nor the settled flag, or with both", row.Ref.GetId(), subscriber))
	}
	r.mutate(subscriber, "daemon.footer.set_subscriptions", logsite.Msg("the footer took the workspace's subscriptions"),
		dlog.Context{"subscriptions": len(followed)}, func(s *wsState) { s.subscriptions = append([]OpenChild(nil), followed...) })
}

// subscriptionsChip is the ⇉ chip, nil when the workspace follows nothing.
func (s *wsState) subscriptionsChip() *frontendv1.FooterChipSubscriptions {
	if len(s.subscriptions) == 0 {
		return nil
	}
	return &frontendv1.FooterChipSubscriptions{Count: uint32(len(s.subscriptions))}
}

// subscriptionsPanel is the ⇉ panel: one child-shaped row per subscription.
func (s *wsState) subscriptionsPanel() *frontendv1.FooterExpandedSubscriptions {
	return &frontendv1.FooterExpandedSubscriptions{Rows: childRows(s.subscriptions)}
}
