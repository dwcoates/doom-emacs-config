package e2e

import (
	"google.golang.org/protobuf/reflect/protoreflect"

	frontendv1 "agentrepl/proto/frontend/v1"
	"agentrepl/protohelpers/oneofarm"
)

// THE FOOTER'S ACTIVITY CELL, READ WHICHEVER STATUS ARM STANDS. Every status
// arm carries its one source under the same field name (footer.proto, the
// status family's rules), so one reader serves every arm and a test never
// misses a line because the status moved underneath it.

// footerActivity answers the standing status arm's activity cell, or nil.
func footerActivity(v *frontendv1.FooterView) protoreflect.Message {
	status := v.GetStrip().GetStatus().ProtoReflect()
	armField := oneofarm.Field(status, "status")
	if armField == nil {
		return nil
	}
	arm := status.Get(armField).Message()
	activity := arm.Descriptor().Fields().ByName("activity")
	if activity == nil || !arm.Has(activity) {
		return nil
	}
	return arm.Get(activity).Message()
}

// footerUsage answers the usage line the cell draws, or nil when the cell
// draws another source.
func footerUsage(v *frontendv1.FooterView) *frontendv1.FooterActivityUsage {
	cell := footerActivity(v)
	if cell == nil {
		return nil
	}
	if usage, ok := cell.Interface().(*frontendv1.FooterActivityUsage); ok {
		return usage
	}
	field := cell.Descriptor().Fields().ByName("usage")
	if field == nil || !cell.Has(field) {
		return nil
	}
	return cell.Get(field).Message().Interface().(*frontendv1.FooterActivityUsage)
}

// footerUsageFigures answers the drawn usage line's figures, or nil.
func footerUsageFigures(v *frontendv1.FooterView) *frontendv1.FooterActivityUsageFigures {
	return footerUsage(v).GetFigures()
}
