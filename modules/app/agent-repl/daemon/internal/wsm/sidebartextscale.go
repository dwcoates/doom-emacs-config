package wsm

import "context"

// DefaultSidebarTextScale is the sidebar text zoom multiplier when no
// preference has ever been set, which an ABSENT sidebar_text_scale row means.
// The daemon's clamp range is the server package's; this is only the
// persistence default.
const DefaultSidebarTextScale = 1.0

// sidebarTextScaleDDL is the layout-264 addition: the single daemon-global
// sidebar text zoom (frontend.v1.SidebarTextScale), persisted so the zoom a
// trackpad pinch over the sidebar settled at survives a daemon restart. A
// SINGLETON like feed_text_scale, whose shape it shares: the CHECK (id = 1)
// makes "one preference" structural, and an absent row reads as the default
// scale (1.0). IT IS ADDITIVE: the previous build names no such table.
const sidebarTextScaleDDL = `
CREATE TABLE sidebar_text_scale (
  id    INTEGER PRIMARY KEY CHECK (id = 1),
  scale REAL NOT NULL
);
`

// sidebarTextScaleTable is the sidebar's zoom (sidebarTextScaleDDL).
var sidebarTextScaleTable = textScaleTable{
	name:     "sidebar_text_scale",
	putOp:    "daemon.wsm.put_sidebar_text_scale",
	readOp:   "daemon.wsm.sidebar_text_scale",
	fallback: DefaultSidebarTextScale,
}

// PutSidebarTextScale persists the sidebar text zoom, replacing any current
// value (putTextScale).
func (s *store) PutSidebarTextScale(ctx context.Context, scale float64) error {
	return s.putTextScale(ctx, sidebarTextScaleTable, scale)
}

// SidebarTextScale loads the persisted sidebar text zoom, or
// DefaultSidebarTextScale when none is set (textScale).
func (s *store) SidebarTextScale(ctx context.Context) (float64, error) {
	return s.textScale(ctx, sidebarTextScaleTable)
}
