package wsm

import (
	"context"
	"database/sql"
	"errors"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/sqlrows"
)

// THE CONFIGURATION NOTICES A WORKSPACE WAS TOLD: one row per unconfigured
// feature (zettel.v1.UnconfiguredFeature, keyed by its arm's name) the
// Configuration Monitor told the workspace about (internal/configmonitor).
// A workspace is told of each feature at most once, so a row stands for the
// workspace's whole life, across every daemon restart and handover, and goes
// with the workspace.
//
// THE ROW IS CLAIMED BEFORE THE NOTICE IS SUBMITTED: the primary key makes
// two claims of one feature by one workspace exclusive, whichever daemon makes
// them, and a submission that fails releases its claim, so a later meeting
// tells the workspace again.

// configurationNoticesDDL is the layout-235 step and the table a fresh file
// creates (schema.go). IT IS ADDITIVE: one new table the previous build
// never names.
const configurationNoticesDDL = `
CREATE TABLE configuration_notices (
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  feature      TEXT NOT NULL CHECK (feature <> ''),
  PRIMARY KEY (workspace_id, feature)
);
`

// errEmptyFeature refuses an empty feature: every notice names its feature.
var errEmptyFeature = errors.New("a configuration notice always names its feature")

// ClaimConfigurationNotice records that workspace ID is told of FEATURE,
// answering true when this call recorded it and false when the workspace was
// already told. An unknown workspace is ErrNotFound; an empty feature is a
// defect in the caller and is refused.
func (s *store) ClaimConfigurationNotice(ctx context.Context, id WorkspaceID, feature string) (bool, error) {
	const op = "daemon.wsm.claim_configuration_notice"
	fields := dlog.Context{"workspace": string(id), "feature": feature}
	if feature == "" {
		s.log.Error(op, "refused a configuration notice naming no feature", withError(fields, errEmptyFeature))
		return false, errEmptyFeature
	}
	var claimed bool
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		var existing string
		if err := scanWorkspaceRow(ctx, tx, id, "id", &existing); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx,
			`INSERT INTO configuration_notices (workspace_id, feature) VALUES (?, ?)
			 ON CONFLICT(workspace_id, feature) DO NOTHING`, id, feature)
		if err != nil {
			return err
		}
		claimed, err = sqlrows.TouchedRow(res)
		return err
	})
	return claimed, err
}

// ReleaseConfigurationNotice deletes workspace ID's claim on FEATURE, so a
// later meeting tells the workspace again: the notice the claim was for was
// never submitted. Releasing a claim that does not stand is not an error.
func (s *store) ReleaseConfigurationNotice(ctx context.Context, id WorkspaceID, feature string) error {
	return s.write(ctx, "daemon.wsm.release_configuration_notice", dlog.Context{"workspace": string(id), "feature": feature},
		func(ctx context.Context, tx *sql.Tx) error {
			_, err := tx.ExecContext(ctx, `DELETE FROM configuration_notices WHERE workspace_id = ? AND feature = ?`, id, feature)
			return err
		})
}
