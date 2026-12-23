package account

import (
	"context"
	"fmt"
	"os"

	"zettel/daemon/internal/dlog"
)

const opDeleteProject = "daemon.account.delete_project"

// DeleteProject implements Resolver: every vendor transcript filed under CWD
// is deleted, under every root, by deleting the vendor's project folder for
// CWD whole (the transcripts and their sidecar directories). A root with no
// folder for CWD has nothing to delete. It is a purge's step
// (internal/workspace), taken only for the directory of a workspace that
// finished: the registry holds each directory once, so the folder holds no
// other workspace's conversations.
func (r *resolver) DeleteProject(ctx context.Context, cwd string) error {
	if err := ctx.Err(); err != nil {
		return err
	}
	for _, root := range r.Roots() {
		dir := ProjectDir(root, cwd)
		fields := dlog.Context{"root": root, "project_dir": dir, "cwd": cwd}
		if _, err := os.Lstat(dir); os.IsNotExist(err) {
			r.log.Debug(opDeleteProject, "the root holds no project folder to delete", fields)
			continue
		} else if err != nil {
			r.log.Error(opDeleteProject, "could not read the vendor's project folder", dlog.WithCause(fields, err))
			return fmt.Errorf("account: read the project folder %s: %w", dir, err)
		}
		if err := os.RemoveAll(dir); err != nil {
			r.log.Error(opDeleteProject, "could not delete the vendor's project folder", dlog.WithCause(fields, err))
			return fmt.Errorf("account: delete the project folder %s: %w", dir, err)
		}
		r.log.Info(opDeleteProject, "deleted the vendor's project folder", fields)
	}
	return nil
}
