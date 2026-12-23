package workspace

import (
	"context"
	"fmt"

	"zettel/daemon/internal/wsm"
)

// repositoryRoot answers the directory of the registered repository REPO.
func repositoryRoot(ctx context.Context, db wsm.DB, repo wsm.RepoID) (string, error) {
	repositories, err := db.ListRepositories(ctx)
	if err != nil {
		return "", fmt.Errorf("read the repository registry: %w", err)
	}
	if repository, found := wsm.RepositoryWithID(repositories, repo); found {
		return repository.Dir, nil
	}
	return "", fmt.Errorf("no repository %q is registered", repo)
}
