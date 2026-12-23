package merge

import (
	"context"
	"sync"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/wsm"
)

const opRepositoryName = "daemon.merge.repository_name"

// repositoryNames remembers each queue's registered repository name, by the
// queue's canonical key, so a metric's repository label costs no registry
// read after the first. The zero value is ready.
type repositoryNames struct {
	mu    sync.Mutex
	names map[string]string
}

// repositoryName answers the name of the registered repository whose queue
// KEY is: wsm.Repository.Name, the value of the `repository` label of
// zettel_workspaces, so every metric names a repository one way. The queue
// is found by queueKeyed, as every lookup of a listed queue by its key is. A
// queue whose repository was forgotten is no fault, as its drain says, and is
// recorded at INFO; a registry that cannot be read is recorded at ERROR.
// Either answers "", so the metric's series shows the gap.
func (o *orchestrator) repositoryName(ctx context.Context, key wsm.RepoKey) string {
	canonical := canonicalKey(key)
	o.repoNames.mu.Lock()
	name, ok := o.repoNames.names[canonical]
	o.repoNames.mu.Unlock()
	if ok {
		return name
	}
	queues, err := o.registeredQueues(ctx, opRepositoryName)
	if err != nil {
		o.deps.Log.Global().Error(opRepositoryName, "could not read the registered repositories to name a queue's metrics", dlog.WithCause(dlog.Context{"repo": string(key)}, err))
		return ""
	}
	q, found := queueKeyed(queues, key)
	if !found {
		o.deps.Log.Global().Info(opRepositoryName, "the repository whose queue a metric was recorded for is no longer registered; the metric names none", dlog.Context{"repo": string(key)})
		return ""
	}
	o.repoNames.mu.Lock()
	defer o.repoNames.mu.Unlock()
	if o.repoNames.names == nil {
		o.repoNames.names = map[string]string{}
	}
	o.repoNames.names[canonical] = q.repository.Name
	return q.repository.Name
}
