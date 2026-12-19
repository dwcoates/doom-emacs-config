package merge

import (
	"context"
	"sync"

	"agent-repld/internal/dlog"
	"agent-repld/internal/wsm"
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
// agentrepl_workspaces, so every metric names a repository one way. A queue
// no registered repository keys is a broken invariant, recorded at ERROR
// with the key, and answers "" so the metric's series shows the gap.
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
		o.deps.Log.Global().Error(opRepositoryName, "could not list the registered repositories to name a queue's metrics", dlog.WithCause(dlog.Context{"repo": string(key)}, err))
		return ""
	}
	o.repoNames.mu.Lock()
	defer o.repoNames.mu.Unlock()
	if o.repoNames.names == nil {
		o.repoNames.names = map[string]string{}
	}
	for _, q := range queues {
		o.repoNames.names[canonicalKey(q.key)] = q.repository.Name
	}
	name, ok = o.repoNames.names[canonical]
	if !ok {
		o.deps.Log.Global().Error(opRepositoryName, "no registered repository keys the queue a metric was recorded for", dlog.Context{"repo": string(key)})
	}
	return name
}
