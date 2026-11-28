package main

import (
	"connectrpc.com/connect"
	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
)

// defaultSummaryWindow is the history `merge-queue summary` covers unless
// -window says otherwise: a day of merges is what an owner checking the queue
// from a phone asks about.
const defaultSummaryWindow = "24h"

// queueSummary prints the merge queue's state as plain text for reading on a
// phone (agentrepl.v1.GetMergeQueueSummary). The daemon composes the text, so
// it is assembled in one place and this verb only prints it. The calling
// workspace's repository is covered unless -repository names another or -all
// asks for every one.
func queueSummary(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here (the default), or a main checkout")
	all := fs.Bool("all", false, "every registered repository")
	window := fs.String("window", defaultSummaryWindow, "the history window: an age (90m, 36h, 7d)")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *all && *repository != "" {
		return c.usageFailed("-all and -repository name the scope twice")
	}
	start, ok := c.whenFlag("window", *window)
	if !ok {
		return exitFailure
	}
	windowMs := c.deps.now().UnixMilli() - start
	if windowMs <= 0 {
		return c.usageFailed("-window must name an age (90m, 36h, 7d), not an instant that is not in the past")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	req := &agentreplv1.GetMergeQueueSummaryRequest{WindowMs: windowMs}
	if *all {
		req.Scope = &agentreplv1.GetMergeQueueSummaryRequest_All{All: &agentreplv1.GetMergeQueueSummaryAllRepositories{}}
	} else {
		name := *repository
		if name == "" {
			name = here
		}
		ref, ok := c.repository(name)
		if !ok {
			return exitFailure
		}
		req.Scope = &agentreplv1.GetMergeQueueSummaryRequest_Repository{Repository: ref}
	}
	resp, err := c.client.GetMergeQueueSummary(c.ctx, connect.NewRequest(req))
	return answerShown(c, resp, err, func(msg *agentreplv1.GetMergeQueueSummaryResponse) (string, error) {
		return describeQueueSummaryRefusal(msg.GetError())
	}, func(msg proto.Message) bool {
		_, err := c.out.Write([]byte(msg.(*agentreplv1.GetMergeQueueSummaryResponse).GetSuccess().GetText()))
		if err != nil {
			return c.failed("print the summary: %v", err)
		}
		return true
	})
}
