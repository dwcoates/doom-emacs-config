package main

import (
	"context"
	"encoding/json"
	"errors"
	"flag"
	"fmt"
	"io"
	"os"
	"path/filepath"
	"slices"
	"sort"
	"strconv"
	"strings"
	"time"

	"connectrpc.com/connect"
	"google.golang.org/protobuf/encoding/protojson"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	"agentrepl/proto/agentrepl/v1/agentreplv1connect"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
	"agentrepl/protohelpers/rosterwalk"

	"agent-repld/internal/agentverbs"
	"agent-repld/internal/dirpath"
	"agent-repld/internal/envc"
	"agent-repld/internal/ghrefs"
	"agent-repld/internal/lifecycleconfig"
	"agent-repld/internal/prioritywire"
	"agent-repld/internal/prompthandler"
	"agent-repld/internal/resolve/feed"
	"agent-repld/internal/shimclient"
	"agent-repld/internal/stateroot"
	"agent-repld/internal/watchkeys"
	"agent-repld/internal/workspace"
	"agent-repld/internal/workspacesubs"
	"agent-repld/internal/wsm"
)

// THE AGENT API'S COMMANDS: seven nouns over the serving daemon's rpcs.
//
//	agent-repld workspace    create | prompt | set | finished | open | close | kill
//	                         compact | status | list | subscribe | unsubscribe | gate
//	                         subsections | place
//	agent-repld merge-queue  status | summary | dequeue | move-up | move-down | requeue | discard | pause | resume
//	                         subscribe | unsubscribe
//	agent-repld repository   register
//	agent-repld editor       eval
//	agent-repld runtime      deploy-hold | roll-out-landing | health | prune-storage
//	                         reap-worktrees
//	agent-repld test         run (testcli.go)
//	agent-repld logs         sites (logscli.go)
//
// EVERY COMMAND IS ONE RPC (a `set` with several flags is one rpc per flag,
// in order), and its answer is printed as protojson. The daemon decides
// everything; the command never touches git. A command exits 0 on success,
// exitRefused when the daemon answers the response's `error` arm, and
// exitFailure when the call itself fails.
//
// WHO ASKED IS THE CALLING WORKSPACE: the workspace whose worktree contains
// the caller's working directory, read off the daemon's roster. A command
// run from a directory that is no workspace is refused, unless `-as-user`
// says the user asks (a person at a shell, never an agent).
//
// A WORKSPACE IS NAMED by its roster name, by a directory (anything with a
// `/`), or as `here` for the calling workspace.
//
// NOTHING IS DEFAULTED that the contract makes a choice: a create names its
// repository, topology and context; a merge names its placement.

// The nouns' names on the command line.
const (
	workspaceNoun  = "workspace"
	mergeQueueNoun = "merge-queue"
	repositoryNoun = "repository"
	editorNoun     = "editor"
	runtimeNoun    = "runtime"
)

// exitRefused is a command the daemon answered with its error arm.
const exitRefused = 6

// here names the calling workspace, and its repository.
const here = "here"

// cliDeps are the commands' seams onto the daemon, injected so the commands
// are tested without one.
type cliDeps struct {
	// address answers the serving daemon's address for a state-dir flag.
	address func(stateDir string) (string, error)
	// client is the daemon's client at an address, with OPTIONS applied (a dry
	// run's interceptor).
	client func(address string, options ...connect.ClientOption) agentreplv1connect.AgentReplClient
	// roster reads the daemon's roster once.
	roster func(ctx context.Context, client agentreplv1connect.AgentReplClient) (*frontendv1.WorkspaceRoster, error)
	// locate answers the workspaces a LocateWorkspace request names.
	locate func(ctx context.Context, client agentreplv1connect.AgentReplClient, req *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, error)
	getwd  func() (string, error)
	// getenv reads the command's environment: the session's
	// AGENT_REPL_WORKSPACE_DIR, which names the workspace `here` is when the
	// working directory is in no workspace's own worktree.
	getenv func(string) string
	// isWorktreeRoot reports whether a directory is the root of a git
	// worktree, which the caller's own worktree is found by.
	isWorktreeRoot func(dir string) (bool, error)
	// mintKey mints an idempotency key.
	mintKey func(prefix string) (string, error)
	// now is the current instant, which a relative time flag counts back from.
	now func() time.Time
	// home answers the user's home directory, which a leading `~/` in a path
	// flag names.
	home func() (string, error)
	// stdin is what a verb reading its input from standard input reads (a
	// deploy intake's dispatched problems).
	stdin io.Reader
}

// productionCLIDeps reaches the real serving daemon.
func productionCLIDeps() cliDeps {
	return cliDeps{
		address: func(stateDir string) (string, error) {
			layout, err := stateroot.Root(stateDir, envc.Load().WithStateDir(stateDir).StateDir())
			if err != nil {
				return "", fmt.Errorf("resolve the state root: %w", err)
			}
			return servingAddress(layout)
		},
		client:         newDaemonClient,
		roster:         readRoster,
		locate:         locateWorkspaces,
		getwd:          os.Getwd,
		getenv:         os.Getenv,
		isWorktreeRoot: isWorktreeRoot,
		mintKey:        prompthandler.MintKey,
		now:            time.Now,
		home:           os.UserHomeDir,
		stdin:          os.Stdin,
	}
}

// readRoster reads the workspaces stream of the first push the daemon
// sends, which carries every stream: the open and backlogged workspaces the CLI
// names.
func readRoster(ctx context.Context, client agentreplv1connect.AgentReplClient) (*frontendv1.WorkspaceRoster, error) {
	stream, err := openDaemonStream(ctx, client.WatchWorkspaceRoster, &agentreplv1.WatchWorkspaceRosterRequest{})
	if err != nil {
		return nil, err
	}
	defer stream.Close()
	if stream.Receive() {
		if roster := stream.Msg().GetStreams().GetWorkspaces(); roster != nil {
			return roster, nil
		}
		return nil, errors.New("the daemon's first roster frame carried no workspaces stream")
	}
	if err := stream.Err(); err != nil {
		return nil, err
	}
	return nil, errors.New("the roster stream ended before its first frame")
}

// locateWorkspaces asks the daemon which workspaces REQ names. The registry
// answers, not the roster, so a backlogged workspace and an open workspace
// the sidebar does not draw are found (agentrepl.v1.LocateWorkspace).
func locateWorkspaces(ctx context.Context, client agentreplv1connect.AgentReplClient, req *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, error) {
	resp, err := client.LocateWorkspace(ctx, connect.NewRequest(req))
	if err != nil {
		return nil, err
	}
	success := resp.Msg.GetSuccess()
	if success == nil {
		return nil, errors.New("the daemon's locate answer carried no outcome")
	}
	return success.GetWorkspaces(), nil
}

// cliCommand is one subcommand of a noun.
type cliCommand struct {
	usage string
	run   func(c *cliCall, args []string) int
}

// cliNouns are every noun's subcommands.
var cliNouns = map[string]map[string]cliCommand{
	workspaceNoun: {
		"create":                 {usage: "create -repository here|DIR -relationship child|peer [-parent SPACE|WS [-new-subsection]] [-lands-into WS|main] [-origin-master] [-source-branch BRANCH] -context fresh|fork|subagent|transcript [-fork WS] [-subagent ID] [-transcript PATH] [-one-shot [-close-after WS] [-cleanup-source-worktree] [-compact-requester-after] [-profile-gate]] [-prompt TEXT] [-name NAME] [-model M] [-priority p05|p1|p2|p3] [-pre-deploy-prompt TEXT] [-pre-deploy-script PATH:SECONDS] [-post-deploy-prompt TEXT] [-post-deploy-script PATH:SECONDS] [-slack-thread URL [-slack-subscribe " + slackModes + "]] [-originator emoji-ack|user-or-workspace] [-as-user]", run: workspaceCreate},
		"prompt":                 {usage: "prompt [-as-user] [-slack-forward URL] WS TEXT", run: workspacePrompt},
		"gather":                 {usage: "gather -workspaces A,B,C -prompt TEXT [-as-user]", run: workspaceGather},
		"gather-status":          {usage: "gather-status GATHER", run: workspaceGatherStatus},
		"set":                    {usage: "set WS [-backlogged|-shown] [-priority p05|p1|p2|p3|none] [-parent SPACE|WS [-new-subsection]] [-lands-into WS|main] [-one-shot|-not-one-shot] [-await WS|-not-awaiting] [-name NAME] [-remote-control on|off] [-tree-wrap auto|COLUMNS] [-permission-mode MODE] [-effort low|medium|high|xhigh|max] [-account LOGIN_ROOT] [-default-model M] [-queue-bypass on|off [-context full|compacted|existing|existing-plus-compacted]] [-as-user]", run: workspaceSet},
		"summary":                {usage: "summary WS -long LONG_SUMMARY -short SHORT_SUMMARY", run: workspaceSummary},
		"activity":               {usage: "activity WS -text ACTIVITY", run: workspaceActivity},
		"link":                   {usage: "link WS (-url URL -label TEXT -owned [-announces URL]|-reference | -relabel URL -to TEXT [-relabel URL -to TEXT]... | -remove URL | -show URL [-show URL]... | -clear)", run: workspaceLink},
		"finished":               {usage: "finished WS [-outcome landed|delivered|abandoned] [-placement back|front|behind=MERGE] [-version-part minor|patch -changelog-line TEXT] [-profile-gate] [-as-user] | finished WS -cancel [-as-user]", run: workspaceFinished},
		"open":                   {usage: "open WS", run: workspaceOpen},
		"kill":                   {usage: "kill WS", run: workspaceKill},
		"select":                 {usage: "select WS", run: workspaceSelect},
		"restart":                {usage: "restart WS [-when-idle]", run: workspaceRestart},
		"park":                   {usage: "park WS|-all", run: workspacePark},
		"interrupt":              {usage: "interrupt WS [-confirm-agents] | interrupt WS -all-agents", run: workspaceInterrupt},
		"compact":                {usage: agentverbs.CompactUsage, run: workspaceCompact},
		"model":                  {usage: agentverbs.ModelUsage, run: workspaceModel},
		"status":                 {usage: "status WS", run: workspaceStatus},
		"list":                   {usage: "list [-login here|WS | -login-root ROOT]", run: workspaceList},
		"find":                   {usage: "find [-repository here|DIR] [-since WHEN] [-until WHEN] [-turned-since WHEN] [-turned-until WHEN] [-standing open|finished|landed] [-text TEXT] [-created-by WS] [-parent WS] [-ended-since WHEN] [-login here|WS | -login-root ROOT] [-limit N|-all]", run: workspaceFind},
		"subscribe":              {usage: "subscribe WS -events " + allNoticeEvents, run: workspaceSubscribe},
		"unsubscribe":            {usage: "unsubscribe WS", run: workspaceUnsubscribe},
		"pr-subscribe":           {usage: "pr-subscribe WS -pr URL|#N|OWNER/REPO#N [-events " + allPullRequestEvents + "]", run: workspacePullRequestSubscribe},
		"pr-unsubscribe":         {usage: "pr-unsubscribe WS -pr URL|OWNER/REPO#N", run: workspacePullRequestUnsubscribe},
		"pr-subscriptions":       {usage: "pr-subscriptions WS", run: workspacePullRequestSubscriptions},
		"pr-comment":             {usage: "pr-comment WS -pr URL|OWNER/REPO#N (-body TEXT | -body-file PATH) [-in-reply-to COMMENT_ID]", run: workspacePullRequestComment},
		"gh-queue-subscribe":     {usage: "gh-queue-subscribe WS [-repository OWNER/REPO] [-branch BRANCH]", run: workspaceGithubQueueSubscribe},
		"gh-queue-unsubscribe":   {usage: "gh-queue-unsubscribe WS -queue OWNER/REPO@BRANCH", run: workspaceGithubQueueUnsubscribe},
		"gh-queue-subscriptions": {usage: "gh-queue-subscriptions WS", run: workspaceGithubQueueSubscriptions},
		"run-subscribe":          {usage: "run-subscribe WS -run URL|ID [-repository OWNER/REPO]", run: workspaceGithubRunSubscribe},
		"run-unsubscribe":        {usage: "run-unsubscribe WS -run URL|ID [-repository OWNER/REPO]", run: workspaceGithubRunUnsubscribe},
		"run-subscriptions":      {usage: "run-subscriptions WS", run: workspaceGithubRunSubscriptions},
		"slack-subscribe":        {usage: "slack-subscribe WS -thread URL -mode " + slackModes, run: workspaceSlackSubscribe},
		"slack-unsubscribe":      {usage: "slack-unsubscribe WS -thread URL", run: workspaceSlackUnsubscribe},
		"slack-close":            {usage: "slack-close WS -thread URL (slack-unsubscribe)", run: workspaceSlackUnsubscribe},
		"slack-mode":             {usage: "slack-mode WS -thread URL -mode " + slackModes, run: workspaceSlackMode},
		"slack-subscriptions":    {usage: "slack-subscriptions WS", run: workspaceSlackSubscriptions},
		"slack-tail":             {usage: "slack-tail WS -thread URL [-limit N]", run: workspaceSlackTail},
		"slack-post":             {usage: "slack-post WS -thread URL -text \":emoji: TEXT\" [-force]", run: workspaceSlackPost},
		"notify":                 {usage: "notify WS TEXT", run: workspaceNotify},
		"open-link":              {usage: "open-link WS URL", run: workspaceOpenLink},
		"pass-gate":              {usage: "pass-gate WS", run: workspacePassGate},
		"keep-live":              {usage: "keep-live WS", run: workspaceKeepLive},
		"spaces":                 {usage: "spaces WS", run: workspaceSpaces},
	},
	mergeQueueNoun: {
		"status":             {usage: "status [-repository here|DIR]", run: queueStatus},
		"landings":           {usage: "landings -repository here|DIR -since WHEN [-until WHEN]", run: queueLandings},
		"summary":            {usage: "summary [-repository here|DIR|-all] [-window AGE]", run: queueSummary},
		"record-landing":     {usage: "record-landing -repository DIR -branch BRANCH -head COMMIT (land-direct.sh's report; the caller is the workspace whose worktree it runs in)", run: queueRecordLanding},
		"dequeue":            {usage: "dequeue MERGE|here", run: queueDequeue},
		"move-up":            {usage: "move-up MERGE|here", run: queueMove(true)},
		"move-down":          {usage: "move-down MERGE|here", run: queueMove(false)},
		"move":               {usage: "move MERGE|here -placement front|back|behind=MERGE|index=N", run: queueMoveTo},
		"requeue":            {usage: "requeue MERGE|here [-placement back|front|behind=MERGE] [-model M]", run: queueRequeue},
		"discard":            {usage: "discard MERGE|here", run: queueDiscard},
		"pause":              {usage: "pause -repository here|DIR|all [-hard] [-to-land]", run: queuePause(true)},
		"resume":             {usage: "resume -repository here|DIR|all", run: queuePause(false)},
		"release-escalation": {usage: "release-escalation -repository here|DIR", run: queueReleaseEscalation},
		"give-up":            {usage: "give-up -reason TEXT", run: queueGiveUp},
		"already-landed":     {usage: "already-landed -reason TEXT", run: queueAlreadyLanded},
		"subscribe":          {usage: "subscribe [-repository here|DIR]", run: queueSubscribe},
		"check":              {usage: "check approve|escalate [-problems]|dispatch -summary TEXT (problems are JSON on stdin) | check ignore -operation OP [-message TEXT] -why TEXT | check unignore -operation OP [-message TEXT]", run: queueDeployCheck},
		"unsubscribe":        {usage: "unsubscribe [-repository here|DIR]", run: queueUnsubscribe},
	},
	repositoryNoun: {
		"register": {usage: "register here|PATH", run: repositoryRegister},
		"forget":   {usage: "forget here|PATH | forget -under DIR", run: repositoryForget},
	},
	slackNoun: {
		"status":     {usage: "status", run: slackStatus},
		"watch-user": {usage: "watch-user USER_ID", run: slackWatchUser},
		"repository": {usage: "repository here|DIR", run: slackRepository},
		"bind":       {usage: "bind EMOJI -thread announced|subscribed [-mode " + slackModes + "] [-one-shot] [-priority p05|p1|p2|p3]", run: slackBind},
		"unbind":     {usage: "unbind EMOJI", run: slackUnbind},
	},
	editorNoun: {
		"eval": {usage: "eval [-workspace WS] TEXT", run: editorEval},
	},
	testNoun: {
		"run":        {usage: "run [-workspace WS] [-worktree DIR] [-go DIR[=TestA,TestB/sub/path]]... [-vitest FILE[=FULL NAME]]... [-ert FILE[=test-a,test-b]]... [-harness SCRIPT[=group1,group2]]... [-suite NAME]... [-every-suite] [-coverage] [-record] [-remeasure] [-debug-info] [-runs N [-stop-at-first-failure]] [-no-reuse|-ungoverned|-cpu-load N -as-user]", run: testRun},
		"redundancy": {usage: "redundancy go|vitest|report [-workspace WS] FLAGS (testrun redundancy's own flags)", run: testRedundancy},
	},
	logsNoun: {
		"sites": {usage: "sites -since WHEN [-until WHEN] [-level debug|info|warn|error]", run: logsSites},
	},
	productionCheckNoun: {
		"decide":            {usage: "decide -summary TEXT", run: productionDecide},
		"dispatch":          {usage: "dispatch -summary TEXT (the children are JSON on stdin)", run: productionDispatch},
		"dispatch-approved": {usage: "dispatch-approved -summary TEXT (the children the user approved from a run, JSON on stdin)", run: productionDispatchApproved},
		"fold":              {usage: "fold -folded CHILD -surviving CHILD", run: productionFold},
		"pause":             {usage: "pause -repository here|DIR", run: productionPause("pause")},
		"resume":            {usage: "resume -repository here|DIR", run: productionPause("resume")},
		"run":               {usage: "run -repository here|DIR", run: productionRun},
	},
	runtimeNoun: {
		"deploy-hold":      {usage: "deploy-hold hold|release -repository here|DIR", run: runtimeDeployHold},
		"roll-out-landing": {usage: "roll-out-landing [-deploy LEDGER] [-daemon ADDRESS]", run: runtimeRollOutLanding},
		"persistent-wifi":  {usage: "persistent-wifi on|off", run: runtimePersistentWifi},
		"health":           {usage: "health", run: runtimeHealth},
		"prune-storage":    {usage: "prune-storage [-preview]", run: runtimePruneStorage},
		"reap-worktrees":   {usage: "reap-worktrees [-preview] [-force]", run: runtimeReapWorktrees},
	},
}

// runNoun runs one noun's subcommand and answers the process's exit status.
func runNoun(ctx context.Context, noun string, args []string, deps cliDeps, out, errOut io.Writer) int {
	commands := cliNouns[noun]
	if len(args) == 0 || commands[args[0]].run == nil {
		fmt.Fprintf(errOut, "usage: agent-repld %s <command>\n", noun)
		names := make([]string, 0, len(commands))
		for name := range commands {
			names = append(names, name)
		}
		sort.Strings(names)
		for _, name := range names {
			fmt.Fprintf(errOut, "  agent-repld %s %s\n", noun, commands[name].usage)
		}
		return exitFailure
	}
	command := commands[args[0]]
	c := &cliCall{ctx: ctx, deps: deps, out: out, errOut: errOut, name: noun + " " + args[0], usage: command.usage}
	return command.run(c, args[1:])
}

// cliCall is one command's run.
type cliCall struct {
	ctx    context.Context
	deps   cliDeps
	out    io.Writer
	errOut io.Writer
	name   string
	usage  string

	client agentreplv1connect.AgentReplClient
	roster *frontendv1.WorkspaceRoster
	// dryRun is the command's -dry-run flag, set by flags.
	dryRun *bool
	// planOnly says the command's dry run sends its one request because the
	// request itself changes nothing: `test run -dry-run` sends a plan-only
	// run (testrun.v1.TestRunRequest.plan_only), so no dry-run interceptor
	// stops it.
	planOnly bool
}

// flags is the command's flag set, carrying the shared -state-dir and
// -dry-run.
func (c *cliCall) flags() (*flag.FlagSet, *string) {
	fs := flag.NewFlagSet(c.name, flag.ContinueOnError)
	fs.SetOutput(c.errOut)
	fs.Usage = func() {
		fmt.Fprintf(c.errOut, "usage: agent-repld %s %s [-dry-run]\n", strings.Fields(c.name)[0], c.usage)
	}
	c.dryRun = fs.Bool("dry-run", false, "print every request that would change something instead of sending it")
	return fs, fs.String("state-dir", "", "state root, overriding $AGENT_REPL_STATE_DIR")
}

// parse parses ARGS, interleaving positionals and flags: every flag is read
// wherever it stands, and the positionals answered in order.
func (c *cliCall) parse(fs *flag.FlagSet, args []string) ([]string, bool) {
	var positionals []string
	for {
		if err := fs.Parse(args); err != nil {
			return nil, false
		}
		if fs.NArg() == 0 {
			return positionals, true
		}
		positionals = append(positionals, fs.Arg(0))
		args = fs.Args()[1:]
	}
}

// dial connects to the serving daemon.
func (c *cliCall) dial(stateDir string) bool {
	address, err := c.deps.address(stateDir)
	if err != nil {
		return c.failed("%v", err)
	}
	c.dialAddress(address)
	return true
}

// dialAddress makes the command's client for the daemon at ADDRESS.
func (c *cliCall) dialAddress(address string) {
	var options []connect.ClientOption
	if c.dryRun != nil && *c.dryRun && !c.planOnly {
		options = append(options, connect.WithInterceptors(dryRunInterceptor(c.out)))
	}
	c.client = c.deps.client(address, options...)
}

// noted tells the caller what the command did on its behalf that the answer
// alone would not show.
func (c *cliCall) noted(format string, a ...any) {
	fmt.Fprintf(c.errOut, "agent-repld %s: %s\n", c.name, fmt.Sprintf(format, a...))
}

// failed reports a failure of the command itself, and answers false.
func (c *cliCall) failed(format string, a ...any) bool {
	fmt.Fprintf(c.errOut, "agent-repld %s: %s\n", c.name, fmt.Sprintf(format, a...))
	return false
}

// usageFailed reports a malformed command and answers its exit.
func (c *cliCall) usageFailed(format string, a ...any) int {
	c.failed(format, a...)
	fmt.Fprintf(c.errOut, "usage: agent-repld %s %s\n", strings.Fields(c.name)[0], c.usage)
	return exitFailure
}

// readRoster reads the roster once per command.
func (c *cliCall) readRoster() (*frontendv1.WorkspaceRoster, bool) {
	if c.roster != nil {
		return c.roster, true
	}
	roster, err := c.deps.roster(c.ctx, c.client)
	if err != nil {
		return nil, c.failed("read the daemon's roster: %v", err)
	}
	c.roster = roster
	return roster, true
}

// calling answers the calling workspace's ref: the workspace whose own
// worktree holds the working directory, else the one the session names.
func (c *cliCall) calling() (*workspacev1.WorkspaceRef, bool) {
	ref, cwd, ok := c.callingRef(false)
	if ok && ref == nil {
		return nil, c.failed("%s is inside no workspace the daemon serves; run this from a workspace, or pass -as-user when the user asks", cwd)
	}
	return ref, ok
}

// callerIfAny answers the calling workspace's ref as calling does, and nil
// when the caller is no workspace's: a read that marks the caller's own
// record (FindWorkspacesRequest.caller) answers for a caller outside every
// worktree too, and for one in a nested worktree whose session names none.
func (c *cliCall) callerIfAny() (*workspacev1.WorkspaceRef, bool) {
	ref, _, ok := c.callingRef(true)
	return ref, ok
}

// callingRef answers the calling workspace's ref, nil when the caller is no
// workspace's, with the working directory. The registry answers (locate), so
// an unrostered workspace's own worktree is its caller's.
//
// THE CALLER IS THE WORKSPACE WHOSE OWN WORKTREE IT RUNS IN, never one whose
// directory merely contains it: a subagent in a separate git worktree nested
// under the main checkout (an Agent-tool worktree) once paused the merge
// queue as the main checkout's workspace (2026-11-13). Such a caller is the
// workspace its session names (AGENT_REPL_WORKSPACE_DIR, which the daemon
// stamps on every shim), noted so the attribution is never silent; with no
// session it is refused, naming the worktree, unless NESTEDISNONE answers it
// as no workspace's.
func (c *cliCall) callingRef(nestedIsNone bool) (*workspacev1.WorkspaceRef, string, bool) {
	cwd, err := c.deps.getwd()
	if err != nil {
		return nil, "", c.failed("read the working directory: %v", err)
	}
	worktree, err := worktreeRoot(canonicalDir(cwd), c.deps.isWorktreeRoot)
	if err != nil {
		return nil, cwd, c.failed("%v", err)
	}
	if worktree != "" {
		ref, ok := c.locateOne(&agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: worktree}}}, "are at "+worktree)
		if !ok || ref != nil {
			return ref, cwd, ok
		}
	}
	if sessionDir := c.deps.getenv(shimclient.EnvWorkspaceDir); sessionDir != "" {
		sessionDir = canonicalDir(sessionDir)
		ref, ok := c.locateOne(&agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: sessionDir}}}, "are at "+sessionDir)
		switch {
		case !ok:
			return nil, cwd, false
		case ref == nil:
			return nil, cwd, c.failed("%v", &unservedSessionError{dir: sessionDir})
		}
		c.noted("%s is in no workspace's own worktree, so here is this session's workspace at %s (from %s)", cwd, ref.GetDir(), shimclient.EnvWorkspaceDir)
		return ref, cwd, true
	}
	if worktree == "" {
		return nil, cwd, true
	}
	enclosing, ok := c.locateOne(&agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Containing{
		Containing: &agentreplv1.LocateWorkspaceContaining{Dir: worktree}}}, "contain "+worktree)
	switch {
	case !ok:
		return nil, cwd, false
	case enclosing == nil || nestedIsNone:
		return nil, cwd, true
	}
	return nil, cwd, c.failed("%v", &nestedWorktreeError{worktree: worktree, enclosing: enclosing})
}

// locateOne answers the one workspace REQ locates, nil when none is, and
// refuses more than one, saying how many workspaces MATCHED ("are at DIR"):
// every resolution of one workspace refuses an ambiguous answer the same way.
func (c *cliCall) locateOne(req *agentreplv1.LocateWorkspaceRequest, matched string) (*workspacev1.WorkspaceRef, bool) {
	refs, ok := c.locate(req)
	if !ok {
		return nil, false
	}
	switch len(refs) {
	case 0:
		return nil, true
	case 1:
		return refs[0], true
	}
	return nil, c.failed("%d workspaces %s", len(refs), matched)
}

// named answers the workspace NAME names: `here`, a directory, or a name,
// which must name exactly one workspace or space. The registry answers
// (locate), so an unrostered workspace is named by its directory or its name.
// A name may be a space's, which names the space's lead: a repository's of
// any repository, and the merge queue's, the one-shots' and a subsection's of
// the calling workspace's repository, which the daemon reads off the caller
// (namedWithin).
func (c *cliCall) named(name string) (*workspacev1.WorkspaceRef, bool) {
	if name == here || strings.Contains(name, "/") {
		return c.namedWithin(name, nil)
	}
	caller, ok := c.callerIfAny()
	if !ok {
		return nil, false
	}
	if caller == nil {
		return c.namedWithin(name, nil)
	}
	return c.namedWithin(name, &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_RepositoryOf{RepositoryOf: caller}})
}

// namedWithin is named, its space names those of the repository SCOPE's
// within names (nil: none but repositories' names): the repository a command
// files a workspace into a space of, since a space holds only workspaces of
// its own.
func (c *cliCall) namedWithin(name string, scope *agentreplv1.LocateWorkspaceNamed) (*workspacev1.WorkspaceRef, bool) {
	if name == here {
		return c.calling()
	}
	if strings.Contains(name, "/") {
		dir := canonicalDir(name)
		ref, ok := c.locateOne(&agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_At{At: &agentreplv1.LocateWorkspaceAt{Dir: dir}}}, "are at "+dir)
		if ok && ref == nil {
			return nil, c.failed("the daemon holds no workspace at %s", dir)
		}
		return ref, ok
	}
	named := &agentreplv1.LocateWorkspaceNamed{Name: name}
	if scope != nil {
		named.Within = scope.Within
	}
	ref, ok := c.locateOne(&agentreplv1.LocateWorkspaceRequest{By: &agentreplv1.LocateWorkspaceRequest_Named{Named: named}},
		fmt.Sprintf("or spaces are named %q; name one by its directory", name))
	if ok && ref == nil {
		return nil, c.failed("the daemon holds no workspace or space named %q", name)
	}
	return ref, ok
}

// locate asks the daemon which workspaces REQ names, failing the call when
// the daemon cannot answer.
func (c *cliCall) locate(req *agentreplv1.LocateWorkspaceRequest) ([]*workspacev1.WorkspaceRef, bool) {
	refs, err := c.deps.locate(c.ctx, c.client, req)
	if err != nil {
		return nil, c.failed("locate the workspace: %v", err)
	}
	return refs, true
}

// requester answers who asks: the user when ASUSER, else the calling
// workspace.
func (c *cliCall) requester(asUser bool) (*agentreplv1.WorkspaceRequester, bool) {
	if asUser {
		return &agentreplv1.WorkspaceRequester{Asker: &agentreplv1.WorkspaceRequester_User{User: &agentreplv1.WorkspaceRequesterUser{}}}, true
	}
	asker, ok := c.callingRequester()
	if !ok {
		return nil, false
	}
	return &agentreplv1.WorkspaceRequester{Asker: &agentreplv1.WorkspaceRequester_Workspace{Workspace: asker}}, true
}

// callingRequester answers the calling workspace as the workspace that asks.
func (c *cliCall) callingRequester() (*agentreplv1.WorkspaceRequesterWorkspace, bool) {
	ref, ok := c.calling()
	if !ok {
		return nil, false
	}
	return &agentreplv1.WorkspaceRequesterWorkspace{Workspace: ref}, true
}

// repository answers the repository NAME names: `here` (the calling
// workspace's, off its status) or a main-checkout directory.
func (c *cliCall) repository(name string) (*workspacev1.RepositoryRef, bool) {
	if name != here {
		return &workspacev1.RepositoryRef{Dir: canonicalDir(name)}, true
	}
	ref, ok := c.calling()
	if !ok {
		return nil, false
	}
	return c.repositoryOf(ref)
}

// repositoryOf answers the repository workspace REF sits in, off its status.
func (c *cliCall) repositoryOf(ref *workspacev1.WorkspaceRef) (*workspacev1.RepositoryRef, bool) {
	resp, err := c.client.GetWorkspaceStatus(c.ctx, connect.NewRequest(&agentreplv1.GetWorkspaceStatusRequest{Workspace: ref}))
	if err != nil {
		return nil, c.failed("read the status of workspace %s: %v", ref.GetId(), err)
	}
	repository := resp.Msg.GetSuccess().GetStatus().GetRepository()
	if repository.GetId() == "" {
		return nil, c.failed("the daemon names no repository for workspace %s: %v", ref.GetId(), resp.Msg.GetResult())
	}
	return repository, true
}

// arrangedRepositoryOf answers the sidebar arrangement of the repository
// workspace REF sits in: its unsectioned families and its subsections, each
// with the families in it, in drawn order.
func (c *cliCall) arrangedRepositoryOf(ref *workspacev1.WorkspaceRef) (*agentreplv1.ArrangedRepository, bool) {
	repository, ok := c.repositoryOf(ref)
	if !ok {
		return nil, false
	}
	resp, err := c.client.GetSidebarArrangement(c.ctx, connect.NewRequest(&agentreplv1.GetSidebarArrangementRequest{}))
	if err != nil {
		return nil, c.failed("read the sidebar arrangement: %v", err)
	}
	for _, arranged := range resp.Msg.GetRepositories() {
		if arranged.GetRepository().GetId() == repository.GetId() {
			return arranged, true
		}
	}
	return nil, c.failed("the sidebar arrangement holds no repository %s (%s)", repository.GetId(), repository.GetDir())
}

// answerDescribed prints an rpc's answer and answers the command's exit. Its
// refusal line on stderr is WHY's sentence for the refused answer, so the
// reason reaches a caller that reads only stderr. A refusal WHY has no
// sentence for is a bug: it is reported as one, and the command still exits
// refused. It is the only way a verb answers: every call site names the
// describer of its rpc's error, so no refusal is ever said without its reason.
func answerDescribed[Res any](c *cliCall, resp *connect.Response[Res], err error, why func(*Res) (string, error)) int {
	return answerShown(c, resp, err, why, c.print)
}

// answerShown is answerDescribed with SHOW printing a successful answer,
// where answerDescribed shows protojson: a verb whose answer is text for a
// person to read prints that text. A refused answer is printed as protojson
// whatever SHOW is, so a refusal always reads the same.
func answerShown[Res any](c *cliCall, resp *connect.Response[Res], err error, why func(*Res) (string, error), show func(proto.Message) bool) int {
	if errors.Is(err, errDryRun) {
		return exitSuccess
	}
	if err != nil {
		c.failed("the daemon failed the call: %v", err)
		return exitFailure
	}
	msg, ok := any(resp.Msg).(proto.Message)
	if !ok {
		c.failed("the answer is a %T, no message", resp.Msg)
		return exitFailure
	}
	if !refusedAnswer(msg) {
		if !show(msg) {
			return exitFailure
		}
		return exitSuccess
	}
	if !c.print(msg) {
		return exitFailure
	}
	line, err := why(resp.Msg)
	if err != nil {
		c.failed("%v", err)
		return exitRefused
	}
	c.failed("%s", line)
	return exitRefused
}

// print prints MSG as multiline protojson, every command's output.
func (c *cliCall) print(msg proto.Message) bool {
	text, err := protojson.MarshalOptions{Multiline: true}.Marshal(msg)
	if err != nil {
		return c.failed("render the answer: %v", err)
	}
	fmt.Fprintln(c.out, string(text))
	return true
}

// refusedAnswer reports whether MSG set its `error` arm.
func refusedAnswer(msg proto.Message) bool {
	m := msg.ProtoReflect()
	field := m.Descriptor().Fields().ByName(protoreflect.Name("error"))
	return field != nil && m.Has(field)
}

// optionalSaid is TEXT as a prompt, nil when it is empty.
func optionalSaid(text string) *conversationv1.UserSaid {
	if text == "" {
		return nil
	}
	return feed.SaidText(text)
}

// hookList is one stage's deploy hooks as its flags name them, in the order
// given: each -<stage>-prompt and -<stage>-script flag appends one hook.
type hookList struct {
	hooks []*repoconfigv1.Hook
}

// promptFlag appends a prompt hook to its list.
type promptFlag struct{ list *hookList }

func (f promptFlag) String() string { return "" }
func (f promptFlag) Set(text string) error {
	if strings.TrimSpace(text) == "" {
		return errors.New("a prompt hook is never blank")
	}
	f.list.hooks = append(f.list.hooks, lifecycleconfig.PromptHook(text))
	return nil
}

// scriptFlag appends a script hook, PATH:SECONDS, to its list.
type scriptFlag struct{ list *hookList }

func (f scriptFlag) String() string { return "" }
func (f scriptFlag) Set(value string) error {
	path, seconds, found := strings.Cut(value, ":")
	if !found || strings.TrimSpace(path) == "" {
		return fmt.Errorf("a script hook is PATH:SECONDS, not %q", value)
	}
	timeout, err := strconv.ParseUint(seconds, 10, 32)
	if err != nil || timeout < 1 {
		return fmt.Errorf("a script hook's timeout is a whole number of seconds, at least 1, not %q", seconds)
	}
	f.list.hooks = append(f.list.hooks, lifecycleconfig.ScriptHook(path, uint32(timeout)))
	return nil
}

// hookFlags registers the four deploy-hook flags on FS and answers the two
// stages' lists they fill.
func hookFlags(fs *flag.FlagSet) (pre, post *hookList) {
	pre, post = &hookList{}, &hookList{}
	fs.Var(promptFlag{pre}, "pre-deploy-prompt", "a prompt hook run before the local merge, in place of the repository's; repeatable")
	fs.Var(scriptFlag{pre}, "pre-deploy-script", "a script hook PATH:SECONDS run before the local merge, in place of the repository's; repeatable")
	fs.Var(promptFlag{post}, "post-deploy-prompt", "a prompt hook run after the deploy stage, in place of the repository's; repeatable")
	fs.Var(scriptFlag{post}, "post-deploy-script", "a script hook PATH:SECONDS run after the deploy stage, in place of the repository's; repeatable")
	return pre, post
}

// deployHooks are the hooks a create names, nil when it
// names none.
func deployHooks(pre, post *hookList) *agentreplv1.CreateWorkspaceDeployHooks {
	if len(pre.hooks) == 0 && len(post.hooks) == 0 {
		return nil
	}
	return &agentreplv1.CreateWorkspaceDeployHooks{PreDeploy: pre.hooks, PostDeploy: post.hooks}
}

// placementWord is a -placement value read as its word: exactly one of its
// fields is set.
type placementWord struct {
	// front and back are the bare words.
	front, back bool
	// behind is the merge named by behind=MERGE, as the queue lists it.
	behind string
	// index is the waiting place named by index=N, counted from 0.
	index *uint32
}

// readPlacement reads a -placement value: back, front or behind=MERGE, and,
// WITHINDEX, index=N. It is the one reading of the flag every verb that takes
// it shares, so the words and their errors never drift between verbs.
func readPlacement(text string, withIndex bool) (placementWord, error) {
	if merge, behind := strings.CutPrefix(text, "behind="); behind {
		if strings.TrimSpace(merge) == "" {
			return placementWord{}, fmt.Errorf("-placement behind= names no merge")
		}
		return placementWord{behind: merge}, nil
	}
	if n, indexed := strings.CutPrefix(text, "index="); indexed && withIndex {
		index, err := strconv.ParseUint(n, 10, 32)
		if err != nil {
			return placementWord{}, fmt.Errorf("-placement index= takes a waiting place counted from 0, not %q", n)
		}
		at := uint32(index)
		return placementWord{index: &at}, nil
	}
	switch text {
	case "back":
		return placementWord{back: true}, nil
	case "front":
		return placementWord{front: true}, nil
	}
	if withIndex {
		return placementWord{}, fmt.Errorf("-placement is front, back, behind=MERGE or index=N, not %q", text)
	}
	return placementWord{}, fmt.Errorf("-placement is back, front or behind=MERGE, not %q", text)
}

// placement reads a -placement flag: back, front, or behind=MERGE (directly
// behind the merge the queue lists under that name). Nothing is defaulted.
func placement(text string) (*agentreplv1.MergeQueuePlacement, error) {
	word, err := readPlacement(text, false)
	switch {
	case err != nil:
		return nil, err
	case word.behind != "":
		return &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Behind{Behind: &agentreplv1.MergeQueuePlacementBehind{Merge: word.behind}}}, nil
	case word.back:
		return &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Back{Back: &agentreplv1.MergeQueuePlacementBack{}}}, nil
	}
	return &agentreplv1.MergeQueuePlacement{Place: &agentreplv1.MergeQueuePlacement_Front{Front: &agentreplv1.MergeQueuePlacementFront{}}}, nil
}

// versionIncrement reads -version-part and -changelog-line, nil when neither
// is given.
func versionIncrement(part, line string) (*agentreplv1.MergeWorkspaceVersionIncrement, error) {
	if part == "" && line == "" {
		return nil, nil
	}
	out := &agentreplv1.MergeWorkspaceVersionIncrement{ChangelogLine: line}
	switch part {
	case "minor":
		out.Increment = &agentreplv1.MergeWorkspaceVersionIncrement_Minor{Minor: &agentreplv1.MergeWorkspaceVersionIncrementMinor{}}
	case "patch":
		out.Increment = &agentreplv1.MergeWorkspaceVersionIncrement_Patch{Patch: &agentreplv1.MergeWorkspaceVersionIncrementPatch{}}
	default:
		return nil, fmt.Errorf("-version-part is minor or patch, not %q", part)
	}
	return out, nil
}

// ---- workspace -----------------------------------------------------------------

func workspaceCreate(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or the repository's main checkout")
	relationship := fs.String("relationship", "", "child of -parent, or peer")
	parent := fs.String("parent", "", "a child's space (a repository, a subsection, the one-shots, by its name), or the workspace that owns and coordinates it")
	landsInto := fs.String("lands-into", "", "main, or the workspace whose branch the work is cut from and lands into; unset is the relationship's default")
	originMaster := fs.Bool("origin-master", false, "cut a workspace landing on main from origin's primary branch, fetched now")
	sourceBranch := fs.String("source-branch", "", "an existing branch the workspace is cut from, in place of its landing target's tip: a snapshot of its tip now")
	contextOrigin := fs.String("context", "", "fresh, fork of -fork, subagent of -subagent, or transcript of -transcript")
	fork := fs.String("fork", "", "the workspace whose conversation is forked")
	subagent := fs.String("subagent", "", "the subagent whose own conversation is forked")
	transcript := fs.String("transcript", "", "the vendor transcript file whose conversation is forked; relative to the working directory")
	oneShot := fs.Bool("one-shot", false, "a one-shot, which lands itself when done")
	closeAfter := fs.String("close-after", "", "a one-shot's other workspace, closed once the one-shot lands")
	cleanupSource := fs.Bool("cleanup-source-worktree", false, "remove the -source-branch's worktree once the one-shot lands")
	compactRequester := fs.Bool("compact-requester-after", false, "compact the calling workspace once the one-shot lands")
	profileGate := fs.Bool("profile-gate", false, "profile the one-shot's merge test gate: every unit and the production processes its tests start write CPU profiles beside the gate's run log")
	finish := fs.String("finish", "", "front or back: where the one-shot's finish joins the merge queue, fixed now; unset lets its finish name its own")
	prompt := fs.String("prompt", "", "the first prompt")
	name := fs.String("name", "", "the workspace's name; unset derives it from the prompt")
	model := fs.String("model", "", "the session's model; unset is the daemon's")
	priority := fs.String("priority", "", "p05, p1, p2 or p3; unset is unprioritized")
	pre, post := hookFlags(fs)
	slackThread := fs.String("slack-thread", "", "the link of the Slack message the workspace acts on; its hooks read it as AGENT_REPL_SLACK_THREAD and {{slack_thread}}")
	slackSubscribe := fs.String("slack-subscribe", "", "subscribe the workspace to its -slack-thread at creation, in this mode: "+slackModes)
	originator := fs.String("originator", originatorUserOrWorkspace, "who creates the workspace: emoji-ack (the Slack emoji-ack system, with -slack-thread) or user-or-workspace")
	backlogged := fs.Bool("backlogged", false, "born backlogged: the workspace is drawn only in the sidebar's backlog until it is shown")
	newSubsection := fs.Bool("new-subsection", false, "make a child's -parent a new subsection of its repository, filing the workspace into it")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 || *repository == "" || *relationship == "" || *contextOrigin == "" {
		return c.usageFailed("-repository, -relationship and -context are required, and nothing is positional")
	}
	if *originMaster && *landsInto != landsIntoMain {
		return c.usageFailed("-origin-master cuts a workspace landing on main, so it goes with -lands-into main")
	}
	stated, known := originatorFlag(*originator)
	if !known {
		return c.usageFailed("-originator is %s or %s, not %q", originatorEmojiAck, originatorUserOrWorkspace, *originator)
	}
	var subscribe *agentreplv1.SlackThreadMode
	if *slackSubscribe != "" {
		if *slackThread == "" {
			return c.usageFailed("-slack-subscribe subscribes the workspace to its -slack-thread, which names none")
		}
		if subscribe, ok = c.modeFlag(*slackSubscribe); !ok {
			return exitFailure
		}
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	req := &agentreplv1.CreateWorkspaceRequest{Originator: stated}
	var good bool
	if req.Repository, good = c.repository(*repository); !good {
		return exitFailure
	}
	if req.Requester, good = c.requester(*asUser); !good {
		return exitFailure
	}
	kind := &agentreplv1.WorkspaceRelationship{}
	switch {
	case *relationship == "peer":
		if *parent != "" || *newSubsection {
			return c.usageFailed("a peer has no -parent")
		}
		kind.Kind = &agentreplv1.WorkspaceRelationship_Peer{Peer: &agentreplv1.WorkspaceRelationshipPeer{}}
	case *relationship == "child" && *parent == "":
		return c.usageFailed("a child names its -parent")
	case *relationship == "child" && *newSubsection:
		// A NEW SUBSECTION IS MADE WITH THE WORKSPACE IN IT: the workspace is
		// a member of its repository's space, filed into the subsection the
		// create makes (agentrepl.v1.CreateWorkspacePlacement).
		kind.Kind = &agentreplv1.WorkspaceRelationship_Peer{Peer: &agentreplv1.WorkspaceRelationshipPeer{}}
		req.Placement = &agentreplv1.CreateWorkspacePlacement{Target: &agentreplv1.CreateWorkspacePlacement_NewSubsection{NewSubsection: &agentreplv1.CreateWorkspaceNewSubsection{Name: *parent}}}
	case *relationship == "child":
		// A SPACE IS NAMED WITHIN THE CREATE'S REPOSITORY, the only one whose
		// spaces the workspace may sit in.
		parentRef, ok := c.namedWithin(*parent, &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_Repository{Repository: req.Repository}})
		if !ok {
			return exitFailure
		}
		kind.Kind = &agentreplv1.WorkspaceRelationship_Child{Child: &agentreplv1.WorkspaceRelationshipChild{Parent: parentRef}}
	default:
		return c.usageFailed("-relationship is child or peer, not %q", *relationship)
	}
	landing, ok := c.landingTarget(*landsInto, *originMaster)
	if !ok {
		return exitFailure
	}
	switch *contextOrigin {
	case "fresh":
		req.ContextOrigin = &agentreplv1.WorkspaceContextOrigin{Origin: &agentreplv1.WorkspaceContextOrigin_Fresh{Fresh: &agentreplv1.WorkspaceContextOriginFresh{}}}
	case "fork":
		forkRef, ok := c.named(*fork)
		if *fork == "" || !ok {
			return c.usageFailed("a fork names the workspace it forks with -fork")
		}
		req.ContextOrigin = &agentreplv1.WorkspaceContextOrigin{Origin: &agentreplv1.WorkspaceContextOrigin_Fork{Fork: &agentreplv1.WorkspaceContextOriginFork{Workspace: forkRef}}}
	case "subagent":
		if *subagent == "" {
			return c.usageFailed("a subagent fork names the subagent it forks with -subagent")
		}
		req.ContextOrigin = &agentreplv1.WorkspaceContextOrigin{Origin: &agentreplv1.WorkspaceContextOrigin_Subagent{Subagent: &agentreplv1.WorkspaceContextOriginSubagent{AgentId: *subagent}}}
	case "transcript":
		if *transcript == "" {
			return c.usageFailed("a transcript fork names the transcript it forks with -transcript")
		}
		path, ok := c.pathFromHere(*transcript)
		if !ok {
			return exitFailure
		}
		req.ContextOrigin = &agentreplv1.WorkspaceContextOrigin{Origin: &agentreplv1.WorkspaceContextOrigin_Transcript{Transcript: &agentreplv1.WorkspaceContextOriginTranscript{Path: path}}}
	default:
		return c.usageFailed("-context is fresh, fork, subagent or transcript, not %q", *contextOrigin)
	}
	if *finish != "" && !*oneShot {
		return c.usageFailed("-finish fixes a one-shot's finish; name -one-shot")
	}
	if !*oneShot && (*closeAfter != "" || *cleanupSource || *compactRequester || *profileGate) {
		return c.usageFailed("-close-after, -cleanup-source-worktree, -compact-requester-after and -profile-gate act on a one-shot's landing; name -one-shot")
	}
	if *cleanupSource && *sourceBranch == "" {
		return c.usageFailed("-cleanup-source-worktree removes the -source-branch's worktree, which names none")
	}
	var source *agentreplv1.WorkspaceSourceBranch
	if *sourceBranch != "" {
		source = &agentreplv1.WorkspaceSourceBranch{Branch: *sourceBranch}
	}
	if *oneShot {
		if *prompt == "" {
			return c.usageFailed("a one-shot names its -prompt")
		}
		form := &agentreplv1.CreateWorkspaceOneShot{Prompt: feed.SaidText(*prompt), Relationship: kind, LandingTarget: landing,
			SourceBranch: source, CleanupSourceWorktree: *cleanupSource, CompactRequesterAfter: *compactRequester,
			DeployHooks: deployHooks(pre, post), ProfileGate: *profileGate}
		if *name != "" {
			form.Name = name
		}
		if *closeAfter != "" {
			ref, ok := c.named(*closeAfter)
			if !ok {
				return exitFailure
			}
			form.CloseAfter = &agentreplv1.CreateWorkspaceCloseAfter{Workspace: ref}
		}
		if *finish != "" {
			if *finish != "front" && *finish != "back" {
				return c.usageFailed("-finish is front or back, not %q", *finish)
			}
			where, err := placement(*finish)
			if err != nil {
				return c.usageFailed("%v", err)
			}
			form.FinishPlacement = where
		}
		req.Form = &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: form}
	} else {
		standard := &agentreplv1.CreateWorkspaceStandard{InitialPrompt: optionalSaid(*prompt), Relationship: kind, LandingTarget: landing, DeployHooks: deployHooks(pre, post), SourceBranch: source}
		if *name != "" {
			standard.Name = name
		}
		req.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: standard}
	}
	if *model != "" {
		req.Model = model
	}
	if *priority != "" {
		level, err := priorityOf(*priority)
		if err != nil || level == nil {
			return c.usageFailed("-priority is p05, p1, p2 or p3, not %q", *priority)
		}
		req.Priority = level
	}
	if *slackThread != "" {
		req.SlackOrigin = &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: *slackThread}
	}
	if subscribe != nil {
		req.SlackOrigin.Subscribe = subscribe
	}
	if *backlogged {
		req.Backlogged = backlogged
	}
	resp, err := c.client.CreateWorkspace(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.CreateWorkspaceResponse) (string, error) {
		return describeCreateRefusal(msg.GetError())
	})
}

// landsIntoMain is -lands-into's spelling of the primary branch.
const landsIntoMain = "main"

// landingTarget reads -lands-into: nil when unset (the relationship's
// default), the primary branch for `main` (cut from origin when FROMORIGIN),
// and otherwise the named workspace. A name that resolves to nothing has
// already been reported.
func (c *cliCall) landingTarget(text string, fromOrigin bool) (*agentreplv1.WorkspaceLandingTarget, bool) {
	switch text {
	case "":
		return nil, true
	case landsIntoMain:
		primary := &agentreplv1.WorkspaceLandingTargetPrimary{}
		if fromOrigin {
			primary.FromOrigin = &agentreplv1.WorkspaceLandingTargetPrimaryFromOrigin{}
		}
		return &agentreplv1.WorkspaceLandingTarget{Target: &agentreplv1.WorkspaceLandingTarget_Primary{Primary: primary}}, true
	}
	into, ok := c.named(text)
	if !ok {
		return nil, false
	}
	return &agentreplv1.WorkspaceLandingTarget{Target: &agentreplv1.WorkspaceLandingTarget_Workspace{Workspace: &agentreplv1.WorkspaceLandingTargetWorkspace{Workspace: into}}}, true
}

// workspaceArg parses a command of one workspace and answers it.
func (c *cliCall) workspaceArg(fs *flag.FlagSet, stateDir *string, args []string) (*workspacev1.WorkspaceRef, []string, bool) {
	_, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	return ref, rest, ok
}

// namedWorkspaceArg is workspaceArg also answering the workspace as the
// caller named it, for a command that speaks of it in the caller's words.
func (c *cliCall) namedWorkspaceArg(fs *flag.FlagSet, stateDir *string, args []string) (string, *workspacev1.WorkspaceRef, []string, bool) {
	positionals, ok := c.targetArgs(fs, stateDir, args, "workspace")
	if !ok {
		return "", nil, nil, false
	}
	ref, ok := c.named(positionals[0])
	return positionals[0], ref, positionals[1:], ok
}

// targetArgs parses ARGS for a command whose first positional names its
// target (WHAT, for the usage failure) and dials the daemon, answering the
// positionals, the target first.
func (c *cliCall) targetArgs(fs *flag.FlagSet, stateDir *string, args []string, what string) ([]string, bool) {
	positionals, ok := c.parse(fs, args)
	if !ok {
		return nil, false
	}
	if len(positionals) == 0 {
		c.usageFailed("the command names its %s", what)
		return nil, false
	}
	if !c.dial(*stateDir) {
		return nil, false
	}
	return positionals, true
}

func workspacePrompt(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	asUser := fs.Bool("as-user", false, "the user explicitly asked for this send: lifts the fan-out cap")
	slackForward := fs.String("slack-forward", "", "a Slack message link handed to the target with the prompt (the emoji-ack intake's forward)")
	name, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 1 || strings.TrimSpace(rest[0]) == "" {
		return c.usageFailed("the command names the prompt's text, once")
	}
	// THE SENDER IS THE CALLING WORKSPACE: the recipient's feed heads the
	// prompt with it.
	sender, ok := c.calling()
	if !ok {
		return exitFailure
	}
	key, err := c.deps.mintKey("agent-prompt")
	if err != nil {
		c.failed("%v", err)
		return exitFailure
	}
	req := &agentreplv1.SubmitPromptRequest{Workspace: ref, Said: feed.SaidText(rest[0]),
		IdempotencyKey: key, Origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, SentBy: sender, AsUser: *asUser}
	if *slackForward != "" {
		req.SlackForward = &agentreplv1.SubmitPromptSlackForward{ThreadUrl: *slackForward}
	}
	resp, err := c.client.SubmitPrompt(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubmitPromptResponse) (string, error) {
		return describePromptRefusal(name, msg.GetError())
	})
}

func workspaceSet(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	backlogged := fs.Bool("backlogged", false, "move the workspace into the sidebar's backlog")
	shown := fs.Bool("shown", false, "move the workspace out of the sidebar's backlog")
	priority := fs.String("priority", "", "p05, p1, p2, p3, or none")
	parent := fs.String("parent", "", "file the workspace into this space (a repository, a subsection, the one-shots, by its name), or make it this workspace's child")
	newSubsection := fs.Bool("new-subsection", false, "make -parent a new subsection of the workspace's repository, filing the workspace into it")
	landsInto := fs.String("lands-into", "", "main, or the workspace its merge lands into; unset keeps where it lands")
	oneShot := fs.Bool("one-shot", false, "mark the workspace a one-shot")
	notOneShot := fs.Bool("not-one-shot", false, "unmark the workspace a one-shot")
	await := fs.String("await", "", "mark the workspace awaiting this workspace")
	notAwaiting := fs.Bool("not-awaiting", false, "clear what the workspace awaits")
	name := fs.String("name", "", "rename the workspace: its name only, never its branch or directory")
	remoteControl := fs.String("remote-control", "", "on or off: whether the workspace's session is reachable from claude.ai")
	treeWrap := fs.String("tree-wrap", "", "auto, or a column count: the width the workspace's numbered response trees wrap to, such as 40 for a phone")
	queueBypass := fs.String("queue-bypass", "", "on or off: whether the workspace holds its repository's queue bypass mode")
	bypassContext := fs.String("context", "", "with -queue-bypass on: full, compacted, existing or existing-plus-compacted, how the bypass session gets its context")
	permissionMode := fs.String("permission-mode", "", "the permission mode the session switches to, one the topbar's picker serves")
	effort := fs.String("effort", "", "the reasoning effort: "+strings.Join(effortWords, ", "))
	account := fs.String("account", "", "the login root the session spends as, one the topbar's account cell serves")
	defaultModel := fs.String("default-model", "", "the model every new session on the workspace's login starts under, a name from the catalog")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 || (*backlogged && *shown) || (*oneShot && *notOneShot) || (*await != "" && *notAwaiting) {
		return c.usageFailed("each setting is set one way, and nothing else is positional")
	}
	if *newSubsection && *parent == "" {
		return c.usageFailed("-new-subsection makes -parent a new subsection, and names it")
	}
	var calls []func() int
	switch {
	case *backlogged:
		calls = append(calls, func() int {
			resp, err := c.client.SetWorkspaceBacklogged(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceBackloggedRequest{Workspace: ref,
				Visibility: &agentreplv1.SetWorkspaceBackloggedRequest_Hide{Hide: &agentreplv1.SetWorkspaceBackloggedHide{}}}))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceBackloggedResponse) (string, error) {
				return describeBackloggedRefusal(named, msg.GetError())
			})
		})
	case *shown:
		calls = append(calls, func() int {
			resp, err := c.client.SetWorkspaceBacklogged(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceBackloggedRequest{Workspace: ref,
				Visibility: &agentreplv1.SetWorkspaceBackloggedRequest_Show{Show: &agentreplv1.SetWorkspaceBackloggedShow{}}}))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceBackloggedResponse) (string, error) {
				return describeBackloggedRefusal(named, msg.GetError())
			})
		})
	}
	if *priority != "" {
		level, err := priorityOf(*priority)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.SetWorkspacePriority(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspacePriorityRequest{Workspace: ref, Priority: level}))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspacePriorityResponse) (string, error) {
				return describePriorityRefusal(named, msg.GetError())
			})
		})
	}
	if *parent != "" || *landsInto != "" {
		// WHO ASKED decides whether the new parent follows the workspace: an
		// agent naming itself adopts it (agentrepl.v1.SetWorkspaceParentRequest.requester).
		requester, ok := c.requester(*asUser)
		if !ok {
			return exitFailure
		}
		retarget := &agentreplv1.SetWorkspaceParentRequest{Workspace: ref, Requester: requester,
			Parent: &agentreplv1.SetWorkspaceParentRequest_Unchanged{Unchanged: &agentreplv1.SetWorkspaceParentUnchanged{}}}
		switch {
		case *newSubsection:
			retarget.Parent = &agentreplv1.SetWorkspaceParentRequest_IntoNewSubsection{IntoNewSubsection: &agentreplv1.SetWorkspaceParentNewSubsection{Name: *parent}}
		case *parent != "":
			// A SPACE IS NAMED WITHIN THE WORKSPACE'S OWN REPOSITORY, the only
			// one whose spaces it may sit in.
			owner, ok := c.namedWithin(*parent, &agentreplv1.LocateWorkspaceNamed{Within: &agentreplv1.LocateWorkspaceNamed_RepositoryOf{RepositoryOf: ref}})
			if !ok {
				return exitFailure
			}
			retarget.Parent = &agentreplv1.SetWorkspaceParentRequest_ChildOf{ChildOf: &agentreplv1.SetWorkspaceParentChild{Parent: owner}}
		}
		if retarget.LandingTarget, ok = c.landingTarget(*landsInto, false); !ok {
			return exitFailure
		}
		calls = append(calls, func() int {
			resp, err := c.client.SetWorkspaceParent(c.ctx, connect.NewRequest(retarget))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceParentResponse) (string, error) {
				return describeRetargetRefusal(named, msg.GetError())
			})
		})
	}
	if *name != "" {
		calls = append(calls, func() int {
			resp, err := c.client.SetWorkspaceName(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceNameRequest{Workspace: ref, Name: *name}))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceNameResponse) (string, error) {
				return describeNameRefusal(named, msg.GetError())
			})
		})
	}
	if *remoteControl != "" {
		req, err := remoteControlRequest(ref, *remoteControl)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.UpdateRemoteControlMode(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.UpdateRemoteControlModeResponse) (string, error) {
				return describeRemoteControlRefusal(named, msg.GetError())
			})
		})
	}
	if *treeWrap != "" {
		req, err := treeWrapRequest(ref, *treeWrap)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.UpdateTreeWrapColumns(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.UpdateTreeWrapColumnsResponse) (string, error) {
				return describeTreeWrapRefusal(named, msg.GetError())
			})
		})
	}
	if *permissionMode != "" {
		req, err := permissionModeRequest(ref, *permissionMode)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.SetPermissionMode(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetPermissionModeResponse) (string, error) {
				return describePermissionModeRefusal(named, *permissionMode, msg.GetError())
			})
		})
	}
	if *effort != "" {
		req, err := effortRequest(ref, *effort)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.SetEffort(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetEffortResponse) (string, error) {
				return describeEffortRefusal(named, *effort, msg.GetError())
			})
		})
	}
	if *account != "" {
		req, err := accountRequest(ref, *account)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.SelectAccount(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SelectAccountResponse) (string, error) {
				return describeSelectAccountRefusal(named, *account, msg.GetError())
			})
		})
	}
	if *defaultModel != "" {
		req, err := defaultModelRequest(ref, *defaultModel)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.SetDefaultModel(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.SetDefaultModelResponse) (string, error) {
				return describeDefaultModelRefusal(named, *defaultModel, msg.GetError())
			})
		})
	}
	if *queueBypass != "" || *bypassContext != "" {
		req, err := queueBypassRequest(ref, *queueBypass, *bypassContext)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		calls = append(calls, func() int {
			resp, err := c.client.UpdateQueueBypassMode(c.ctx, connect.NewRequest(req))
			return answerDescribed(c, resp, err, func(msg *agentreplv1.UpdateQueueBypassModeResponse) (string, error) {
				return describeQueueBypassRefusal(named, msg.GetError())
			})
		})
	}
	if *oneShot || *notOneShot || *await != "" || *notAwaiting {
		requester, ok := c.requester(*asUser)
		if !ok {
			return exitFailure
		}
		if *oneShot || *notOneShot {
			calls = append(calls, func() int {
				resp, err := c.client.SetWorkspaceOneShot(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceOneShotRequest{Workspace: ref, Requester: requester, OneShot: *oneShot}))
				return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceOneShotResponse) (string, error) {
					return describeOneShotRefusal(named, msg.GetError())
				})
			})
		}
		switch {
		case *await != "":
			awaited, ok := c.named(*await)
			if !ok {
				return exitFailure
			}
			calls = append(calls, func() int {
				resp, err := c.client.SetWorkspaceCorrespondence(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceCorrespondenceRequest{Workspace: ref, Requester: requester,
					Mark: &agentreplv1.SetWorkspaceCorrespondenceRequest_Awaiting{Awaiting: &agentreplv1.SetWorkspaceCorrespondenceAwaiting{Awaited: awaited}}}))
				return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceCorrespondenceResponse) (string, error) {
					return describeCorrespondenceRefusal(named, msg.GetError())
				})
			})
		case *notAwaiting:
			calls = append(calls, func() int {
				resp, err := c.client.SetWorkspaceCorrespondence(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceCorrespondenceRequest{Workspace: ref, Requester: requester,
					Mark: &agentreplv1.SetWorkspaceCorrespondenceRequest_Clear{Clear: &agentreplv1.SetWorkspaceCorrespondenceClear{}}}))
				return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceCorrespondenceResponse) (string, error) {
					return describeCorrespondenceRefusal(named, msg.GetError())
				})
			})
		}
	}
	if len(calls) == 0 {
		return c.usageFailed("the command names at least one setting")
	}
	for _, call := range calls {
		if code := call(); code != exitSuccess {
			return code
		}
	}
	return exitSuccess
}

// The -originator spellings.
const (
	originatorEmojiAck        = "emoji-ack"
	originatorUserOrWorkspace = "user-or-workspace"
)

// originatorFlag reads an -originator spelling into the create's originator,
// false for a spelling that names none.
func originatorFlag(spelled string) (*agentreplv1.WorkspaceOriginator, bool) {
	switch spelled {
	case originatorEmojiAck:
		return &agentreplv1.WorkspaceOriginator{Originator: &agentreplv1.WorkspaceOriginator_EmojiAck{EmojiAck: &agentreplv1.WorkspaceOriginatorEmojiAck{}}}, true
	case originatorUserOrWorkspace:
		return &agentreplv1.WorkspaceOriginator{Originator: &agentreplv1.WorkspaceOriginator_UserOrWorkspace{UserOrWorkspace: &agentreplv1.WorkspaceOriginatorUserOrWorkspace{}}}, true
	}
	return nil, false
}

// workspaceSummary sets the summary of a workspace's task that its topbar
// draws (agentrepl.v1.SetWorkspaceSummary): the long summary, written first,
// and the short summary distilled from it.
func workspaceSummary(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	long := fs.String("long", "", "the long summary: two to four sentences in one paragraph, at most eighty words; the topbar title's hover shows it")
	short := fs.String("short", "", "the short summary, distilled from the long one: one imperative sentence of at most fifteen words; the topbar's title")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *long == "" {
		return c.usageFailed("-long names the long summary")
	}
	if *short == "" {
		return c.usageFailed("-short names the short summary")
	}
	resp, err := c.client.SetWorkspaceSummary(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceSummaryRequest{Workspace: ref, LongSummary: *long, ShortSummary: *short}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceSummaryResponse) (string, error) {
		return describeSummaryRefusal(named, msg.GetError())
	})
}

// workspaceActivity sets the one short sentence saying what a workspace's
// last turn did, which its status reads answer
// (agentrepl.v1.SetWorkspaceActivity).
func workspaceActivity(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	text := fs.String("text", "", "what the last turn did: one sentence of two to fifteen words; the workspace's status answers it")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *text == "" {
		return c.usageFailed("-text names the activity")
	}
	resp, err := c.client.SetWorkspaceActivity(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceActivityRequest{Workspace: ref, Activity: *text}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceActivityResponse) (string, error) {
		return describeActivityRefusal(named, msg.GetError())
	})
}

// workspaceLink changes one of a workspace's links, the topbar name's
// menu: store or relabel one (-url with -label, and -owned or -reference),
// remove one (-remove), name
// exactly the ones the menu shows (-show, repeated), or clear them (-clear).
// The answer carries every link and whether the menu is full.
func workspaceLink(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	url := fs.String("url", "", "the link to store or relabel")
	label := fs.String("label", "", "the link's label: two to eight words, one sentence")
	owned := fs.Bool("owned", false, "the workspace's work made what the link points at (a pull request it opened): the daemon follows an owned pull request")
	reference := fs.Bool("reference", false, "the link points at something apart from the workspace's work (the thread or ticket it came from)")
	announces := fs.String("announces", "", "with -owned: the url of a link the workspace holds that this one announces (a Slack post saying a pull request was created names that pull request)")
	remove := fs.String("remove", "", "the url of the link to remove")
	var show []string
	fs.Var(repeatedFlag{values: &show, noun: "url"}, "show", "a url the menu shows; repeat it for each, at most five")
	clear := fs.Bool("clear", false, "remove every link")
	var relabel []flagUse
	fs.Var(orderedFlag{uses: &relabel, name: "relabel", noun: "url"}, "relabel", "the url of a held link to relabel, followed by its -to; repeat the pair to relabel several links in one write")
	fs.Var(orderedFlag{uses: &relabel, name: "to", noun: "label"}, "to", "the new label of the -relabel before it: two to eight words, one sentence")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	req, problem := linkRequest(ref, linkSet{url: *url, label: *label, owned: *owned, reference: *reference, announces: *announces}, relabel, *remove, show, *clear)
	if len(rest) != 0 || problem != "" {
		if problem == "" {
			problem = "nothing is positional"
		}
		return c.usageFailed("%s", problem)
	}
	resp, err := c.client.ChangeWorkspaceLinks(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ChangeWorkspaceLinksResponse) (string, error) {
		return describeLinksRefusal(named, msg.GetError())
	})
}

// linkSet is workspaceLink's set flags.
type linkSet struct {
	url, label, announces string
	owned, reference      bool
}

// given reports whether any set flag was named.
func (s linkSet) given() bool {
	return s.url != "" || s.label != "" || s.owned || s.reference || s.announces != ""
}

// linkRequest reads workspaceLink's flags into the request for REF, or names
// why they do not make one: exactly one change, a set names its url, its
// label, and exactly one of -owned and -reference, and a relabel names each
// -relabel url followed by its -to label.
func linkRequest(ref *workspacev1.WorkspaceRef, set linkSet, relabel []flagUse, remove string, show []string, clear bool) (*agentreplv1.ChangeWorkspaceLinksRequest, string) {
	changes := 0
	for _, given := range []bool{set.given(), len(relabel) > 0, remove != "", len(show) > 0, clear} {
		if given {
			changes++
		}
	}
	if changes != 1 {
		return nil, "name exactly one change: -url with -label, -relabel with -to, -remove, -show, or -clear"
	}
	req := &agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref}
	switch {
	case set.given():
		if set.url == "" || set.label == "" {
			return nil, "a set names both -url and -label"
		}
		if set.owned == set.reference {
			return nil, "a set names exactly one of -owned (the workspace's work made it) and -reference (it only points at it)"
		}
		if set.announces != "" && !set.owned {
			return nil, "-announces goes with -owned: only a link the workspace's work made announces another"
		}
		ownership := workspace.LinkOwnershipView(set.owned)
		if set.announces != "" {
			ownership.GetOwned().Announces = &agentreplv1.WorkspaceLinkAnnouncement{Url: set.announces}
		}
		req.Change = &agentreplv1.ChangeWorkspaceLinksRequest_Set{Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: set.url, Label: set.label, Ownership: ownership}}
	case len(relabel) > 0:
		labels, problem := relabelings(relabel)
		if problem != "" {
			return nil, problem
		}
		req.Change = &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: labels}}
	case remove != "":
		req.Change = &agentreplv1.ChangeWorkspaceLinksRequest_Remove{Remove: &agentreplv1.ChangeWorkspaceLinksRemove{Url: remove}}
	case len(show) > 0:
		req.Change = &agentreplv1.ChangeWorkspaceLinksRequest_Show{Show: &agentreplv1.ChangeWorkspaceLinksShow{Urls: show}}
	default:
		req.Change = &agentreplv1.ChangeWorkspaceLinksRequest_Clear{Clear: &agentreplv1.ChangeWorkspaceLinksClear{}}
	}
	return req, ""
}

// relabelings pairs each -relabel url with the -to label named right after
// it, or names why USES do not pair up.
func relabelings(uses []flagUse) ([]*agentreplv1.ChangeWorkspaceLinksRelabeling, string) {
	if len(uses)%2 != 0 {
		return nil, "each -relabel url is followed by its -to label"
	}
	labels := make([]*agentreplv1.ChangeWorkspaceLinksRelabeling, 0, len(uses)/2)
	for i := 0; i < len(uses); i += 2 {
		if uses[i].name != "relabel" || uses[i+1].name != "to" {
			return nil, "each -relabel url is followed by its -to label"
		}
		labels = append(labels, &agentreplv1.ChangeWorkspaceLinksRelabeling{Url: uses[i].value, Label: uses[i+1].value})
	}
	return labels, ""
}

// remoteControlRequest reads a -remote-control flag into the request that
// turns workspace REF's remote control on or off. An agent names the mode it
// wants, never a toggle, so the answer is the same whatever the mode was.
func remoteControlRequest(ref *workspacev1.WorkspaceRef, text string) (*agentreplv1.UpdateRemoteControlModeRequest, error) {
	req := &agentreplv1.UpdateRemoteControlModeRequest{Workspace: ref}
	switch text {
	case "on":
		req.Action = &agentreplv1.UpdateRemoteControlModeRequest_On{On: &agentreplv1.UpdateRemoteControlModeOn{}}
	case "off":
		req.Action = &agentreplv1.UpdateRemoteControlModeRequest_Off{Off: &agentreplv1.UpdateRemoteControlModeOff{}}
	default:
		return nil, fmt.Errorf("-remote-control is on or off, not %q", text)
	}
	return req, nil
}

// treeWrapRequest reads a -tree-wrap flag into the request that sets workspace
// REF's tree-wrap width: `auto` clears it, and a whole number of columns sets
// it. The daemon refuses a count outside its range with the range, so the
// range is the daemon's alone.
func treeWrapRequest(ref *workspacev1.WorkspaceRef, text string) (*agentreplv1.UpdateTreeWrapColumnsRequest, error) {
	req := &agentreplv1.UpdateTreeWrapColumnsRequest{Workspace: ref}
	if text == "auto" {
		req.Action = &agentreplv1.UpdateTreeWrapColumnsRequest_Clear{Clear: &agentreplv1.UpdateTreeWrapColumnsClear{}}
		return req, nil
	}
	columns, err := strconv.ParseUint(text, 10, 32)
	if err != nil {
		return nil, fmt.Errorf("-tree-wrap is auto or a whole number of columns, not %q", text)
	}
	req.Action = &agentreplv1.UpdateTreeWrapColumnsRequest_Set{Set: &agentreplv1.UpdateTreeWrapColumnsSet{Columns: uint32(columns)}}
	return req, nil
}

// queueBypassRequest reads the -queue-bypass and -context flags into the
// request that takes or releases workspace REF's queue bypass mode. An agent
// names the mode it wants, never a toggle; a context is named only when the
// mode is taken, and an on naming none keeps the behavior from before the
// menu.
func queueBypassRequest(ref *workspacev1.WorkspaceRef, mode, bypassContext string) (*agentreplv1.UpdateQueueBypassModeRequest, error) {
	req := &agentreplv1.UpdateQueueBypassModeRequest{Workspace: ref}
	switch mode {
	case "on":
		on := &agentreplv1.UpdateQueueBypassModeOn{}
		if bypassContext != "" {
			named, err := queueBypassContextOf(bypassContext)
			if err != nil {
				return nil, err
			}
			on.Context = named
		}
		req.Action = &agentreplv1.UpdateQueueBypassModeRequest_On{On: on}
	case "off":
		if bypassContext != "" {
			return nil, fmt.Errorf("-context is named only with -queue-bypass on")
		}
		req.Action = &agentreplv1.UpdateQueueBypassModeRequest_Off{Off: &agentreplv1.UpdateQueueBypassModeOff{}}
	case "":
		return nil, fmt.Errorf("-context is named only with -queue-bypass on")
	default:
		return nil, fmt.Errorf("-queue-bypass is on or off, not %q", mode)
	}
	return req, nil
}

// queueBypassContextOf reads a -context flag into the context it names.
func queueBypassContextOf(text string) (*frontendv1.TopbarQueueBypassContext, error) {
	switch text {
	case "full":
		return workspace.QueueBypassContextFullMain.Proto(), nil
	case "compacted":
		return workspace.QueueBypassContextCompactedMain.Proto(), nil
	case "existing":
		return workspace.QueueBypassContextExisting.Proto(), nil
	case "existing-plus-compacted":
		return workspace.QueueBypassContextExistingPlusCompactedMain.Proto(), nil
	}
	return nil, fmt.Errorf("-context is full, compacted, existing or existing-plus-compacted, not %q", text)
}

// priorityOf reads a -priority flag: a level, or none to clear it.
func priorityOf(text string) (*agentreplv1.WorkspacePriority, error) {
	if text == "none" {
		return nil, nil
	}
	if level, ok := prioritywire.Parse(text); ok {
		return prioritywire.Proto(level), nil
	}
	return nil, fmt.Errorf("-priority is p05, p1, p2, p3 or none, not %q", text)
}

// workspaceFinished ends WS, the one way a workspace ends, as -outcome says
// (agentrepl.v1.FinishWorkspaceRequest.outcome): landed runs its repository's
// deploy on its branch (the default), and delivered or abandoned ends it once
// it is quiet, the finish STANDING while something that clears on its own
// blocks it (FinishWorkspaceDelivered.stand). -deparent-children finishes a
// delivered or abandoned workspace alone, its open children re-filed in their
// repository's own space with no parent (FinishWorkspaceDelivered
// .deparent_children). -cancel withdraws a standing finish instead
// (WithdrawWorkspaceFinish).
func workspaceFinished(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	outcome := fs.String("outcome", "landed", "how the work ended: landed (run the repository's deploy), delivered (nothing to land) or abandoned")
	place := fs.String("placement", "", "back, front or behind=MERGE; a landing through the merge queue names one, a direct landing none")
	part := fs.String("version-part", "", "minor or patch, for a deploy onto a versioned repository's main branch")
	line := fs.String("changelog-line", "", "the version tag's changelog line")
	profileGate := fs.Bool("profile-gate", false, "profile the deploy's test gate: every unit and the production processes its tests start write CPU profiles beside the gate's run log")
	deparent := fs.Bool("deparent-children", false, "finish a delivered or abandoned workspace alone: its open children stay open with no parent, each keeping where it lands")
	cancel := fs.Bool("cancel", false, "withdraw the workspace's standing finish instead of finishing it")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("nothing but the workspace is positional")
	}
	requester, ok := c.requester(*asUser)
	if !ok {
		return exitFailure
	}
	landing := *place != "" || *part != "" || *line != "" || *profileGate
	if *cancel {
		if landing || flagSet(fs, "outcome") || *deparent {
			return c.usageFailed("-cancel withdraws a standing finish and takes no -outcome, -placement, -version-part, -changelog-line, -profile-gate or -deparent-children")
		}
		resp, err := c.client.WithdrawWorkspaceFinish(c.ctx, connect.NewRequest(&agentreplv1.WithdrawWorkspaceFinishRequest{Workspace: ref, Requester: requester}))
		code := answerDescribed(c, resp, err, func(msg *agentreplv1.WithdrawWorkspaceFinishResponse) (string, error) {
			return describeWithdrawFinishRefusal(named, msg.GetError())
		})
		if code == exitSuccess && resp != nil {
			c.noted("%s", sayWithdrawn(named, resp.Msg.GetSuccess()))
		}
		return code
	}
	req := &agentreplv1.FinishWorkspaceRequest{Workspace: ref, Requester: requester}
	switch *outcome {
	case "landed":
		// A LANDING THROUGH THE QUEUE NAMES ITS PLACE, and the daemon refuses
		// one that does not; a deploy remediation or escalation lands
		// directly and names none (FinishWorkspaceLand.placement).
		var where *agentreplv1.MergeQueuePlacement
		if *place != "" {
			var err error
			if where, err = placement(*place); err != nil {
				return c.usageFailed("%v", err)
			}
		}
		version, err := versionIncrement(*part, *line)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		if *deparent {
			return c.usageFailed("-deparent-children is a delivered or abandoned finish's; a landing takes none")
		}
		req.Outcome = &agentreplv1.FinishWorkspaceRequest_Land{Land: &agentreplv1.FinishWorkspaceLand{Placement: where, VersionIncrement: version, ProfileGate: *profileGate}}
	case "delivered":
		if landing {
			return c.usageFailed("-placement, -version-part, -changelog-line and -profile-gate are a landing's; a delivered finish takes none")
		}
		req.Outcome = &agentreplv1.FinishWorkspaceRequest_Delivered{Delivered: &agentreplv1.FinishWorkspaceDelivered{Stand: true, DeparentChildren: *deparent}}
	case "abandoned":
		if landing {
			return c.usageFailed("-placement, -version-part, -changelog-line and -profile-gate are a landing's; an abandoned finish takes none")
		}
		req.Outcome = &agentreplv1.FinishWorkspaceRequest_Abandoned{Abandoned: &agentreplv1.FinishWorkspaceAbandoned{Stand: true, DeparentChildren: *deparent}}
	default:
		return c.usageFailed("-outcome is landed, delivered or abandoned, not %q", *outcome)
	}
	resp, err := c.client.FinishWorkspace(c.ctx, connect.NewRequest(req))
	code := answerDescribed(c, resp, err, func(msg *agentreplv1.FinishWorkspaceResponse) (string, error) {
		return describeFinishRefusal(named, msg.GetError())
	})
	if code == exitSuccess && resp != nil {
		switch success := resp.Msg.GetSuccess(); {
		case success.GetStands() != nil:
			c.noted("%s", sayFinishStands(named, success.GetStands().GetWaits()))
		case success.GetFinishesWhenTurnEnds() != nil:
			c.noted("%s finishes when this turn ends", named)
		}
	}
	return code
}

// flagSet reports whether NAME was given on the command line, rather than
// left at its default.
func flagSet(fs *flag.FlagSet, name string) bool {
	set := false
	fs.Visit(func(f *flag.Flag) {
		if f.Name == name {
			set = true
		}
	})
	return set
}

func workspaceOpen(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	key, err := c.deps.mintKey("agent-open")
	if err != nil {
		c.failed("%v", err)
		return exitFailure
	}
	resp, err := c.client.OpenWorkspace(c.ctx, connect.NewRequest(&agentreplv1.OpenWorkspaceRequest{Workspace: ref, OpId: key}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.OpenWorkspaceResponse) (string, error) {
		return describeOpenRefusal(named, msg.GetError())
	})
}

func workspaceKill(c *cliCall, args []string) int {
	return onWorkspace(c, args, func(ref *workspacev1.WorkspaceRef) (*connect.Response[agentreplv1.KillWorkspaceResponse], error) {
		return c.client.KillWorkspace(c.ctx, connect.NewRequest(&agentreplv1.KillWorkspaceRequest{Workspace: ref}))
	}, func(ws string, msg *agentreplv1.KillWorkspaceResponse) (string, error) {
		return describeKillRefusal(ws, msg.GetError())
	})
}

// workspaceSelect makes WS the workspace the editor and the webapp show.
func workspaceSelect(c *cliCall, args []string) int {
	return onWorkspace(c, args, func(ref *workspacev1.WorkspaceRef) (*connect.Response[agentreplv1.SelectWorkspaceResponse], error) {
		return c.client.SelectWorkspace(c.ctx, connect.NewRequest(&agentreplv1.SelectWorkspaceRequest{Workspace: ref}))
	}, func(ws string, msg *agentreplv1.SelectWorkspaceResponse) (string, error) {
		return describeSelectRefusal(ws, msg.GetError())
	})
}

// workspaceRestart bounces WS's session and reloads its page, at once, or
// with -when-idle once WS's running turn and detached work end
// (endpoint_restart_workspace.proto).
func workspaceRestart(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	whenIdle := fs.Bool("when-idle", false, "restart once the workspace is idle, interrupting nothing")
	named, ref, ok := c.onlyWorkspace(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.RestartWorkspace(c.ctx, connect.NewRequest(&agentreplv1.RestartWorkspaceRequest{Workspace: ref, WhenIdle: *whenIdle}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.RestartWorkspaceResponse) (string, error) {
		return describeRestartRefusal(named, msg.GetError())
	})
}

// workspacePark parks WS's session as the keep-alive cycle parks one, or with
// -all every open workspace's (endpoint_park_workspace.proto).
func workspacePark(c *cliCall, args []string) int {
	if !slices.Contains(args, "-all") {
		return onWorkspace(c, args, func(ref *workspacev1.WorkspaceRef) (*connect.Response[agentreplv1.ParkWorkspaceResponse], error) {
			return c.client.ParkWorkspace(c.ctx, connect.NewRequest(&agentreplv1.ParkWorkspaceRequest{Workspace: ref}))
		}, func(ws string, msg *agentreplv1.ParkWorkspaceResponse) (string, error) {
			return describeParkRefusal(ws, msg.GetError())
		})
	}
	fs, stateDir := c.flags()
	fs.Bool("all", false, "park every open workspace")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("-all names no workspace")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	roster, ok := c.readRoster()
	if !ok {
		return exitFailure
	}
	// EVERY OPEN WORKSPACE IS ASKED, and the worst exit is the command's: one
	// refusal never stops the rest.
	exit := exitSuccess
	for _, row := range rosterwalk.OpenRows(roster) {
		ref := row.GetRow().GetWorkspace().GetWorkspace()
		resp, err := c.client.ParkWorkspace(c.ctx, connect.NewRequest(&agentreplv1.ParkWorkspaceRequest{Workspace: ref}))
		code := answerDescribed(c, resp, err, func(msg *agentreplv1.ParkWorkspaceResponse) (string, error) {
			return describeParkRefusal(row.GetRow().GetName().GetText(), msg.GetError())
		})
		if code > exit {
			exit = code
		}
	}
	return exit
}

// workspaceInterrupt stops WS's running turn, or with -all-agents every live
// detached agent and shell, never the turn. A turn stop while agents are live
// is refused once, naming them; -confirm-agents stops them with it. An
// -all-agents stop that finds no detached work while the turn runs answers
// turnStillRunning, naming the turn the bare form would stop.
func workspaceInterrupt(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	allAgents := fs.Bool("all-agents", false, "stop every live detached agent and shell, NEVER the turn; the bare form stops the turn")
	confirmAgents := fs.Bool("confirm-agents", false, "stop the turn and its live detached agents with it")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 || (*allAgents && *confirmAgents) {
		return c.usageFailed("the command names its workspace, with -all-agents or -confirm-agents but not both")
	}
	req := &agentreplv1.InterruptRequest{Workspace: ref, ConfirmAgents: *confirmAgents,
		Target: &agentreplv1.InterruptRequest_Turn{Turn: &agentreplv1.InterruptTurn{}}}
	if *allAgents {
		req.Target = &agentreplv1.InterruptRequest_AllAgents{AllAgents: &agentreplv1.InterruptAllAgents{}}
	}
	resp, err := c.client.Interrupt(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.InterruptResponse) (string, error) {
		return describeInterruptRefusal(named, msg.GetError())
	})
}

// onWorkspace runs a verb that names one workspace and takes nothing else:
// it resolves the workspace from ARGS, refuses anything after it, and answers
// CALL's reply to the ref, a refusal said by WHY about the workspace as the
// caller named it. Every such verb is this, so none parses its workspace on
// its own.
func onWorkspace[Res any](c *cliCall, args []string, call func(*workspacev1.WorkspaceRef) (*connect.Response[Res], error), why func(string, *Res) (string, error)) int {
	fs, stateDir := c.flags()
	named, ref, ok := c.onlyWorkspace(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	resp, err := call(ref)
	return answerDescribed(c, resp, err, func(msg *Res) (string, error) {
		return why(named, msg)
	})
}

// onlyWorkspace parses ARGS against FS for a verb that names one workspace
// and nothing after it, refusing anything after it. It is onWorkspace's parse,
// shared by a verb that also takes flags of its own.
func (c *cliCall) onlyWorkspace(fs *flag.FlagSet, stateDir *string, args []string) (string, *workspacev1.WorkspaceRef, bool) {
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return "", nil, false
	}
	if len(rest) != 0 {
		c.usageFailed("the command names its workspace and nothing after it")
		return "", nil, false
	}
	return named, ref, true
}

func workspaceCompact(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	instructions := fs.String("instructions", "", "what the summary keeps")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	requester, ok := c.requester(*asUser)
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.CompactWorkspaceRequest{Workspace: ref, Requester: requester}
	if *instructions != "" {
		req.Instructions = &agentreplv1.CompactWorkspaceInstructions{Text: *instructions}
	}
	resp, err := c.client.CompactWorkspace(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.CompactWorkspaceResponse) (string, error) {
		return describeCompactRefusal(named, msg.GetError())
	})
}

// workspaceModel sets WS's model after compacting it
// (agentrepl.v1.SetWorkspaceModel). It answers once the compaction has
// finished and the model is set, which may be after WS's running turn ends.
func workspaceModel(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	model := fs.String("model", "", "the model to set, a name from the catalog")
	asUser := fs.Bool("as-user", false, "the user asks, not the calling workspace")
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("the command names its workspace and -model, and nothing after them")
	}
	if strings.TrimSpace(*model) == "" {
		return c.usageFailed("the command names the model to set with -model")
	}
	requester, ok := c.requester(*asUser)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.SetWorkspaceModel(c.ctx, connect.NewRequest(&agentreplv1.SetWorkspaceModelRequest{
		Workspace: ref, Requester: requester, Model: &conversationv1.AgentModel{Name: *model}}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SetWorkspaceModelResponse) (string, error) {
		return describeSetWorkspaceModelRefusal(named, *model, msg.GetError())
	})
}

func workspaceStatus(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	resp, err := c.client.GetWorkspaceStatus(c.ctx, connect.NewRequest(&agentreplv1.GetWorkspaceStatusRequest{Workspace: ref}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.GetWorkspaceStatusResponse) (string, error) {
		return describeStatusRefusal(named, msg.GetError())
	})
}

// defaultFindLimit is how many workspaces `workspace find` answers unless
// -limit or -all says otherwise: enough to cover recent work, few enough that
// an agent reads the answer whole.
const defaultFindLimit = 50

// workspaceFind prints the workspaces the daemon's registry holds, open or
// closed, narrowed by the flags (agentrepl.v1.FindWorkspaces), each with its
// name and its summary, the most recently active first.
func workspaceFind(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout; unset is every repository")
	since := fs.String("since", "", "only workspaces active at or after WHEN: an age (90m, 36h, 7d) or a date (2026-10-20, RFC 3339)")
	until := fs.String("until", "", "only workspaces created at or before WHEN, spelled as -since is")
	standing := fs.String("standing", "", "only workspaces open, closed (landed or not), or landed")
	text := fs.String("text", "", "only workspaces whose name, branch or summary contains TEXT, case-insensitively")
	createdBy := fs.String("created-by", "", "only workspaces whose creation WS's agent asked for")
	parent := fs.String("parent", "", "only WS's children, open or ended")
	endedSince := fs.String("ended-since", "", "only workspaces open now or that landed or closed at or after WHEN, spelled as -since is")
	turnedSince := fs.String("turned-since", "", "only workspaces with an agent turn that started at or after WHEN, spelled as -since is")
	turnedUntil := fs.String("turned-until", "", "only workspaces with an agent turn that started at or before WHEN, spelled as -since is")
	login := loginFlags(fs)
	limit := fs.Int("limit", defaultFindLimit, "answer at most N workspaces")
	all := fs.Bool("all", false, "answer every match, with no limit")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	limited := false
	fs.Visit(func(f *flag.Flag) { limited = limited || f.Name == "limit" })
	if limited && *all {
		return c.usageFailed("-limit and -all are exclusive")
	}
	req := &agentreplv1.FindWorkspacesRequest{}
	if !*all {
		if *limit < 1 {
			return c.usageFailed("-limit is at least 1; -all answers every match")
		}
		n := uint32(*limit)
		req.Limit = &n
	}
	window := &agentreplv1.FindWorkspacesWindow{}
	turned := &agentreplv1.FindWorkspacesTurnWindow{}
	for _, bound := range []struct {
		flag, value string
		into        **int64
	}{{"since", *since, &window.SinceMs}, {"until", *until, &window.UntilMs},
		{"turned-since", *turnedSince, &turned.SinceMs}, {"turned-until", *turnedUntil, &turned.UntilMs}} {
		if bound.value == "" {
			continue
		}
		ms, ok := c.whenFlag(bound.flag, bound.value)
		if !ok {
			return exitFailure
		}
		*bound.into = &ms
	}
	if window.SinceMs != nil || window.UntilMs != nil {
		req.Window = window
	}
	if turned.SinceMs != nil || turned.UntilMs != nil {
		req.Turned = turned
	}
	if *endedSince != "" {
		ms, ok := c.whenFlag("ended-since", *endedSince)
		if !ok {
			return exitFailure
		}
		req.EndedSinceMs = &ms
	}
	switch *standing {
	case "":
	case "open":
		req.Standing = &agentreplv1.FindWorkspacesStanding{Standing: &agentreplv1.FindWorkspacesStanding_Open{Open: &agentreplv1.FindWorkspacesStandingOpen{}}}
	case "finished":
		req.Standing = &agentreplv1.FindWorkspacesStanding{Standing: &agentreplv1.FindWorkspacesStanding_Finished{Finished: &agentreplv1.FindWorkspacesStandingFinished{}}}
	case "landed":
		req.Standing = &agentreplv1.FindWorkspacesStanding{Standing: &agentreplv1.FindWorkspacesStanding_Landed{Landed: &agentreplv1.FindWorkspacesStandingLanded{}}}
	default:
		return c.usageFailed("-standing is open, finished or landed, not %q", *standing)
	}
	if *text != "" {
		req.Text = text
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	req.Repository = scope
	if *createdBy != "" {
		if req.CreatedBy, ok = c.named(*createdBy); !ok {
			return exitFailure
		}
	}
	if *parent != "" {
		if req.Parent, ok = c.named(*parent); !ok {
			return exitFailure
		}
	}
	if req.Caller, ok = c.callerIfAny(); !ok {
		return exitFailure
	}
	if req.Login, ok = c.loginOf(login); !ok {
		return exitFailure
	}
	resp, err := c.client.FindWorkspaces(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.FindWorkspacesResponse) (string, error) {
		return describeFindRefusal(msg.GetError())
	})
}

// loginFlagValues are the two ways `workspace find` and `workspace list` name
// a login (agentrepl.v1.FindWorkspacesLogin), one per arm.
type loginFlagValues struct {
	// ofWorkspace is -login: here, or a workspace's name or directory.
	ofWorkspace *string
	// root is -login-root: the login's account root.
	root *string
}

// loginFlags declares -login and -login-root on FS.
func loginFlags(fs *flag.FlagSet) loginFlagValues {
	return loginFlagValues{
		ofWorkspace: fs.String("login", "", "only the workspaces of this workspace's login (here, or a name or directory), plus their children"),
		root:        fs.String("login-root", "", "only the workspaces of the login whose account root is ROOT (such as ~/.claude-chesscom), plus their children"),
	}
}

// loginOf reads the login V names, nil when neither flag is set. Setting both
// fails the call as a usage error, and so does a root that is not an
// absolute path once a leading `~/` is expanded. A workspace is resolved
// against the dialed daemon, so the call must have dialed.
func (c *cliCall) loginOf(v loginFlagValues) (*agentreplv1.FindWorkspacesLogin, bool) {
	switch {
	case *v.ofWorkspace != "" && *v.root != "":
		c.usageFailed("-login and -login-root are exclusive")
		return nil, false
	case *v.ofWorkspace != "":
		ref, ok := c.named(*v.ofWorkspace)
		if !ok {
			return nil, false
		}
		return &agentreplv1.FindWorkspacesLogin{Login: &agentreplv1.FindWorkspacesLogin_OfWorkspace{OfWorkspace: ref}}, true
	case *v.root != "":
		home := ""
		if strings.HasPrefix(*v.root, "~") {
			dir, err := c.deps.home()
			if err != nil {
				c.usageFailed("-login-root: resolve the home directory: %v", err)
				return nil, false
			}
			home = dir
		}
		root, err := dirpath.Absolute(*v.root, home)
		if err != nil {
			c.usageFailed("-login-root: %v", err)
			return nil, false
		}
		return &agentreplv1.FindWorkspacesLogin{Login: &agentreplv1.FindWorkspacesLogin_AccountRoot{AccountRoot: root}}, true
	}
	return nil, true
}

// whenFlag reads time flag -FLAG's VALUE (parseWhen) as epoch ms, a value
// it cannot read failing the call as a usage error naming the flag.
func (c *cliCall) whenFlag(flag, value string) (int64, bool) {
	at, err := parseWhen(value, c.deps.now())
	if err != nil {
		c.usageFailed("-%s: %v", flag, err)
		return 0, false
	}
	return at.UnixMilli(), true
}

// parseWhen reads a time flag: an age counted back from NOW (a Go duration
// such as 90m or 36h, or a whole number of days such as 7d), a date
// (2006-01-02, local midnight), or an RFC 3339 instant.
func parseWhen(value string, now time.Time) (time.Time, error) {
	if days, ok := strings.CutSuffix(value, "d"); ok {
		if n, err := strconv.Atoi(days); err == nil && n >= 0 {
			return now.AddDate(0, 0, -n), nil
		}
	}
	if age, err := time.ParseDuration(value); err == nil && age >= 0 {
		return now.Add(-age), nil
	}
	if at, err := time.ParseInLocation("2006-01-02", value, time.Local); err == nil {
		return at, nil
	}
	if at, err := time.Parse(time.RFC3339, value); err == nil {
		return at, nil
	}
	return time.Time{}, fmt.Errorf("%q is no age (90m, 36h, 7d), date (2006-01-02) or RFC 3339 instant", value)
}

// workspaceSpaces prints the sidebar arrangement of the repository WS sits in
// (agentrepl.v1.ArrangedRepository): its subsections and its one-shots by
// name, each with the workspaces in it, and the workspaces of the
// repository's own space, in drawn order. It is what a new workspace reads to
// choose the space it belongs in, which `set -parent SPACE` files it into.
func workspaceSpaces(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	ref, rest, ok := c.workspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("the command names its workspace and nothing after it")
	}
	arranged, ok := c.arrangedRepositoryOf(ref)
	if !ok || !c.print(arranged) {
		return exitFailure
	}
	return exitSuccess
}

// workspaceList prints every workspace the sidebar roster draws, in every
// repository, one agentrepl.v1.FoundWorkspace a line: the record `workspace
// find` answers, asked for with on_roster, so the line carries the
// workspace's name, ref, branch, repository, summary, standing, timestamps,
// the roster section and live status it is drawn with, and calling for the
// caller's own record. `status WS` reads one in full.
func workspaceList(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	login := loginFlags(fs)
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	caller, ok := c.callerIfAny()
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.FindWorkspacesRequest{OnRoster: &agentreplv1.FindWorkspacesOnRoster{}, Caller: caller}
	if req.Login, ok = c.loginOf(login); !ok {
		return exitFailure
	}
	resp, err := c.client.FindWorkspaces(c.ctx, connect.NewRequest(req))
	if err != nil || resp.Msg.GetError() != nil {
		return answerDescribed(c, resp, err, func(msg *agentreplv1.FindWorkspacesResponse) (string, error) {
			return describeFindRefusal(msg.GetError())
		})
	}
	complete := resp.Msg.GetSuccess().GetComplete()
	if complete == nil {
		c.failed("the daemon answered a find with no limit as %v, not a complete extent", resp.Msg)
		return exitFailure
	}
	for _, ws := range complete.GetWorkspaces() {
		text, err := protojson.Marshal(ws)
		if err != nil {
			c.failed("render workspace %s: %v", ws.GetName(), err)
			return exitFailure
		}
		say(c.out, "%s\n", text)
	}
	return exitSuccess
}

// lifecycleEventsName is the -events spelling of the bundle of a workspace's
// outcomes (agentrepl.v1.WorkspaceNoticeEvent.WORKSPACE_NOTICE_EVENT_LIFECYCLE),
// which a subscribe naming no events holds.
const lifecycleEventsName = "lifecycle"

// noticeEvents are the -events spellings of workspace subscribe: each event
// the store declares, by the name it records it under, and the lifecycle
// bundle, so a new event is spelled here with no second list to keep in step.
var noticeEvents = func() map[string]agentreplv1.WorkspaceNoticeEvent {
	out := map[string]agentreplv1.WorkspaceNoticeEvent{
		lifecycleEventsName: agentreplv1.WorkspaceNoticeEvent_WORKSPACE_NOTICE_EVENT_LIFECYCLE,
	}
	for _, e := range wsm.AllWorkspaceEvents().Members() {
		out[e.String()] = workspacesubs.EventProto(e)
	}
	return out
}()

// allNoticeEvents names every -events spelling, for the usage.
var allNoticeEvents = lifecycleEventsName + "," + wsm.AllWorkspaceEvents().String()

func workspaceSubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	events := fs.String("events", "", "comma-separated: "+strings.ReplaceAll(allNoticeEvents, ",", ", ")+"; none means "+lifecycleEventsName+" (closed, deployed, evicted, cold_gated)")
	named, followed, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	wanted, ok := parseNoticeEvents(c, *events)
	if !ok {
		return exitFailure
	}
	subscriber, ok := c.calling()
	if !ok {
		return exitFailure
	}
	resp, err := c.client.SubscribeWorkspace(c.ctx, connect.NewRequest(&agentreplv1.SubscribeWorkspaceRequest{Subscriber: subscriber, Followed: followed, Events: wanted}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubscribeWorkspaceResponse) (string, error) {
		return describeWorkspaceSubscribeRefusal(subscriber.GetDir(), named, msg.GetError())
	})
}

// parseNoticeEvents reads workspace subscribe's -events: nothing for an
// unnamed list (the daemon holds the lifecycle bundle then), otherwise each
// comma-separated name as its event, refusing a name that is none.
func parseNoticeEvents(c *cliCall, events string) ([]agentreplv1.WorkspaceNoticeEvent, bool) {
	if strings.TrimSpace(events) == "" {
		return nil, true
	}
	var wanted []agentreplv1.WorkspaceNoticeEvent
	for _, name := range strings.Split(events, ",") {
		event, ok := noticeEvents[strings.TrimSpace(name)]
		if !ok {
			c.usageFailed("%q is no event; the events are %s", name, strings.ReplaceAll(allNoticeEvents, ",", ", "))
			return nil, false
		}
		wanted = append(wanted, event)
	}
	return wanted, true
}

func workspaceUnsubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	followed, rest, ok := c.workspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	subscriber, ok := c.calling()
	if !ok {
		return exitFailure
	}
	resp, err := c.client.UnsubscribeWorkspace(c.ctx, connect.NewRequest(&agentreplv1.UnsubscribeWorkspaceRequest{Subscriber: subscriber, Followed: followed}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UnsubscribeWorkspaceResponse) (string, error) {
		return describeWorkspaceUnsubscribeRefusal(subscriber.GetDir(), msg.GetError())
	})
}

// pullRequestEvents are the -events spellings of pr-subscribe
// (pullRequestEventNames).
var pullRequestEventOrder, pullRequestEvents = pullRequestEventNames()

// allPullRequestEvents is pr-subscribe's default: every activity kind.
var allPullRequestEvents = strings.Join(pullRequestEventOrder, ",")

// workspacePullRequestSubscribe subscribes WS's agent to a pull request: a
// url, `#N` in WS's repository, or OWNER/REPO#N.
func workspacePullRequestSubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	pr := fs.String("pr", "", "the pull request: a url, #N in the workspace's repository, or OWNER/REPO#N")
	events := fs.String("events", allPullRequestEvents, "comma-separated: "+strings.ReplaceAll(allPullRequestEvents, ",", ", "))
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	var wanted []agentreplv1.PullRequestNoticeEvent
	for _, name := range strings.Split(*events, ",") {
		event, ok := pullRequestEvents[strings.TrimSpace(name)]
		if !ok {
			return c.usageFailed("%q is no pull-request event", name)
		}
		wanted = append(wanted, event)
	}
	if strings.TrimSpace(*pr) == "" {
		return c.usageFailed("-pr names the pull request")
	}
	req := &agentreplv1.SubscribePullRequestRequest{Subscriber: subscriber, Events: wanted,
		PullRequest: &agentreplv1.SubscribePullRequestRequest_Text{Text: *pr}}
	if key, err := wsm.ParsePullRequestKey(*pr); err == nil {
		req.PullRequest = &agentreplv1.SubscribePullRequestRequest_Ref{Ref: pullRequestRef(key)}
	}
	resp, err := c.client.SubscribePullRequest(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubscribePullRequestResponse) (string, error) {
		return describePullRequestSubscribeRefusal(named, msg.GetError())
	})
}

// pullRequestFlag reads a -pr naming a pull request exactly: a url or
// OWNER/REPO#N.
func pullRequestFlag(text string) (*agentreplv1.PullRequestRef, string) {
	if key, ok := ghrefs.ParseURL(text); ok {
		return pullRequestRef(key), ""
	}
	if key, err := wsm.ParsePullRequestKey(text); err == nil {
		return pullRequestRef(key), ""
	}
	return nil, fmt.Sprintf("-pr is a github.com pull request url or OWNER/REPO#N, not %q", text)
}

func workspacePullRequestUnsubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	pr := fs.String("pr", "", "the pull request: a url or OWNER/REPO#N")
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	ref, problem := pullRequestFlag(*pr)
	if problem != "" {
		return c.usageFailed("%s", problem)
	}
	resp, err := c.client.UnsubscribePullRequest(c.ctx, connect.NewRequest(&agentreplv1.UnsubscribePullRequestRequest{Subscriber: subscriber, PullRequest: ref}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UnsubscribePullRequestResponse) (string, error) {
		return describePullRequestUnsubscribeRefusal(named, msg.GetError())
	})
}

func workspacePullRequestSubscriptions(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	resp, err := c.client.ListPullRequestSubscriptions(c.ctx, connect.NewRequest(&agentreplv1.ListPullRequestSubscriptionsRequest{Subscriber: subscriber}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ListPullRequestSubscriptionsResponse) (string, error) {
		return describePullRequestSubscriptionsRefusal(named, msg.GetError())
	})
}

// workspaceGithubQueueSubscribe subscribes WS's agent to a GitHub merge
// queue: -repository's (WS's own repository when unset), on -branch (its
// default branch when unset).
func workspaceGithubQueueSubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "the repository as OWNER/REPO; the workspace's own when unset")
	branch := fs.String("branch", "", "the branch whose queue is followed; the repository's default branch when unset")
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	req := &agentreplv1.SubscribeGithubMergeQueueRequest{Subscriber: subscriber,
		Repository: &agentreplv1.SubscribeGithubMergeQueueRequest_Subscribers{Subscribers: &agentreplv1.SubscribeGithubMergeQueueSubscribersRepository{}}}
	if *repository != "" {
		owner, repo, ok := repositoryFlag(*repository)
		if !ok {
			return c.usageFailed("-repository is OWNER/REPO, not %q", *repository)
		}
		req.Repository = &agentreplv1.SubscribeGithubMergeQueueRequest_Named{Named: &agentreplv1.GithubRepositoryRef{Owner: owner, Repo: repo}}
	}
	if *branch != "" {
		req.Branch = branch
	}
	resp, err := c.client.SubscribeGithubMergeQueue(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubscribeGithubMergeQueueResponse) (string, error) {
		return describeGithubQueueSubscribeRefusal(named, msg.GetError())
	})
}

func workspaceGithubQueueUnsubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	queue := fs.String("queue", "", "the queue as OWNER/REPO@BRANCH")
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	key, err := watchkeys.ParseGithubMergeQueueKey(*queue)
	if err != nil {
		return c.usageFailed("-queue is OWNER/REPO@BRANCH, not %q", *queue)
	}
	resp, err := c.client.UnsubscribeGithubMergeQueue(c.ctx, connect.NewRequest(&agentreplv1.UnsubscribeGithubMergeQueueRequest{Subscriber: subscriber, MergeQueue: mergeQueueRef(key)}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UnsubscribeGithubMergeQueueResponse) (string, error) {
		return describeGithubQueueUnsubscribeRefusal(named, msg.GetError())
	})
}

func workspaceGithubQueueSubscriptions(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	resp, err := c.client.ListGithubMergeQueueSubscriptions(c.ctx, connect.NewRequest(&agentreplv1.ListGithubMergeQueueSubscriptionsRequest{Subscriber: subscriber}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ListGithubMergeQueueSubscriptionsResponse) (string, error) {
		return describeGithubQueueSubscriptionsRefusal(named, msg.GetError())
	})
}

// workspaceGithubRunSubscribe subscribes WS's agent to one GitHub Actions
// workflow run's completion: -run's address, or its id in -repository (WS's
// own repository when unset).
func workspaceGithubRunSubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	run := fs.String("run", "", "the run: its github.com address, or its id")
	repository := fs.String("repository", "", "the repository of a run named by its id, as OWNER/REPO; the workspace's own when unset")
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	req := &agentreplv1.SubscribeGithubWorkflowRunRequest{Subscriber: subscriber}
	id, isID, problem := runIDFlag(*run, *repository)
	switch {
	case problem != "":
		return c.usageFailed("%s", problem)
	case !isID:
		req.Run = &agentreplv1.SubscribeGithubWorkflowRunRequest_Url{Url: strings.TrimSpace(*run)}
	case *repository == "":
		req.Run = &agentreplv1.SubscribeGithubWorkflowRunRequest_InSubscribersRepository{InSubscribersRepository: &agentreplv1.SubscribeGithubWorkflowRunInSubscribersRepository{RunId: id}}
	default:
		ref, problem := runRefFlag(*run, *repository)
		if problem != "" {
			return c.usageFailed("%s", problem)
		}
		req.Run = &agentreplv1.SubscribeGithubWorkflowRunRequest_Named{Named: ref}
	}
	resp, err := c.client.SubscribeGithubWorkflowRun(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubscribeGithubWorkflowRunResponse) (string, error) {
		return describeGithubRunSubscribeRefusal(named, msg.GetError())
	})
}

func workspaceGithubRunUnsubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	run := fs.String("run", "", "the run: its github.com address, or its id with -repository")
	repository := fs.String("repository", "", "the repository of a run named by its id, as OWNER/REPO")
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	ref, problem := runRefFlag(*run, *repository)
	if problem != "" {
		return c.usageFailed("%s", problem)
	}
	resp, err := c.client.UnsubscribeGithubWorkflowRun(c.ctx, connect.NewRequest(&agentreplv1.UnsubscribeGithubWorkflowRunRequest{Subscriber: subscriber, Run: ref}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UnsubscribeGithubWorkflowRunResponse) (string, error) {
		return describeGithubRunUnsubscribeRefusal(named, msg.GetError())
	})
}

func workspaceGithubRunSubscriptions(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, subscriber, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	resp, err := c.client.ListGithubWorkflowRunSubscriptions(c.ctx, connect.NewRequest(&agentreplv1.ListGithubWorkflowRunSubscriptionsRequest{Subscriber: subscriber}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ListGithubWorkflowRunSubscriptionsResponse) (string, error) {
		return describeGithubRunSubscriptionsRefusal(named, msg.GetError())
	})
}

// runIDFlag reads a -run that may be a bare run id, answering the id and
// true for one, false for anything else (an address, which the daemon
// reads), or why the pair of flags names no run.
func runIDFlag(run, repository string) (uint64, bool, string) {
	text := strings.TrimSpace(run)
	if text == "" {
		return 0, false, "-run names the run: its github.com address, or its id"
	}
	id, err := strconv.ParseUint(text, 10, 64)
	if err != nil {
		if repository != "" {
			return 0, false, "-repository goes with a run named by its id, not its address"
		}
		return 0, false, ""
	}
	if id == 0 {
		return 0, false, "-run's id is not zero"
	}
	return id, true, ""
}

// repositoryFlag reads a -repository spelled OWNER/REPO.
func repositoryFlag(text string) (owner, repo string, ok bool) {
	owner, repo, found := strings.Cut(text, "/")
	if !found || owner == "" || repo == "" || strings.Contains(repo, "/") {
		return "", "", false
	}
	return owner, repo, true
}

// runRefFlag reads a -run naming a run exactly: its address, or its id with
// -repository.
func runRefFlag(run, repository string) (*agentreplv1.GithubWorkflowRunRef, string) {
	id, isID, problem := runIDFlag(run, repository)
	switch {
	case problem != "":
		return nil, problem
	case !isID:
		key, err := ghrefs.ParseRunURL(run)
		if err != nil {
			return nil, fmt.Sprintf("-run is a github.com workflow run address or an id, not %q", run)
		}
		return workflowRunRef(key), ""
	}
	owner, repo, ok := repositoryFlag(repository)
	if !ok {
		return nil, fmt.Sprintf("-repository is OWNER/REPO, not %q", repository)
	}
	return workflowRunRef(wsm.GithubWorkflowRunKey{Owner: owner, Repo: repo, RunID: id}), ""
}

// workspacePullRequestComment posts a comment on a pull request for WS,
// through the daemon, so the comment is never told back to WS.
func workspacePullRequestComment(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	pr := fs.String("pr", "", "the pull request: a url or OWNER/REPO#N")
	body := fs.String("body", "", "the comment's markdown")
	bodyFile := fs.String("body-file", "", "a file holding the comment's markdown")
	inReplyTo := fs.Uint64("in-reply-to", 0, "a line comment's id: the comment is a reply in its thread")
	named, ws, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	ref, problem := pullRequestFlag(*pr)
	if problem != "" {
		return c.usageFailed("%s", problem)
	}
	if (*body == "") == (*bodyFile == "") {
		return c.usageFailed("name exactly one of -body and -body-file")
	}
	markdown := *body
	if *bodyFile != "" {
		raw, err := os.ReadFile(*bodyFile)
		if err != nil {
			return c.usageFailed("read -body-file: %v", err)
		}
		markdown = string(raw)
	}
	req := &agentreplv1.CommentOnPullRequestRequest{Workspace: ws, PullRequest: ref,
		Placement: &agentreplv1.CommentOnPullRequestRequest_Conversation{Conversation: &agentreplv1.CommentOnPullRequestConversation{Markdown: markdown}}}
	if *inReplyTo != 0 {
		req.Placement = &agentreplv1.CommentOnPullRequestRequest_Reply{Reply: &agentreplv1.CommentOnPullRequestReply{InReplyToCommentId: *inReplyTo, Markdown: markdown}}
	}
	resp, err := c.client.CommentOnPullRequest(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.CommentOnPullRequestResponse) (string, error) {
		return describeCommentRefusal(named, msg.GetError())
	})
}

// workspaceNotify posts a desktop banner attributed to WS: titled by WS's
// name, TEXT below it, its click bringing Emacs forward on WS
// (endpoint_notify_workspace.proto). WS may be the caller's own workspace or
// any other.
func workspaceNotify(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ws, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 1 || strings.TrimSpace(rest[0]) == "" {
		return c.usageFailed("the command names the banner's text, once")
	}
	resp, err := c.client.NotifyWorkspace(c.ctx, connect.NewRequest(&agentreplv1.NotifyWorkspaceRequest{Workspace: ws, Message: rest[0]}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.NotifyWorkspaceResponse) (string, error) {
		return describeNotifyRefusal(named, msg.GetError())
	})
}

// workspaceOpenLink opens URL in the external browser profile WS's session
// signs in as (endpoint_open_external.proto), the launch a click on a link in
// WS's feed makes: an agent opens a link its user must visit rather than
// handing them one to click.
func workspaceOpenLink(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ws, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 1 || strings.TrimSpace(rest[0]) == "" {
		return c.usageFailed("the command names the link to open, once")
	}
	resp, err := c.client.OpenExternal(c.ctx, connect.NewRequest(&agentreplv1.OpenExternalRequest{Workspace: ws, Url: rest[0]}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.OpenExternalResponse) (string, error) {
		return describeOpenExternalRefusal(named, rest[0], msg.GetError())
	})
}

// workspacePassGate passes WS's standing cold gate by a Haiku compaction of
// all its context, the one way an agent passes a gate
// (endpoint_pass_cold_gate.proto): the verb takes no answer, so it can never
// pay the cold read or clear the context.
func workspacePassGate(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("the command takes no answer: a gate is passed only by a Haiku compaction of all its context")
	}
	asker, ok := c.callingRequester()
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.PassColdGateRequest{Workspace: ref, Requester: asker}
	resp, err := c.client.PassColdGate(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.PassColdGateResponse) (string, error) {
		return describePassColdGateRefusal(named, msg.GetError())
	})
}

// workspaceKeepLive warms WS's cache by the cache keeper's own keep-alive
// (endpoint_keep_live_workspace.proto): a parked session is restored, beaten
// and stood down again, so touching a parked workspace leaves no shim up.
func workspaceKeepLive(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.namedWorkspaceArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("the command names one workspace and nothing else")
	}
	resp, err := c.client.KeepLiveWorkspace(c.ctx, connect.NewRequest(&agentreplv1.KeepLiveWorkspaceRequest{Workspace: ref}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.KeepLiveWorkspaceResponse) (string, error) {
		return describeKeepLiveRefusal(named, msg.GetError())
	})
}

// ---- merge-queue ---------------------------------------------------------------

// scopeFlag reads an optional -repository scope: unset is every repository.
func (c *cliCall) scopeFlag(repository string) (*workspacev1.RepositoryRef, bool) {
	if repository == "" {
		return nil, true
	}
	return c.repository(repository)
}

// allRepositories is the -repository value a verb that changes queues takes
// to act on every registered repository's queue.
const allRepositories = "all"

// requiredScopeFlag reads the -repository flag of a verb that changes queues,
// which must name its scope: `all` is every repository (nil), anything else
// one repository. An unset flag is refused, because a pause that silently
// reached every repository stopped another repository's queue for 9 hours
// (2026-10-26: the `doom` workspace's hard stop paused `explanation-engine`,
// and every resume after it was scoped to `~/.config/doom`).
func (c *cliCall) requiredScopeFlag(repository string) (*workspacev1.RepositoryRef, bool) {
	switch repository {
	case "":
		c.usageFailed("-repository is required: here, a main checkout, or all for every repository")
		return nil, false
	case allRepositories:
		return nil, true
	}
	return c.repository(repository)
}

func queueStatus(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout; unset is every repository")
	if _, ok := c.parse(fs, args); !ok || !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.GetMergeQueueStatus(c.ctx, connect.NewRequest(&agentreplv1.GetMergeQueueStatusRequest{Repository: scope}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.GetMergeQueueStatusResponse) (string, error) {
		return describeQueueStatusRefusal(msg.GetError())
	})
}

// queueLandings prints what landed on one repository's main branch in a
// window (agentrepl.v1.ListMergeLandings): the merges through its queue, and
// apart from them every landing made otherwise, each list with its count.
func queueLandings(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout")
	since := fs.String("since", "", "the window's start: an age (90m, 36h, 7d) or a date (2026-10-20, RFC 3339)")
	until := fs.String("until", "", "the window's end, spelled as -since is; unset is now")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *repository == "" {
		return c.usageFailed("-repository is required: here, or a main checkout")
	}
	if *since == "" {
		return c.usageFailed("-since is required: an age (90m, 36h, 7d) or a date (2026-10-20, RFC 3339)")
	}
	from, ok := c.whenFlag("since", *since)
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.ListMergeLandingsRequest{SinceMs: from}
	if *until != "" {
		to, ok := c.whenFlag("until", *until)
		if !ok {
			return exitFailure
		}
		req.UntilMs = &to
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	if req.Repository, ok = c.repository(*repository); !ok {
		return exitFailure
	}
	resp, err := c.client.ListMergeLandings(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ListMergeLandingsResponse) (string, error) {
		return describeLandingsRefusal(msg.GetError())
	})
}

// queueRecordLanding reports a landing land-direct.sh made to the daemon,
// which records it under the path its own state names
// (agentrepl.v1.RecordDirectLanding). The caller is the workspace whose
// worktree the command runs in, none outside every workspace's.
func queueRecordLanding(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "the main checkout landed on")
	branch := fs.String("branch", "", "the branch that landed")
	head := fs.String("head", "", "the main branch's commit once it landed, in full")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	for _, required := range []struct{ flag, value string }{{"repository", *repository}, {"branch", *branch}, {"head", *head}} {
		if required.value == "" {
			return c.usageFailed("-%s is required", required.flag)
		}
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	req := &agentreplv1.RecordDirectLandingRequest{Branch: *branch, LandedHead: *head}
	if req.Repository, ok = c.repository(*repository); !ok {
		return exitFailure
	}
	if req.Caller, ok = c.callerIfAny(); !ok {
		return exitFailure
	}
	resp, err := c.client.RecordDirectLanding(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.RecordDirectLandingResponse) (string, error) {
		return describeRecordLandingRefusal(msg.GetError())
	})
}

// queuedArg answers the merge a queue verb names: `here`, the calling
// workspace's own merge, or a merge's NAME as the queues list it, which must
// name exactly one merge across every queue.
//
// THE QUEUE NAMES ITS MERGES, NOT THE ROSTER. The roster leaves backlogged
// workspaces out, so a verb that read the name off the roster could not
// address a backlogged workspace's merge.
func (c *cliCall) queuedArg(fs *flag.FlagSet, stateDir *string, args []string) (string, *workspacev1.WorkspaceRef, []string, bool) {
	return c.mergeArg(fs, stateDir, args, "in any queue", "in the queues", func(queue *agentreplv1.MergeQueueStatus) []namedMerge {
		var out []namedMerge
		for _, entry := range queue.GetEntries() {
			out = append(out, namedMerge{name: entry.GetName(), ref: entry.GetWorkspace()})
		}
		return out
	})
}

// offQueueArg answers the merge off its queue a requeue or discard names:
// `here`, or a merge's NAME as the queues list it off the queue
// (agentrepl.v1.MergeQueueStatus.off_queue), which must name exactly one.
func (c *cliCall) offQueueArg(fs *flag.FlagSet, stateDir *string, args []string) (string, *workspacev1.WorkspaceRef, []string, bool) {
	return c.mergeArg(fs, stateDir, args, "off any queue", "off the queues", func(queue *agentreplv1.MergeQueueStatus) []namedMerge {
		var out []namedMerge
		for _, off := range queue.GetOffQueue() {
			out = append(out, namedMerge{name: off.GetName(), ref: off.GetWorkspace()})
		}
		return out
	})
}

// namedMerge is one merge a queue's status lists, by its name.
type namedMerge struct {
	name string
	ref  *workspacev1.WorkspaceRef
}

// mergeArg is the one reading of a merge verb's MERGE argument: `here`, the
// calling workspace's own merge, or a NAME, matched against the merges LIST
// reads off every queue's status, which must name exactly one. NONE and MANY
// say in the failure where no merge, or more than one, was found.
func (c *cliCall) mergeArg(fs *flag.FlagSet, stateDir *string, args []string, none, many string, list func(*agentreplv1.MergeQueueStatus) []namedMerge) (string, *workspacev1.WorkspaceRef, []string, bool) {
	positionals, ok := c.targetArgs(fs, stateDir, args, "merge")
	if !ok {
		return "", nil, nil, false
	}
	name := positionals[0]
	if name == here {
		ref, ok := c.calling()
		return name, ref, positionals[1:], ok
	}
	resp, err := c.client.GetMergeQueueStatus(c.ctx, connect.NewRequest(&agentreplv1.GetMergeQueueStatusRequest{}))
	if err != nil {
		return "", nil, nil, c.failed("read the merge queues: %v", err)
	}
	success := resp.Msg.GetSuccess()
	if success == nil {
		return "", nil, nil, c.failed("the daemon refused to read the merge queues: %v", resp.Msg.GetResult())
	}
	var found []*workspacev1.WorkspaceRef
	for _, queue := range success.GetQueues() {
		for _, merge := range list(queue) {
			if merge.name == name {
				found = append(found, merge.ref)
			}
		}
	}
	switch len(found) {
	case 0:
		return "", nil, nil, c.failed("no merge %s is named %q", none, name)
	case 1:
		return name, found[0], positionals[1:], true
	}
	return "", nil, nil, c.failed("%d merges %s are named %q", len(found), many, name)
}

// queueRequeue puts a merge that left its queue without landing back in line
// as itself. Its placement defaults to the back.
func queueRequeue(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	place := fs.String("placement", "back", "back, front or behind=MERGE")
	model := fs.String("model", "", "the model the merge's session resumes under, from its login's catalog")
	named, ref, rest, ok := c.offQueueArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("nothing but the merge is positional")
	}
	where, err := placement(*place)
	if err != nil {
		return c.usageFailed("%v", err)
	}
	requester, ok := c.requester(false)
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.RequeueMergeRequest{Workspace: ref, Placement: where, Requester: requester}
	if *model != "" {
		req.Model = &conversationv1.AgentModel{Name: *model}
	}
	resp, err := c.client.RequeueMerge(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.RequeueMergeResponse) (string, error) {
		return describeRequeueRefusal(named, msg.GetError())
	})
}

// queueDiscard ends a merge's request standing off its queue.
func queueDiscard(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.offQueueArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	requester, ok := c.requester(false)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.DiscardMerge(c.ctx, connect.NewRequest(&agentreplv1.DiscardMergeRequest{Workspace: ref, Requester: requester}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.DiscardMergeResponse) (string, error) {
		return describeDiscardRefusal(named, msg.GetError())
	})
}

func queueDequeue(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	named, ref, rest, ok := c.queuedArg(fs, stateDir, args)
	if !ok || len(rest) != 0 {
		return exitFailure
	}
	return c.updateMergeQueue(named, &agentreplv1.UpdateMergeQueueRequest{
		Action: &agentreplv1.UpdateMergeQueueRequest_Evict{Evict: &agentreplv1.UpdateMergeQueueEvict{Workspace: ref}}})
}

// updateMergeQueue sends one merge-queue action, naming the calling workspace
// as its requester: the one way every queue verb asks, so none can act on a
// queue without the daemon recording who asked. NAMED is the merge the action
// names, as the caller named it, which a refusal is said about; empty for an
// action that names none (a pause, a resume, a deploy check), whose refusal is
// said about the requester.
func (c *cliCall) updateMergeQueue(named string, req *agentreplv1.UpdateMergeQueueRequest) int {
	requester, ok := c.requester(false)
	if !ok {
		return exitFailure
	}
	req.Requester = requester
	if named == "" {
		named = requester.GetWorkspace().GetWorkspace().GetDir()
	}
	resp, err := c.client.UpdateMergeQueue(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UpdateMergeQueueResponse) (string, error) {
		return describeUpdateQueueRefusal(named, msg.GetError())
	})
}

func queueMove(up bool) func(c *cliCall, args []string) int {
	return func(c *cliCall, args []string) int {
		fs, stateDir := c.flags()
		named, ref, rest, ok := c.queuedArg(fs, stateDir, args)
		if !ok || len(rest) != 0 {
			return exitFailure
		}
		req := &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_MoveDown{MoveDown: &agentreplv1.UpdateMergeQueueMoveDown{Workspace: ref}}}
		if up {
			req.Action = &agentreplv1.UpdateMergeQueueRequest_MoveUp{MoveUp: &agentreplv1.UpdateMergeQueueMoveUp{Workspace: ref}}
		}
		return c.updateMergeQueue(named, req)
	}
}

// queueMoveTo puts a waiting merge on any place of its queue in one call:
// the head of the waiting line, its back, directly behind a merge in line, or
// a waiting place counted from 0.
func queueMoveTo(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	place := fs.String("placement", "", "front, back, behind=MERGE or index=N")
	named, ref, rest, ok := c.queuedArg(fs, stateDir, args)
	if !ok {
		return exitFailure
	}
	if len(rest) != 0 {
		return c.usageFailed("nothing but the merge is positional")
	}
	move, err := movePlacement(ref, *place)
	if err != nil {
		return c.usageFailed("%v", err)
	}
	return c.updateMergeQueue(named, &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_Move{Move: move}})
}

// movePlacement reads a move's -placement as the move of REF's merge. Nothing
// is defaulted.
func movePlacement(ref *workspacev1.WorkspaceRef, text string) (*agentreplv1.UpdateMergeQueueMove, error) {
	word, err := readPlacement(text, true)
	if err != nil {
		return nil, err
	}
	move := &agentreplv1.UpdateMergeQueueMove{Workspace: ref}
	switch {
	case word.behind != "":
		move.Place = &agentreplv1.UpdateMergeQueueMove_Behind{Behind: &agentreplv1.UpdateMergeQueueMoveBehind{Merge: word.behind}}
	case word.index != nil:
		move.Place = &agentreplv1.UpdateMergeQueueMove_Index{Index: &agentreplv1.UpdateMergeQueueMoveIndex{Index: *word.index}}
	case word.back:
		move.Place = &agentreplv1.UpdateMergeQueueMove_Back{Back: &agentreplv1.UpdateMergeQueueMoveBack{}}
	default:
		move.Place = &agentreplv1.UpdateMergeQueueMove_Front{Front: &agentreplv1.UpdateMergeQueueMoveFront{}}
	}
	return move, nil
}

func queuePause(pause bool) func(c *cliCall, args []string) int {
	return func(c *cliCall, args []string) int {
		fs, stateDir := c.flags()
		repository := fs.String("repository", "", "here, a main checkout, or all (every repository); required")
		hard, toLand := false, false
		if pause {
			fs.BoolVar(&hard, "hard", false, "a hard stop: also interrupt the turns the queue's merges drive")
			fs.BoolVar(&toLand, "to-land", false, "a pause made to land a change, which the queue bypass holder's turn end lets through; without it the pause stands until resumed")
		}
		if _, ok := c.parse(fs, args); !ok || !c.dial(*stateDir) {
			return exitFailure
		}
		scope, ok := c.requiredScopeFlag(*repository)
		if !ok {
			return exitFailure
		}
		req := &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_Resume{Resume: &agentreplv1.UpdateMergeQueueResume{Repository: scope}}}
		if pause {
			req.Action = &agentreplv1.UpdateMergeQueueRequest_Pause{Pause: &agentreplv1.UpdateMergeQueuePause{Repository: scope, Hard: hard, ToLand: toLand}}
		}
		return c.updateMergeQueue("", req)
	}
}

// queueReleaseEscalation releases the hold a repository's escalation puts on
// its queue; the standing escalation workspace stays open.
func queueReleaseEscalation(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout; required")
	if _, ok := c.parse(fs, args); !ok {
		return exitFailure
	}
	if *repository == "" || *repository == allRepositories {
		return c.usageFailed("-repository names one repository, here or a main checkout: an escalation holds one queue")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.repository(*repository)
	if !ok {
		return exitFailure
	}
	return c.updateMergeQueue("", &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_ReleaseEscalation{
		ReleaseEscalation: &agentreplv1.UpdateMergeQueueReleaseEscalation{Repository: scope}}})
}

// queueGiveUp gives the calling workspace's own merge up from the repair
// turn the queue gave it (agentrepl.v1.UpdateMergeQueueRequest.give_up): the
// one way an agent ends its own merge.
var queueGiveUp = queueOwnRepair("give-up", "why the repair cannot be finished, in a sentence or two (required)",
	"-reason says why the repair cannot be finished",
	func(ref *workspacev1.WorkspaceRef, reason string) *agentreplv1.UpdateMergeQueueRequest {
		return &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_GiveUp{
			GiveUp: &agentreplv1.UpdateMergeQueueGiveUp{Workspace: ref, Reason: reason}}}
	})

// queueAlreadyLanded declares, from the conflict resolution the queue gave
// the calling workspace, that the target already carries all of its branch's
// work (agentrepl.v1.UpdateMergeQueueRequest.already_landed): a rebase that
// then drops every commit concludes the merge with nothing to land.
var queueAlreadyLanded = queueOwnRepair("already-landed", "where the target carries the branch's work, in a sentence or two (required)",
	"-reason says where the target carries the branch's work",
	func(ref *workspacev1.WorkspaceRef, reason string) *agentreplv1.UpdateMergeQueueRequest {
		return &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_AlreadyLanded{
			AlreadyLanded: &agentreplv1.UpdateMergeQueueAlreadyLanded{Workspace: ref, Reason: reason}}}
	})

// queueOwnRepair is a merge-queue verb only a merge's own agent sends from
// its repair turn, about its own workspace's merge: it takes no merge and a
// required -reason (REASONUSAGE; a blank one is refused saying
// REASONMISSING), and sends the request ACTION builds for the calling
// workspace.
func queueOwnRepair(verb, reasonUsage, reasonMissing string, action func(*workspacev1.WorkspaceRef, string) *agentreplv1.UpdateMergeQueueRequest) func(*cliCall, []string) int {
	return func(c *cliCall, args []string) int {
		fs, stateDir := c.flags()
		reason := fs.String("reason", "", reasonUsage)
		positionals, ok := c.parse(fs, args)
		if !ok {
			return exitFailure
		}
		if len(positionals) != 0 {
			return c.usageFailed("%s takes no merge: an agent acts only on its own workspace's merge", verb)
		}
		if strings.TrimSpace(*reason) == "" {
			return c.usageFailed("%s", reasonMissing)
		}
		if !c.dial(*stateDir) {
			return exitFailure
		}
		ref, ok := c.calling()
		if !ok {
			return exitFailure
		}
		return c.updateMergeQueue("", action(ref, *reason))
	}
}

// queueDeployCheck is the deploy intake's decision on the deploy its chain
// owes a check of: approve, escalate, or dispatch the problems the deploy
// caused, read from standard input as JSON, to the repository's standing
// remediation workspace.
func queueDeployCheck(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	summary := fs.String("summary", "", "what it found, in a sentence or two (required)")
	withProblems := fs.Bool("problems", false, "an escalation's findings, or the groups an approval ignores, follow on stdin as JSON, as a dispatch's problems do")
	operation := fs.String("operation", "", "ignore/unignore: the operation whose records the deploy checks leave out (required)")
	messageText := fs.String("message", "", "ignore/unignore: text a record's message must hold to match; every record of the operation when not given")
	why := fs.String("why", "", "ignore: why a record of this kind is no problem a deploy caused (required)")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 1 {
		return c.usageFailed("name the decision: approve, escalate or dispatch")
	}
	// IGNORE AND UNIGNORE CHANGE WHAT EVERY LATER CHECK LEAVES OUT, and decide
	// no deploy: they need no summary and no owed check.
	if positionals[0] == "ignore" || positionals[0] == "unignore" {
		if strings.TrimSpace(*operation) == "" {
			return c.usageFailed("-operation is required: the operation whose records are left out")
		}
		kind := &agentreplv1.IgnoredRecordKind{Operation: *operation}
		if *messageText != "" {
			kind.MessageContains = messageText
		}
		change := &agentreplv1.UpdateMergeQueueIgnoredRecords{Change: &agentreplv1.UpdateMergeQueueIgnoredRecords_Remove{
			Remove: &agentreplv1.UpdateMergeQueueIgnoredRecordsRemove{Kind: kind}}}
		if positionals[0] == "ignore" {
			if strings.TrimSpace(*why) == "" {
				return c.usageFailed("-why is required: why a record of this kind is no problem a deploy caused")
			}
			change.Change = &agentreplv1.UpdateMergeQueueIgnoredRecords_Add{
				Add: &agentreplv1.UpdateMergeQueueIgnoredRecordsAdd{Kind: kind, Why: *why}}
		}
		if !c.dial(*stateDir) {
			return exitFailure
		}
		return c.updateMergeQueue("", &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_IgnoredRecords{IgnoredRecords: change}})
	}
	m := &agentreplv1.UpdateMergeQueueDeployCheck{Summary: *summary}
	if positionals[0] == "dispatch" && *withProblems {
		return c.usageFailed("-problems reads an escalation's findings or an approval's ignored groups; a dispatch always reads its problems")
	}
	switch positionals[0] {
	case "approve":
		approve := &agentreplv1.UpdateMergeQueueDeployCheckApprove{}
		if *withProblems {
			ignored, err := readProblems(c.deps.stdin)
			if err != nil {
				return c.usageFailed("%v", err)
			}
			approve.Ignored = ignored
		}
		m.Decision = &agentreplv1.UpdateMergeQueueDeployCheck_Approve{Approve: approve}
	case "escalate":
		escalate := &agentreplv1.UpdateMergeQueueDeployCheckEscalate{}
		if *withProblems {
			problems, err := readProblems(c.deps.stdin)
			if err != nil {
				return c.usageFailed("%v", err)
			}
			escalate.Problems = problems
		}
		m.Decision = &agentreplv1.UpdateMergeQueueDeployCheck_Escalate{Escalate: escalate}
	case "dispatch":
		problems, err := readProblems(c.deps.stdin)
		if err != nil {
			return c.usageFailed("%v", err)
		}
		m.Decision = &agentreplv1.UpdateMergeQueueDeployCheck_Dispatch{Dispatch: &agentreplv1.UpdateMergeQueueDeployCheckDispatch{Problems: problems}}
	default:
		return c.usageFailed("the verb is approve, escalate, dispatch, ignore or unignore, not %q", positionals[0])
	}
	if strings.TrimSpace(*summary) == "" {
		return c.usageFailed("-summary is required: what the check found")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	return c.updateMergeQueue("", &agentreplv1.UpdateMergeQueueRequest{Action: &agentreplv1.UpdateMergeQueueRequest_DeployCheck{DeployCheck: m}})
}

// readProblems reads a decision's problems from IN: a JSON list of
// {"statement", "evidence", "race_findings"} objects, at least one, where
// "race_findings" is an optional list of {"suite", "test"}.
func readProblems(in io.Reader) ([]*agentreplv1.DeployProblem, error) {
	var problems []struct {
		Statement string   `json:"statement"`
		Evidence  []string `json:"evidence"`
		// RaceFindings names the queue race findings the problem is, each
		// as the deploy check's brief names it.
		RaceFindings []struct {
			Suite string `json:"suite"`
			Test  string `json:"test"`
		} `json:"race_findings"`
	}
	decoder := json.NewDecoder(in)
	decoder.DisallowUnknownFields()
	if err := decoder.Decode(&problems); err != nil {
		return nil, fmt.Errorf("read the problems from standard input as a JSON list of {\"statement\", \"evidence\", \"race_findings\"}: %w", err)
	}
	if len(problems) == 0 {
		return nil, errors.New("the problems name at least one problem")
	}
	out := make([]*agentreplv1.DeployProblem, 0, len(problems))
	for _, p := range problems {
		problem := &agentreplv1.DeployProblem{Statement: p.Statement, Evidence: p.Evidence}
		for _, r := range p.RaceFindings {
			problem.RaceFindings = append(problem.RaceFindings, &agentreplv1.QueueRaceFindingRef{Suite: r.Suite, Test: r.Test})
		}
		out = append(out, problem)
	}
	return out, nil
}

// queueSubscribe has the caller told of a merge put in line, a merge leaving
// the queue and each deploy's end, in one short line each.
func queueSubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout; unset is every repository")
	if _, ok := c.parse(fs, args); !ok || !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	subscriber, ok := c.calling()
	if !ok {
		return exitFailure
	}
	resp, err := c.client.SubscribeMergeQueue(c.ctx, connect.NewRequest(&agentreplv1.SubscribeMergeQueueRequest{Subscriber: subscriber, Repository: scope}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.SubscribeMergeQueueResponse) (string, error) {
		return describeQueueSubscribeRefusal(subscriber.GetDir(), msg.GetError())
	})
}

func queueUnsubscribe(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout; unset is every repository")
	if _, ok := c.parse(fs, args); !ok || !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	subscriber, ok := c.calling()
	if !ok {
		return exitFailure
	}
	resp, err := c.client.UnsubscribeMergeQueue(c.ctx, connect.NewRequest(&agentreplv1.UnsubscribeMergeQueueRequest{Subscriber: subscriber, Repository: scope}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UnsubscribeMergeQueueResponse) (string, error) {
		return describeQueueUnsubscribeRefusal(subscriber.GetDir(), msg.GetError())
	})
}

// ---- editor --------------------------------------------------------------------

func editorEval(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	workspaceName := fs.String("workspace", here, "the workspace whose buffer is current")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 1 || strings.TrimSpace(positionals[0]) == "" {
		return c.usageFailed("the command names the elisp to evaluate, once")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	ref, ok := c.named(*workspaceName)
	if !ok {
		return exitFailure
	}
	resp, err := c.client.EvaluateInEditor(c.ctx, connect.NewRequest(&agentreplv1.EvaluateInEditorRequest{Workspace: ref, Text: positionals[0]}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.EvaluateInEditorResponse) (string, error) {
		return describeEvalRefusal(*workspaceName, msg.GetError())
	})
}

// ---- runtime -------------------------------------------------------------------

func runtimeDeployHold(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	repository := fs.String("repository", "", "here, or a main checkout")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 1 || *repository == "" {
		return c.usageFailed("the command names hold or release, and -repository is required")
	}
	req := &agentreplv1.UpdateDeployHoldRequest{}
	switch positionals[0] {
	case "hold":
		req.Action = &agentreplv1.UpdateDeployHoldRequest_Hold{Hold: &agentreplv1.UpdateDeployHoldHold{}}
	case "release":
		req.Action = &agentreplv1.UpdateDeployHoldRequest_Release{Release: &agentreplv1.UpdateDeployHoldRelease{}}
	default:
		return c.usageFailed("a repository's deploys are held or released, not %q", positionals[0])
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	scope, ok := c.scopeFlag(*repository)
	if !ok {
		return exitFailure
	}
	req.Repository = scope
	resp, err := c.client.UpdateDeployHold(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.UpdateDeployHoldResponse) (string, error) {
		return describeDeployHoldRefusal(msg.GetError())
	})
}

// repositoryRegister registers the repository PATH is inside with agent-repl,
// and opens its main worktree as a workspace. PATH is any path inside the
// repository, a relative one counted from the working directory, and `here` is
// the working directory itself. It needs no calling workspace: registering a
// repository is how an agent in a directory agent-repl does not yet know gets
// it known. The daemon resolves the main worktree through git and answers
// `already_known` for a repository it has; its error arms exit refused.
func repositoryRegister(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 1 {
		return c.usageFailed("the command names the one path inside the repository, or here")
	}
	path, ok := c.pathFromHere(positionals[0])
	if !ok {
		return exitFailure
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	resp, err := c.client.RegisterRepository(c.ctx, connect.NewRequest(&agentreplv1.RegisterRepositoryRequest{Path: path}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.RegisterRepositoryResponse) (string, error) {
		return describeRegisterRefusal(path, msg.GetError())
	})
}

// repositoryForget makes agent-repl stop knowing the repository PATH is
// inside, or with -under DIR every registered repository whose main worktree
// lies under DIR: every session of their workspaces is stood down and their
// records are deleted. No file is touched. PATH and DIR are counted from the
// working directory when relative, and `here` is the working directory
// itself. It needs no calling workspace; its error arms exit refused.
func repositoryForget(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	under := fs.String("under", "", "here, or a directory: forget every registered repository under it")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	req := &agentreplv1.ForgetRepositoryRequest{}
	switch {
	case *under != "" && len(positionals) == 0:
		dir, ok := c.pathFromHere(*under)
		if !ok {
			return exitFailure
		}
		req.Target = &agentreplv1.ForgetRepositoryRequest_Under{Under: &agentreplv1.ForgetRepositoryUnder{Dir: dir}}
	case *under == "" && len(positionals) == 1:
		path, ok := c.pathFromHere(positionals[0])
		if !ok {
			return exitFailure
		}
		req.Target = &agentreplv1.ForgetRepositoryRequest_Containing{Containing: &agentreplv1.ForgetRepositoryContaining{Path: path}}
	default:
		return c.usageFailed("the command names the one path inside the repository, or here, or -under a directory, and never both")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	resp, err := c.client.ForgetRepository(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ForgetRepositoryResponse) (string, error) {
		return describeForgetRepositoryRefusal(msg.GetError())
	})
}

// pathFromHere answers ARG as an absolute, cleaned path: `here` is the working
// directory, and a relative path is counted from it. A working directory that
// cannot be read is reported and answers false.
func (c *cliCall) pathFromHere(arg string) (string, bool) {
	cwd, err := c.deps.getwd()
	if err != nil {
		c.failed("read the working directory: %v", err)
		return "", false
	}
	path := cwd
	if arg != here {
		path = arg
		if !filepath.IsAbs(path) {
			path = filepath.Join(cwd, path)
		}
	}
	return filepath.Clean(path), true
}

// runtimePruneStorage runs the daemon's storage sweep now. -preview asks the
// sweep to judge and answer what it would delete, deleting nothing; it is
// not -dry-run, which stops the request from being sent at all.
func runtimePruneStorage(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	preview := fs.Bool("preview", false, "answer what the sweep would delete, deleting nothing")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	resp, err := c.client.PruneStorage(c.ctx, connect.NewRequest(&agentreplv1.PruneStorageRequest{DryRun: *preview}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.PruneStorageResponse) (string, error) {
		return describePruneRefusal(msg.GetError())
	})
}

// runtimeReapWorktrees runs the daemon's landed-worktree reaper now. -preview
// asks the reaper to judge and answer what it would do, changing nothing (it
// is not -dry-run, which stops the request from being sent at all); -force
// takes closed workspaces' worktrees without waiting out the reaper's idle and
// expiry windows.
func runtimeReapWorktrees(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	preview := fs.Bool("preview", false, "answer what the reaper would do, changing nothing")
	force := fs.Bool("force", false, "take closed workspaces' worktrees without waiting out the idle and expiry windows")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if !c.dial(*stateDir) {
		return exitFailure
	}
	resp, err := c.client.ReapWorktrees(c.ctx, connect.NewRequest(&agentreplv1.ReapWorktreesRequest{DryRun: *preview, Force: *force}))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.ReapWorktreesResponse) (string, error) {
		return describeReapRefusal(msg.GetError())
	})
}

// runtimeRollOutLanding is a deploy hook's call. -daemon dials the daemon
// running the deploy (AGENT_REPL_DEPLOY_DAEMON) rather than the one the
// address file names, which a handover can make the other one; a ledger is
// known only to the daemon that runs it.
func runtimeRollOutLanding(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	deploy := fs.String("deploy", "", "the deploy's ledger, as AGENT_REPL_DEPLOY_LEDGER names it; unset starts the rollout at once")
	daemon := fs.String("daemon", "", "the address of the daemon running the deploy, as AGENT_REPL_DEPLOY_DAEMON names it; unset dials the serving daemon")
	positionals, ok := c.parse(fs, args)
	if !ok {
		return exitFailure
	}
	if len(positionals) != 0 {
		return c.usageFailed("nothing is positional")
	}
	if *daemon != "" {
		c.dialAddress(*daemon)
	} else if !c.dial(*stateDir) {
		return exitFailure
	}
	req := &agentreplv1.RollOutLandingRequest{}
	if *deploy != "" {
		req.Deploy = &agentreplv1.DeployLedger{Ledger: *deploy}
	}
	resp, err := c.client.RollOutLanding(c.ctx, connect.NewRequest(req))
	return answerDescribed(c, resp, err, func(msg *agentreplv1.RollOutLandingResponse) (string, error) {
		return describeRollOutRefusal(*deploy, msg.GetError())
	})
}

func runtimeHealth(c *cliCall, args []string) int {
	fs, stateDir := c.flags()
	if _, ok := c.parse(fs, args); !ok || !c.dial(*stateDir) {
		return exitFailure
	}
	resp, err := c.client.DaemonHealth(c.ctx, connect.NewRequest(&agentreplv1.DaemonHealthRequest{}))
	if err != nil {
		c.failed("the daemon failed the call: %v", err)
		return exitFailure
	}
	text, err := protojson.MarshalOptions{Multiline: true}.Marshal(resp.Msg)
	if err != nil {
		c.failed("render the answer: %v", err)
		return exitFailure
	}
	fmt.Fprintln(c.out, string(text))
	return exitSuccess
}
