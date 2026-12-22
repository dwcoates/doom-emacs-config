package main

import (
	"bytes"
	"context"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"

	"connectrpc.com/connect"

	zettelv1 "zettel/proto/zettel/v1"
)

// fakeDeployCaller answers the verb's one rpc with a scripted response.
type fakeDeployCaller struct {
	address string
	forced  []bool
	resp    *zettelv1.DeployResponse
	err     error
}

func (f *fakeDeployCaller) Deploy(_ context.Context, req *connect.Request[zettelv1.DeployRequest]) (*connect.Response[zettelv1.DeployResponse], error) {
	f.forced = append(f.forced, req.Msg.GetForce())
	if f.err != nil {
		return nil, f.err
	}
	return connect.NewResponse(f.resp), nil
}

// verbFixture is a state root with a daemon.addr, and the fake it dials.
type verbFixture struct {
	stateDir string
	caller   *fakeDeployCaller
	out      bytes.Buffer
	errOut   bytes.Buffer
}

func newVerbFixture(t *testing.T, addr string, resp *zettelv1.DeployResponse, err error) *verbFixture {
	t.Helper()
	f := &verbFixture{stateDir: t.TempDir(), caller: &fakeDeployCaller{resp: resp, err: err}}
	if addr != "" {
		if werr := os.WriteFile(filepath.Join(f.stateDir, "daemon.addr"), []byte(addr), 0o644); werr != nil {
			t.Fatalf("write daemon.addr: %v", werr)
		}
	}
	return f
}

func (f *verbFixture) run(args ...string) int {
	dial := func(address string) deployCaller {
		f.caller.address = address
		return f.caller
	}
	return runDeployVerb(context.Background(), append([]string{"-state-dir", f.stateDir}, args...), dial, &f.out, &f.errOut)
}

func success(components ...*zettelv1.DeployComponentOutcome) *zettelv1.DeployResponse {
	return &zettelv1.DeployResponse{Result: &zettelv1.DeployResponse_Success{
		Success: &zettelv1.DeploySuccess{Components: components},
	}}
}

func refusal(e *zettelv1.DeployError) *zettelv1.DeployResponse {
	return &zettelv1.DeployResponse{Result: &zettelv1.DeployResponse_Error{Error: e}}
}

func TestTheDeployVerbAsksTheServingDaemon(t *testing.T) {
	tests := []struct {
		name      string
		args      []string
		wantForce bool
	}{
		{name: "unforced by default"},
		{name: "forced on request", args: []string{"-force"}, wantForce: true},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newVerbFixture(t, "127.0.0.1:4242\n", success(), nil)

			// Act
			code := f.run(tc.args...)

			// Assert
			if code != exitSuccess {
				t.Fatalf("exit = %d, stderr %q", code, f.errOut.String())
			}
			if f.caller.address != "127.0.0.1:4242" {
				t.Fatalf("dialed %q, want the advertised address", f.caller.address)
			}
			if len(f.caller.forced) != 1 || f.caller.forced[0] != tc.wantForce {
				t.Fatalf("forced = %v, want [%v]", f.caller.forced, tc.wantForce)
			}
		})
	}
}

func TestTheDeployVerbPrintsEveryDecision(t *testing.T) {
	tests := []struct {
		name    string
		outcome *zettelv1.DeployComponentOutcome
		want    string
	}{
		{name: "up to date", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_STORE, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_UpToDate{UpToDate: &zettelv1.DeployUpToDate{}}}, want: "store build=b up-to-date"},
		{name: "restarted", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_SIDECAR, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_Restarted{Restarted: &zettelv1.DeployServiceRestarted{}}}, want: "sidecar build=b restarted"},
		{name: "handing over", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_DAEMON, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_HandingOver{HandingOver: &zettelv1.DeployHandingOver{Workspaces: 3, Busy: 1}}},
			want: "daemon build=b handing-over workspaces=3 busy=1 forced=false"},
		{name: "restarting across a layout change", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_DAEMON, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_Restarting{Restarting: &zettelv1.DeployRestarting{
				RunningStateLayout: 7, FreshStateLayout: 8, Workspaces: 3, Busy: 1, Forced: true}}},
			want: "daemon build=b restarting layout=7→8 workspaces=3 busy=1 forced=true"},
		{name: "shims", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_SHIM, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_Shims{Shims: &zettelv1.DeployShimBounces{Bounces: []*zettelv1.DeployShimBounce{
				{Workspace: "w1", When: &zettelv1.DeployShimBounce_BouncedNow{BouncedNow: &zettelv1.DeployBouncedNow{}}},
				{Workspace: "w2", When: &zettelv1.DeployShimBounce_Registered{Registered: &zettelv1.DeployBounceRegistered{TurnInFlight: true, DetachedWork: 2}}},
			}}}}, want: "shim build=b shims w1:bounced-now(forced=false) w2:registered(turn=true,detached=2)"},
		{name: "reload pushed", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_ELISP, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_ReloadPushed{ReloadPushed: &zettelv1.DeployReloadPushed{Recipients: 1}}},
			want: "elisp build=b reload-pushed recipients=1"},
		{name: "deferred", outcome: &zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_WEBAPP, Build: "b",
			Outcome: &zettelv1.DeployComponentOutcome_DeferredToSuccessor{DeferredToSuccessor: &zettelv1.DeployDeferredToSuccessor{}}},
			want: "webapp build=b deferred-to-successor"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newVerbFixture(t, "127.0.0.1:1\n", success(tc.outcome), nil)

			// Act
			code := f.run()

			// Assert
			if code != exitSuccess || strings.TrimSpace(f.out.String()) != tc.want {
				t.Fatalf("exit %d, out %q, want %q", code, f.out.String(), tc.want)
			}
		})
	}
}

func TestTheDeployVerbFailsLoudly(t *testing.T) {
	tests := []struct {
		name     string
		addr     string
		args     []string
		resp     *zettelv1.DeployResponse
		err      error
		wantText string
	}{
		{name: "no daemon.addr", wantText: "no daemon is serving"},
		{name: "a daemon.addr naming no address", addr: "\n", wantText: "names no address"},
		{name: "a stray argument", addr: "127.0.0.1:1\n", args: []string{"now"}, wantText: "unexpected arguments"},
		{name: "a transport failure", addr: "127.0.0.1:1\n", err: errors.New("connection refused"), wantText: "connection refused"},
		{name: "a response with no arm", addr: "127.0.0.1:1\n", resp: &zettelv1.DeployResponse{}, wantText: "no result arm"},
		{name: "an outcome with no arm", addr: "127.0.0.1:1\n",
			resp: success(&zettelv1.DeployComponentOutcome{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_SHIM}), wantText: "no arm"},
		{name: "a build failure", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_BuildFailed{
			BuildFailed: &zettelv1.DeployBuildFailed{Step: "webapp", Detail: "error TS2322", Log: "/l"}}}), wantText: "the webapp build failed (output in /l):\nerror TS2322"},
		{name: "a build failure with no log", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_BuildFailed{
			BuildFailed: &zettelv1.DeployBuildFailed{Step: "launcher", Detail: "the staged launcher could not be hashed"}}}), wantText: "the launcher build failed:\nthe staged launcher could not be hashed"},
		{name: "already deploying", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_AlreadyDeploying{
			AlreadyDeploying: &zettelv1.DeployAlreadyDeploying{}}}), wantText: "already running"},
		{name: "already rolling out", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_AlreadyRollingOut{
			AlreadyRollingOut: &zettelv1.DeployAlreadyRollingOut{WaitingOn: []string{"w1"}}}}), wantText: "waiting on w1"},
		{name: "joining", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_Joining{
			Joining: &zettelv1.DeployJoining{}}}), wantText: "still joining"},
		{name: "a service restart failure", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_ServiceRestartFailed{
			ServiceRestartFailed: &zettelv1.DeployServiceRestartFailed{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_STORE, Detail: "socket never bound"}}}),
			wantText: "the store did not come back onto the fresh build: socket never bound"},
		{name: "an install failure", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{Cause: &zettelv1.DeployError_InstallFailed{
			InstallFailed: &zettelv1.DeployInstallFailed{Component: zettelv1.DeployComponent_DEPLOY_COMPONENT_DAEMON, Detail: "read-only"}}}),
			wantText: "the daemon build could not be installed: read-only"},
		{name: "a refusal with no cause", addr: "127.0.0.1:1\n", resp: refusal(&zettelv1.DeployError{}), wantText: "no cause arm"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newVerbFixture(t, tc.addr, tc.resp, tc.err)

			// Act
			code := f.run(tc.args...)

			// Assert
			if code != exitFailure {
				t.Fatalf("exit = %d, want %d", code, exitFailure)
			}
			if !strings.Contains(f.errOut.String(), tc.wantText) {
				t.Fatalf("stderr = %q, want it to contain %q", f.errOut.String(), tc.wantText)
			}
		})
	}
}
