package shimclient

import (
	"context"
	"errors"
	"fmt"
	"io"
	"net"
	"os"
	"os/exec"
	"path/filepath"
	"strings"
	"syscall"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"
	shimv1 "agentrepl/proto/shim/v1"

	"connectrpc.com/connect"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
)

// newBareClient builds a client with no process and no connection, for the
// pieces that need neither.
func newBareClient() *client {
	return newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
}

// TestOccupyRefusesASecondHolder asserts the occupancy guard admits one holder
// and names the current one in the refusal.
func TestOccupyRefusesASecondHolder(t *testing.T) {
	// Arrange.
	c := newBareClient()
	if _, err := c.Occupy("merge"); err != nil {
		t.Fatalf("first Occupy() error = %v", err)
	}

	// Act.
	_, err := c.Occupy("drain")

	// Assert.
	var occupied *OccupiedError
	if !errors.As(err, &occupied) {
		t.Fatalf("Occupy() error = %v, want *OccupiedError", err)
	}
	if occupied.Holder != "merge" || occupied.Requested != "drain" {
		t.Fatalf("refusal = %+v, want merge holding and drain refused", occupied)
	}
}

// TestOccupyAdmitsTheNextHolderAfterRelease asserts the release function frees
// the guard.
func TestOccupyAdmitsTheNextHolderAfterRelease(t *testing.T) {
	// Arrange.
	c := newBareClient()
	release, err := c.Occupy("merge")
	if err != nil {
		t.Fatalf("first Occupy() error = %v", err)
	}

	// Act.
	release()
	_, err = c.Occupy("drain")

	// Assert.
	if err != nil {
		t.Fatalf("Occupy() after release error = %v, want nil", err)
	}
}

// TestOccupyReleaseIsIdempotent asserts a doubled release cannot hand the
// guard away twice.
func TestOccupyReleaseIsIdempotent(t *testing.T) {
	// Arrange.
	c := newBareClient()
	release, err := c.Occupy("merge")
	if err != nil {
		t.Fatalf("Occupy() error = %v", err)
	}
	release()
	if _, err := c.Occupy("drain"); err != nil {
		t.Fatalf("second Occupy() error = %v", err)
	}

	// Act: the first holder's stale release must not evict the second.
	release()
	_, err = c.Occupy("rollout")

	// Assert.
	var occupied *OccupiedError
	if !errors.As(err, &occupied) {
		t.Fatalf("Occupy() error = %v, want *OccupiedError", err)
	}
	if occupied.Holder != "drain" {
		t.Fatalf("holder = %q, want \"drain\"", occupied.Holder)
	}
}

// TestOccupyRefusesAnEmptyHolder asserts an unnamed holder cannot take the
// guard.
func TestOccupyRefusesAnEmptyHolder(t *testing.T) {
	// Arrange.
	c := newBareClient()

	// Act.
	_, err := c.Occupy("")

	// Assert.
	var invalidErr *InvalidRequestError
	if !errors.As(err, &invalidErr) {
		t.Fatalf("Occupy(\"\") error = %v, want *InvalidRequestError", err)
	}
}

// TestKillReapsAndAttributes asserts a supervised stop is decoded, attributed,
// and never misread as a crash.
func TestKillReapsAndAttributes(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	record := sink.record(t)

	// Act.
	attr := KillAttribution{Actor: "workspace.kill", Reason: "user closed the workspace"}
	if err := client.Kill(context.Background(), attr); err != nil {
		t.Fatalf("Kill() error = %v", err)
	}

	// Assert.
	info := <-client.Exited()
	if info.PID != record.PID {
		t.Fatalf("exit pid = %d, want %d", info.PID, record.PID)
	}
	if info.Attribution == nil || info.Attribution.Actor != "workspace.kill" {
		t.Fatalf("attribution = %+v, want workspace.kill", info.Attribution)
	}
	if info.Signal != syscall.SIGTERM.String() {
		t.Fatalf("signal = %q, want %q", info.Signal, syscall.SIGTERM.String())
	}
}

// TestKillEscalatesToSigkill asserts a shim that ignores SIGTERM is killed
// after the bounded grace.
func TestKillEscalatesToSigkill(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIgnoreTerm)
	client := spawnReady(t, f, spec, WithKillGrace(50*time.Millisecond))
	_ = sink.record(t)

	// Act.
	if err := client.Kill(context.Background(), KillAttribution{Actor: "drain", Reason: "shutdown"}); err != nil {
		t.Fatalf("Kill() error = %v", err)
	}

	// Assert.
	info := <-client.Exited()
	if info.Signal != syscall.SIGKILL.String() {
		t.Fatalf("signal = %q, want %q", info.Signal, syscall.SIGKILL.String())
	}
}

// TestKillFinalCloseOfExited asserts Exited yields exactly one record and then
// closes.
func TestKillFinalCloseOfExited(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, _ := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	if err := client.Kill(context.Background(), KillAttribution{Actor: "test", Reason: "one record"}); err != nil {
		t.Fatalf("Kill() error = %v", err)
	}
	<-client.Exited()

	// Act.
	_, open := <-client.Exited()

	// Assert.
	if open {
		t.Fatal("Exited() yielded a second record; it must close after one")
	}
}

// TestCrashPublishesDeadWithoutAttribution asserts a death nobody asked for is
// reported as a crash, with the stderr ring as evidence.
func TestCrashPublishesDeadWithoutAttribution(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	record := sink.record(t)

	// Act: the shim dies on its own.
	if err := syscall.Kill(record.PID, syscall.SIGKILL); err != nil {
		t.Fatalf("kill the child: %v", err)
	}

	// Assert.
	info := <-client.Exited()
	if info.Attribution != nil {
		t.Fatalf("attribution = %+v, want nil for a crash", info.Attribution)
	}
}

// TestRedialStopsOnDeath asserts the link goes dead and the connectivity feed
// ends when the process is gone — the evidence decides, never a retry count.
func TestRedialStopsOnDeath(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	record := sink.record(t)
	if got := collectStates(t, client, 2); got[0] != LinkDialing || got[1] != LinkConnected {
		t.Fatalf("states = %v, want dialing then connected", got)
	}

	// Act.
	if err := syscall.Kill(record.PID, syscall.SIGKILL); err != nil {
		t.Fatalf("kill the child: %v", err)
	}

	// Assert.
	if got := collectStates(t, client, 1); got[0] != LinkDead {
		t.Fatalf("state = %v, want dead", got[0])
	}
	select {
	case _, open := <-client.Connectivity():
		if open {
			t.Fatal("a state arrived after dead; redialing did not stop")
		}
	case <-time.After(10 * time.Second):
		t.Fatal("the connectivity feed did not close after dead")
	}
}

// TestRedialAfterDroppedConnection asserts a broken link to a STILL-RUNNING
// shim is redialed, and the transitions say so.
func TestRedialAfterDroppedConnection(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, _ := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	if got := collectStates(t, client, 2); got[0] != LinkDialing || got[1] != LinkConnected {
		t.Fatalf("states = %v, want dialing then connected", got)
	}

	// Act: the producer ends the session stream while the process lives on.
	f.dropSessions()
	waitForSessionOpen(t, f)
	f.push(healthyUpdate())

	// Assert.
	got := collectStates(t, client, 2)
	if got[0] != LinkRedialing || got[1] != LinkConnected {
		t.Fatalf("states = %v, want redialing then connected", got)
	}
}

// TestDetachLeavesTheProcessRunning asserts the handover's transfer: the
// client stops supervising and the shim keeps serving.
func TestDetachLeavesTheProcessRunning(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	record := sink.record(t)

	// Act.
	client.Detach()

	// Assert.
	if !alive(record.PID) {
		t.Fatalf("pid %d is gone; Detach must leave the process running", record.PID)
	}
	if err := client.Kill(context.Background(), KillAttribution{Actor: "test", Reason: "after detach"}); !errors.Is(err, ErrDetached) {
		t.Fatalf("Kill() after Detach error = %v, want ErrDetached", err)
	}
	_ = syscall.Kill(record.PID, syscall.SIGKILL)
}

// TestDetachEndsTheConnectivityFeed asserts a detached client publishes no
// further link states.
func TestDetachEndsTheConnectivityFeed(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	record := sink.record(t)
	_ = collectStates(t, client, 2)

	// Act.
	client.Detach()

	// Assert.
	select {
	case _, open := <-client.Connectivity():
		if open {
			t.Fatal("a state arrived after Detach")
		}
	case <-time.After(10 * time.Second):
		t.Fatal("the connectivity feed did not close after Detach")
	}
	_ = syscall.Kill(record.PID, syscall.SIGKILL)
}

// TestUnaryVerbReachesTheShim asserts a valid request is forwarded 1:1.
func TestUnaryVerbReachesTheShim(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.StartTurn(context.Background(), validStartTurnRequest())

	// Assert.
	if err != nil {
		t.Fatalf("StartTurn() error = %v", err)
	}
	if got := f.count("StartTurn"); got != 1 {
		t.Fatalf("StartTurn calls = %d, want 1", got)
	}
}

// TestReviseResponseReachesTheShim asserts the revision verb dials the shim
// like every other unary verb.
func TestReviseResponseReachesTheShim(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.ReviseResponse(context.Background(), validReviseResponseRequest())

	// Assert.
	if err != nil {
		t.Fatalf("ReviseResponse() error = %v", err)
	}
	if got := f.count("ReviseResponse"); got != 1 {
		t.Fatalf("ReviseResponse calls = %d, want 1", got)
	}
}

// TestResolvePeerDeliveryReachesTheShim asserts the delivery lookup dials the
// shim like every other unary verb.
func TestResolvePeerDeliveryReachesTheShim(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.ResolvePeerDelivery(context.Background(), &shimv1.ResolvePeerDeliveryRequest{
		DeliveryId: &conversationv1.PeerDeliveryId{Value: "m-1"},
	})

	// Assert.
	if err != nil {
		t.Fatalf("ResolvePeerDelivery() error = %v", err)
	}
	if got := f.count("ResolvePeerDelivery"); got != 1 {
		t.Fatalf("ResolvePeerDelivery calls = %d, want 1", got)
	}
}

// TestResolveVendorTaskReachesTheShim asserts the task lookup dials the shim
// like every other unary verb.
func TestResolveVendorTaskReachesTheShim(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.ResolveVendorTask(context.Background(), &shimv1.ResolveVendorTaskRequest{
		Session: &conversationv1.AgentId{Value: "agent-main"}, VendorTaskId: "a47cd",
	})

	// Assert.
	if err != nil {
		t.Fatalf("ResolveVendorTask() error = %v", err)
	}
	if got := f.count("ResolveVendorTask"); got != 1 {
		t.Fatalf("ResolveVendorTask calls = %d, want 1", got)
	}
}

// TestInvalidRequestNeverReachesTheShim asserts base-function validation
// refuses before the wire.
func TestInvalidRequestNeverReachesTheShim(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.StartTurn(context.Background(), &shimv1.StartTurnRequest{})

	// Assert.
	var invalidErr *InvalidRequestError
	if !errors.As(err, &invalidErr) {
		t.Fatalf("StartTurn() error = %v, want *InvalidRequestError", err)
	}
	if got := f.count("StartTurn"); got != 0 {
		t.Fatalf("StartTurn calls = %d, want 0", got)
	}
}

// TestRefusedStreamOpenIsAnError asserts a refused watch is an ERROR from the
// call, never a stream that fails later.
func TestRefusedStreamOpenIsAnError(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.watchAgentRefusal = connect.NewError(connect.CodeFailedPrecondition, errors.New("no such agent"))
	client := adoptReady(t, f, dir, uds)

	// Act.
	stream, err := client.WatchAgent(context.Background(), tailOnlyWatch())

	// Assert.
	var refused *StreamOpenError
	if !errors.As(err, &refused) {
		t.Fatalf("WatchAgent() error = %v, want *StreamOpenError", err)
	}
	if stream != nil {
		t.Fatal("WatchAgent() returned a stream alongside the refusal")
	}
}

// TestStreamRecvEOFOnlyOnProducerEnd asserts Recv reports io.EOF exactly when
// the producer ended the stream, leaving the meaning to the consumer.
func TestStreamRecvEOFOnlyOnProducerEnd(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.watchAgentFrames = []*shimv1.WatchAgentResponse{{
		Frame: &shimv1.WatchAgentResponse_Page{Page: &conversationv1.HistoryPage{}},
	}}
	client := adoptReady(t, f, dir, uds)
	stream, err := client.WatchAgent(context.Background(), tailOnlyWatch())
	if err != nil {
		t.Fatalf("WatchAgent() error = %v", err)
	}
	t.Cleanup(stream.Close)

	// Act.
	if _, err := stream.Recv(); err != nil {
		t.Fatalf("first Recv() error = %v, want the opening page", err)
	}
	_, err = stream.Recv()

	// Assert.
	if !errors.Is(err, io.EOF) {
		t.Fatalf("second Recv() error = %v, want io.EOF", err)
	}
}

// TestWatchBashValidatesItsHandle asserts the bash watch's own argument is
// validated like every request body.
func TestWatchBashValidatesItsHandle(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	// Act.
	_, err := client.WatchBash(context.Background(), &conversationv1.DetachedWorkId{})

	// Assert.
	var invalidErr *InvalidRequestError
	if !errors.As(err, &invalidErr) {
		t.Fatalf("WatchBash() error = %v, want *InvalidRequestError", err)
	}
	if got := f.count("WatchBash"); got != 0 {
		t.Fatalf("WatchBash calls = %d, want 0", got)
	}
}

// TestSessionStreamRaisesOnAnUnsetPush asserts an unset non-optional field on
// a pushed frame is raised loudly rather than folded into a zero value.
func TestSessionStreamRaisesOnAnUnsetPush(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds)

	type opened struct {
		stream Stream[*shimv1.WatchSessionResponse]
		err    error
	}
	done := make(chan opened, 1)
	go func() {
		s, err := client.WatchSession(context.Background())
		done <- opened{stream: s, err: err}
	}()
	waitForSessionOpen(t, f)
	f.push(healthyUpdate())
	r := <-done
	if r.err != nil {
		t.Fatalf("WatchSession() error = %v", r.err)
	}
	t.Cleanup(r.stream.Close)
	if _, err := r.stream.Recv(); err != nil {
		t.Fatalf("first Recv() error = %v, want the opening frame", err)
	}

	// Act: an update-less frame is illegal on this stream.
	f.push(nil)
	_, err := r.stream.Recv()

	// Assert.
	var invalidErr *InvalidRequestError
	if !errors.As(err, &invalidErr) {
		t.Fatalf("Recv() error = %v, want *InvalidRequestError", err)
	}
}

// TestAdoptedDeathIsWitnessedByTheWorkspaceLock asserts an adopted shim — one
// with no child process to reap — is declared dead only on EVIDENCE: the
// socket is gone AND the workspace lock reads free.
func TestAdoptedDeathIsWitnessedByTheWorkspaceLock(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	client := adoptReady(t, f, dir, uds, WithLockProbe(func(string) (bool, error) { return true, nil }))
	if got := collectStates(t, client, 2); got[0] != LinkDialing || got[1] != LinkConnected {
		t.Fatalf("states = %v, want dialing then connected", got)
	}

	// Act: the shim's socket goes away under a client that never spawned it.
	f.stop()

	// Assert.
	got := collectStates(t, client, 2)
	if got[0] != LinkRedialing || got[1] != LinkDead {
		t.Fatalf("states = %v, want redialing then dead", got)
	}
	info := <-client.Exited()
	if info.Attribution != nil {
		t.Fatalf("attribution = %+v, want nil: nobody asked for this stop", info.Attribution)
	}
}

// TestAdoptedDeathIsNotConcludedWhileTheLockIsHeld asserts a held lock is not
// death: the client keeps redialing.
func TestAdoptedDeathIsNotConcludedWhileTheLockIsHeld(t *testing.T) {
	// Arrange.
	c := newBareClient()
	c.lockProbe = func(ids.WorkspaceID) (bool, error) { return false, nil }

	// Act.
	witnessed := c.witnessAdoptedDeath(syscall.ECONNREFUSED)

	// Assert.
	if witnessed {
		t.Fatal("witnessAdoptedDeath() = true while the lock is held")
	}
}

// TestAdoptedDeathIsNotConcludedFromAnUnreadableLock asserts a probe that
// could not tell is never read as death.
func TestAdoptedDeathIsNotConcludedFromAnUnreadableLock(t *testing.T) {
	// Arrange.
	c := newBareClient()
	c.lockProbe = func(ids.WorkspaceID) (bool, error) { return false, errors.New("permission denied") }

	// Act.
	witnessed := c.witnessAdoptedDeath(syscall.ECONNREFUSED)

	// Assert.
	if witnessed {
		t.Fatal("witnessAdoptedDeath() = true from a probe that could not tell")
	}
}

// TestAdoptedDeathNeedsTheSocketToBeGone asserts a link break that is not the
// socket disappearing is never death, however free the lock reads.
func TestAdoptedDeathNeedsTheSocketToBeGone(t *testing.T) {
	// Arrange.
	c := newBareClient()
	c.lockProbe = func(ids.WorkspaceID) (bool, error) { return true, nil }

	// Act.
	witnessed := c.witnessAdoptedDeath(io.ErrUnexpectedEOF)

	// Assert.
	if witnessed {
		t.Fatal("witnessAdoptedDeath() = true without the socket being gone")
	}
}

// TestSpawnedClientNeverWitnessesDeathFromTheLock asserts a SPAWNED shim's
// death comes from its exit, never from a lock probe: the reaper is the only
// authority when a child exists.
func TestSpawnedClientNeverWitnessesDeathFromTheLock(t *testing.T) {
	// Arrange.
	c := newBareClient()
	c.lockProbe = func(ids.WorkspaceID) (bool, error) { return true, nil }
	c.cmd = &exec.Cmd{}

	// Act.
	witnessed := c.witnessAdoptedDeath(syscall.ECONNREFUSED)

	// Assert.
	if witnessed {
		t.Fatal("witnessAdoptedDeath() = true for a spawned shim")
	}
}

// TestKillOnlyEverSignalsOurOwnChild asserts a kill can reach the supervised
// child's group and NOTHING else: a live child dies, a child that is already
// reaped is success with no failure recorded, and a pid the client never owned
// is refused loudly without a signal leaving the daemon.
func TestKillOnlyEverSignalsOurOwnChild(t *testing.T) {
	tests := []struct {
		name string
		// arrange yields the kill under test and, when the case has one, a
		// witness asserted after the kill returned.
		arrange func(t *testing.T) (kill func() error, witness func(t *testing.T))
		wantErr error
	}{
		{
			name: "a live child is killed",
			arrange: func(t *testing.T) (func() error, func(*testing.T)) {
				dir := shortDir(t)
				f, uds := startFakeShim(t, dir)
				spec, sink := newTestSpec(t, dir, uds, helperIdle)
				c := spawnReady(t, f, spec)
				record := sink.record(t)
				kill := func() error {
					return c.Kill(context.Background(), KillAttribution{Actor: "test", Reason: "live child"})
				}
				return kill, func(t *testing.T) {
					info := <-c.Exited()
					if info.PID != record.PID {
						t.Fatalf("exit pid = %d, want %d", info.PID, record.PID)
					}
				}
			},
		},
		{
			name: "an already reaped child is success",
			arrange: func(t *testing.T) (func() error, func(*testing.T)) {
				dir := shortDir(t)
				f, uds := startFakeShim(t, dir)
				spec, sink := newTestSpec(t, dir, uds, helperIdle)
				c := spawnReady(t, f, spec)
				record := sink.record(t)
				if err := syscall.Kill(record.PID, syscall.SIGKILL); err != nil {
					t.Fatalf("external SIGKILL: %v", err)
				}
				<-c.Exited()
				kill := func() error {
					return c.Kill(context.Background(), KillAttribution{Actor: "test", Reason: "already gone"})
				}
				return kill, nil
			},
		},
		{
			name: "a pid we never owned is refused",
			arrange: func(t *testing.T) (func() error, func(*testing.T)) {
				stranger := exec.Command("/bin/sh", "-c", "sleep 30")
				stranger.SysProcAttr = &syscall.SysProcAttr{Setpgid: true}
				if err := stranger.Start(); err != nil {
					t.Fatalf("start the stranger: %v", err)
				}
				t.Cleanup(func() {
					_ = syscall.Kill(-stranger.Process.Pid, syscall.SIGKILL)
					_ = stranger.Wait()
				})

				// A child of our own, so the client holds a real handle whose
				// pid is NOT the pgid it was asked to signal.
				ours := exec.Command("/bin/sh", "-c", "sleep 30")
				ours.SysProcAttr = &syscall.SysProcAttr{Setpgid: true}
				if err := ours.Start(); err != nil {
					t.Fatalf("start our own child: %v", err)
				}
				t.Cleanup(func() {
					_ = syscall.Kill(-ours.Process.Pid, syscall.SIGKILL)
					_ = ours.Wait()
				})

				c := newBareClient()
				c.cmd = ours
				c.pid = ours.Process.Pid
				c.pgid = stranger.Process.Pid

				kill := func() error {
					return c.Kill(context.Background(), KillAttribution{Actor: "test", Reason: "not ours", Force: true})
				}
				return kill, func(t *testing.T) {
					if err := syscall.Kill(stranger.Process.Pid, 0); err != nil {
						t.Fatalf("the stranger was signaled: probe error = %v", err)
					}
				}
			},
			wantErr: ErrNoProcess,
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			kill, witness := tc.arrange(t)

			// Act.
			err := kill()

			// Assert.
			if !errors.Is(err, tc.wantErr) {
				t.Fatalf("Kill() error = %v, want %v", err, tc.wantErr)
			}
			if witness != nil {
				witness(t)
			}
		})
	}
}

// TestGracefulKillLeavesAHealthyShimUnescalated asserts the ordinary case the
// grace exists for: a shim that answers SIGTERM inside the grace is never
// SIGKILLed, even when the caller holds only the bound a graceful stop is
// promised — GracefulKillBound itself.
func TestGracefulKillLeavesAHealthyShimUnescalated(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, _ := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	ctx, cancel := context.WithTimeout(context.Background(), GracefulKillBound)
	defer cancel()

	// Act.
	if err := client.Kill(ctx, KillAttribution{Actor: "drain", Reason: "idle sweep"}); err != nil {
		t.Fatalf("Kill() error = %v", err)
	}

	// Assert.
	info := <-client.Exited()
	if info.Signal != syscall.SIGTERM.String() {
		t.Fatalf("signal = %q, want %q: a shim that left on SIGTERM must never be escalated", info.Signal, syscall.SIGTERM.String())
	}
}

// TestGracefulKillEscalatesInsideTheCallersStandBound asserts the nesting the
// stand bound promises: a shim that ignores SIGTERM is SIGKILLed and REPORTED
// as stopped, on a caller holding drain.DefaultStandBound's own budget for the
// process stop — GracefulKillBound. The two used to be the same 5s, so the
// caller gave up at the exact instant the escalation fired and read a shim it
// was still stopping as leaked.
func TestGracefulKillEscalatesInsideTheCallersStandBound(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIgnoreTerm)
	client := spawnReady(t, f, spec)
	// THE RECORD IS THE DISPOSITION'S RECEIPT: the helper installs its SIGTERM
	// ignore before it writes, so a parent that has read it knows the ignore is
	// already in place and the SIGTERM below cannot win a race against it.
	_ = sink.record(t)
	ctx, cancel := context.WithTimeout(context.Background(), GracefulKillBound)
	defer cancel()

	// Act.
	err := client.Kill(ctx, KillAttribution{Actor: "drain", Reason: "idle sweep"})

	// Assert.
	if err != nil {
		t.Fatalf("Kill() error = %v, want nil: the escalation must land inside the caller's bound", err)
	}
	info := <-client.Exited()
	if info.Signal != syscall.SIGKILL.String() {
		t.Fatalf("signal = %q, want %q", info.Signal, syscall.SIGKILL.String())
	}
}

// TestKillAnswersItsCallerWhenTheContextEndsInsideTheGrace asserts the one
// thing that is cancellable and the one thing that is not: a caller whose bound
// expires mid-grace is answered at once, with the expiry named, AND the process
// is still SIGKILLed and still reaped. Kill took no context at all before this,
// so the caller sat through the whole grace whatever its budget said.
func TestKillAnswersItsCallerWhenTheContextEndsInsideTheGrace(t *testing.T) {
	// Arrange. The grace is far longer than the caller's bound, so an answer
	// that arrives promptly can only have come from the context.
	const grace = 30 * time.Second
	const callerBound = 50 * time.Millisecond
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, sink := newTestSpec(t, dir, uds, helperIgnoreTerm)
	client := spawnReady(t, f, spec, WithKillGrace(grace))
	// See the receipt note above: the ignore is in place once the record is.
	_ = sink.record(t)
	ctx, cancel := context.WithTimeout(context.Background(), callerBound)
	defer cancel()

	// Act.
	started := time.Now()
	err := client.Kill(ctx, KillAttribution{Actor: "drain", Reason: "idle sweep"})
	answered := time.Since(started)

	// Assert.
	if !errors.Is(err, context.DeadlineExceeded) {
		t.Fatalf("Kill() error = %v, want a context.DeadlineExceeded", err)
	}
	if !errors.Is(err, ErrSIGKILLed) {
		t.Fatalf("Kill() error = %v, want ErrSIGKILLed: the SIGKILL has gone out, so the shim is gone", err)
	}
	if answered >= grace {
		t.Fatalf("Kill() answered after %v; it must answer on the caller's %v bound, not the grace", answered, callerBound)
	}
	// THE REAP IS NOT CANCELLABLE. The wait ended; the wait status is still
	// collected, or the daemon accumulates a zombie per abandoned kill.
	info := <-client.Exited()
	if info.Signal != syscall.SIGKILL.String() {
		t.Fatalf("signal = %q, want %q: the escalation must go out even when the caller has stopped waiting", info.Signal, syscall.SIGKILL.String())
	}
}

// TestFaultKindNamesEveryArm asserts the one spelling of the SessionFault arm
// names covers each arm and never drops an unrecognized one.
func TestFaultKindNamesEveryArm(t *testing.T) {
	tests := []struct {
		name  string
		fault *conversationv1.SessionFault
		want  string
	}{
		{"store", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_StoreUnreachable{}}, "store_unreachable"},
		{"converter", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_ConverterDefect{}}, "converter_defect"},
		{"log sink", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_LogSinkPoisoned{}}, "log_sink_poisoned"},
		{"keepalive", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_KeepaliveFailed{}}, "keepalive_failed"},
		{"vendor query", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_VendorQueryFailed{}}, "vendor_query_failed"},
		{"network unreachable", &conversationv1.SessionFault{Kind: &conversationv1.SessionFault_NetworkUnreachable{}}, "network_unreachable"},
		{"no arm set", &conversationv1.SessionFault{}, "unclassified"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange, Act.
			got := FaultKind(tt.fault)

			// Assert.
			if got != tt.want {
				t.Fatalf("FaultKind() = %q, want %q", got, tt.want)
			}
		})
	}
}

// TestFaultKindsJoinsEveryFault asserts the kind list and the fault count
// always agree, so a record's fault_kinds never under-reports what the shim
// is standing on.
func TestFaultKindsJoinsEveryFault(t *testing.T) {
	// Arrange.
	faults := []*conversationv1.SessionFault{
		{Kind: &conversationv1.SessionFault_StoreUnreachable{}},
		{},
		{Kind: &conversationv1.SessionFault_KeepaliveFailed{}},
	}

	// Act.
	got := FaultKinds(faults)

	// Assert.
	if want := "store_unreachable,unclassified,keepalive_failed"; got != want {
		t.Fatalf("FaultKinds() = %q, want %q", got, want)
	}
}

// TestFaultKindsOfNoFaultsIsEmpty asserts the empty case is an empty string
// rather than a stray separator.
func TestFaultKindsOfNoFaultsIsEmpty(t *testing.T) {
	// Arrange, Act.
	got := FaultKinds(nil)

	// Assert.
	if got != "" {
		t.Fatalf("FaultKinds(nil) = %q, want the empty string", got)
	}
}

// TestStandingDownIsFalseUntilAKillSessionIsAsked pins the latch's resting
// state: nothing has been asked of a fresh client, so nothing it does may be
// read as this daemon's own teardown.
func TestStandingDownIsFalseUntilAKillSessionIsAsked(t *testing.T) {
	// Arrange.
	c := newBareClient()

	// Act.
	got := c.StandingDown()

	// Assert.
	if got {
		t.Fatal("a client nobody has asked to stand down reports StandingDown() = true")
	}
}

// TestPublishExitRecordsAnAskedForCleanExitAsOrderly covers the exit route with
// NO attribution: the shim ends its own process when it answers KillSession, so
// every graceful stand-down in this daemon reaches the exit with nothing having
// called Kill. Recorded as a death, an orderly relaunch bounce cost the
// realtest sweep an ERROR for a teardown the daemon itself ordered.
func TestPublishExitRecordsAnAskedForCleanExitAsOrderly(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.standDown.Store(true)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: 0})

	// Assert.
	if hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("a clean exit inside an asked-for stand-down was recorded as a death")
	}
	if !hasRecordAt(log, "info", "daemon.shimclient.exit") {
		t.Fatal("the orderly stand-down exit was not recorded at all")
	}
}

// TestPublishExitRecordsAnUnaskedCleanExitAsADeath is the other half of the
// distinction: a shim that exits with nobody having asked it to is gone for a
// reason this daemon does not know, whatever its exit code.
func TestPublishExitRecordsAnUnaskedCleanExitAsADeath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: 0})

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an exit nobody asked for was not recorded as a death")
	}
}

// TestPublishExitRecordsAnAskedForNonzeroExitAsADeath pins that the ASK alone
// never quiets an exit: a stood-down shim that leaves nonzero failed on its way
// out, and the failure is the whole of what the log is for.
func TestPublishExitRecordsAnAskedForNonzeroExitAsADeath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.standDown.Store(true)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: 3})

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("a nonzero exit inside a stand-down was not recorded as a death")
	}
}

// TestPublishExitRecordsAnAskedForSignalledExitAsADeath is the same rule for
// the other way an exit is not clean: a shim asked to stand down gracefully and
// then SIGKILLed did not do what it was asked.
func TestPublishExitRecordsAnAskedForSignalledExitAsADeath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.standDown.Store(true)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: 0, Signal: "killed"})

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("a signalled exit inside a stand-down was not recorded as a death")
	}
}

// hasRecordAt answers whether the test logger holds a record at one level for
// one operation.
func hasRecordAt(log *dlog.TestLogger, level, operation string) bool {
	_, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: level, Operation: operation})
	return ok
}

// TestKillArmsTheStandDownLatchBeforeTheProcessIsEnded pins the invariant the
// forget path needed: a kill is a teardown THIS DAEMON ordered, so the latch
// every consumer reads is armed by the process kill and not only by the
// KillSession rpc. Forget stands a live session down through `Fleet.Stop`,
// which calls Kill, and an adopted workspace forgotten that way recorded an
// `daemon.shimclient.exit` ERROR for a departure the daemon itself asked for.
//
// Every shape Kill can meet is a row, because each of them is still an ask.
func TestKillArmsTheStandDownLatchBeforeTheProcessIsEnded(t *testing.T) {
	tests := []struct {
		name  string
		build func(t *testing.T) *client
	}{
		{
			name: "a spawned client whose process is already gone",
			build: func(t *testing.T) *client {
				c := newBareClient()
				c.mu.Lock()
				c.exited = true
				c.mu.Unlock()
				return c
			},
		},
		{
			name: "a spawned client with no process group to signal",
			build: func(t *testing.T) *client {
				c := newBareClient()
				c.cmd = &exec.Cmd{}
				return c
			},
		},
		{
			name: "an adopted client whose socket is already gone",
			build: func(t *testing.T) *client {
				return newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"),
					filepath.Join(shortDir(t), "absent.sock"), defaultBackoff, nil, nil)
			},
		},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			c := tc.build(t)

			// Act.
			_ = c.Kill(context.Background(), KillAttribution{
				Actor: "workspace.stop", Reason: "the workspace was forgotten", Force: true,
			})

			// Assert.
			if !c.StandingDown() {
				t.Fatal("Kill left the stand-down latch unarmed; the departure it ordered will read as unasked")
			}
		})
	}
}

// TestKillOfADetachedClientArmsNoStandDown is the one shape that is NOT an ask.
// A handover left the process running and this client no longer supervises it,
// so the kill is refused and nothing about that process was ordered by us.
func TestKillOfADetachedClientArmsNoStandDown(t *testing.T) {
	// Arrange.
	c := newBareClient()
	c.Detach()

	// Act.
	err := c.Kill(context.Background(), KillAttribution{Actor: "workspace.stop", Reason: "forgotten"})

	// Assert.
	if !errors.Is(err, ErrDetached) {
		t.Fatalf("Kill() error = %v, want ErrDetached", err)
	}
	if c.StandingDown() {
		t.Fatal("a refused kill of a detached client armed the stand-down latch")
	}
}

// TestAnAdoptedShimsDepartureIsLoudOnlyWhenNobodyAskedForIt covers the record
// the realtest harvest failed on: forgetting a live ADOPTED workspace ends the
// very socket the redial ladder is dialing, and the witness recorded that as a
// shim that went missing. An unasked disappearance is unchanged.
func TestAnAdoptedShimsDepartureIsLoudOnlyWhenNobodyAskedForIt(t *testing.T) {
	tests := []struct {
		name      string
		standDown bool
		wantError bool
	}{
		{name: "the daemon asked this shim to go", standDown: true, wantError: false},
		{name: "nobody asked this shim to go", standDown: false, wantError: true},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff,
				func(ids.WorkspaceID) (bool, error) { return true, nil }, nil)
			c.standDown.Store(tc.standDown)

			// Act.
			witnessed := c.witnessAdoptedDeath(syscall.ECONNREFUSED)

			// Assert.
			if !witnessed {
				t.Fatal("witnessAdoptedDeath() = false with the socket gone and the lock free")
			}
			if got := hasRecordAt(log, "error", "daemon.shimclient.exit"); got != tc.wantError {
				t.Fatalf("an error record at daemon.shimclient.exit = %v, want %v", got, tc.wantError)
			}
		})
	}
}

// TestPublishExitRecordsAnInferredDepartureInsideAStandDownAsOrderly pins the
// half of that record that lives in publishExit. An adopted shim is not this
// daemon's child, so its exit carries the -1 SENTINEL rather than a wait
// status; read as a status it says "signalled death" about a shim that left
// exactly as asked.
func TestPublishExitRecordsAnInferredDepartureInsideAStandDownAsOrderly(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.standDown.Store(true)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	if hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an inferred departure inside an asked-for stand-down was recorded as a death")
	}
}

// TestPublishExitRecordsAnUnaskedInferredDepartureAsADeath is that rule's other
// half: a shim that vanished with nobody having asked it to is gone for a
// reason this daemon does not know, and no absence of a wait status quiets it.
func TestPublishExitRecordsAnUnaskedInferredDepartureAsADeath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an inferred departure nobody asked for was not recorded as a death")
	}
}

// TestTheRedialLadderEndsLoudlyOnlyWhenNobodyAskedForTheTeardown covers the
// other pair of records the harvest carried: two `daemon.shimclient.redial`
// WARNs for a stand-down the daemon ordered.
//
// THE LATCH IS RE-READ WHERE THE LADDER STOPS, and that is a different read
// from the gate at the top of the monitor loop. The break came first and the
// ask came after it, which is the ordering a forget produces: the shim link
// had already broken, the ladder was climbing against a held workspace lock,
// and the forget then stood the session down and freed that lock.
//
// ONE DEATH IS ONE ERROR (2026-10-06). The ladder ends here because the lock
// probe witnessed the adopted shim's death, so nobody asking for it makes the
// DEATH loud -- `daemon.shimclient.exit` at ERROR -- and the ladder's own end
// is that death's effect, never a second WARN.
func TestTheRedialLadderEndsLoudlyOnlyWhenNobodyAskedForTheTeardown(t *testing.T) {
	tests := []struct {
		name          string
		standDown     bool
		wantExitError bool
	}{
		{name: "the daemon asked while the ladder was climbing", standDown: true, wantExitError: false},
		{name: "nobody asked at all", standDown: false, wantExitError: true},
	}

	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange: the stream is already broken, and the lock probe is the
			// seam at which the teardown arrives — AFTER the top gate has been
			// passed, and freeing the very lock the ladder was waiting on.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"),
				backoff{Initial: time.Millisecond, Max: 2 * time.Millisecond, Factor: 1}, nil, nil)
			c.lockProbe = func(ids.WorkspaceID) (bool, error) {
				c.standDown.Store(tc.standDown)
				return true, nil
			}
			frames := make(chan *shimv1.WatchSessionResponse)
			errs := make(chan error, 1)
			errs <- io.ErrUnexpectedEOF

			// Act.
			runMonitorToCompletion(t, c, frames, errs)

			// Assert.
			if hasRecordSaying(log, "warn", "daemon.shimclient.redial", "redial stopped") {
				t.Fatalf("the ladder's end was recorded as a warn of its own: %+v", log.Records())
			}
			if got := hasRecordAt(log, "error", "daemon.shimclient.exit"); got != tc.wantExitError {
				t.Fatalf("an error record of the death = %v, want %v: %+v", got, tc.wantExitError, log.Records())
			}
		})
	}
}

// runMonitorToCompletion drives the liveness monitor until it returns, bounded
// so a monitor that never stops fails the test instead of hanging the package.
// The bound is a wide multiple of a run that costs two capped 2ms backoffs and
// one refused dial to a socket that does not exist.
func runMonitorToCompletion(t *testing.T, c *client, frames chan *shimv1.WatchSessionResponse, errs chan error) {
	t.Helper()

	done := make(chan struct{})
	go func() {
		defer close(done)
		c.monitor(&inertSessionStream{}, frames, errs)
	}()
	select {
	case <-done:
	case <-time.After(5 * time.Second):
		t.Fatal("the liveness monitor never returned")
	}
}

// inertSessionStream is a broken session stream: the monitor only ever closes
// it, because the break is delivered on the error channel beside it.
type inertSessionStream struct{}

func (s *inertSessionStream) Recv() (*shimv1.WatchSessionResponse, error) { return nil, io.EOF }
func (s *inertSessionStream) Close()                                      {}

// hasRecordSaying answers whether the test logger holds a record at one level
// for one operation whose message is exactly the one named.
func hasRecordSaying(log *dlog.TestLogger, level, operation, message string) bool {
	_, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: level, Operation: operation, Message: message})
	return ok
}

// ---- a call that died in a teardown this daemon ordered ----

// TestAUnaryCallInsideAnOrderedStandDownIsNotAFault covers every unary verb at
// once, because `unary` is the one body they all share. The latch is the
// shim's own record that this daemon asked it to end, so a call still in
// flight to that shim comes back unavailable for the plainest of reasons: the
// caller killed the peer. The call still FAILS -- the error is returned and
// wrapped so the caller can tell the two apart -- and only the record's level
// says which of the two happened.
//
// MEASURED, realtest run 2026-09-13T16:20:34. A deploy's SIGTERM landed inside
// the boot's own bring-up on three consecutive daemon generations; the drain
// force-stopped the workspace's shim and the in-flight StartSession answered
// `unavailable: unexpected EOF`, recorded as `daemon.shimclient.start_session:
// shim call failed` at ERROR nine milliseconds after the same process recorded
// its own `daemon.shimclient.standdown` at info.
func TestAUnaryCallInsideAnOrderedStandDownIsNotAFault(t *testing.T) {
	tests := []struct {
		name      string
		standDown bool
		wantLevel string
		wantWrap  bool
	}{
		{
			name:      "the daemon stood the shim down",
			standDown: true,
			wantLevel: "info",
			wantWrap:  true,
		},
		{
			name:      "nobody asked the shim to stand down",
			standDown: false,
			wantLevel: "error",
			wantWrap:  false,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a client whose socket nothing is listening on, so the
			// call fails at the transport exactly as a killed shim's does.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"),
				filepath.Join(t.TempDir(), "absent.sock"), defaultBackoff, nil, nil)
			if tt.standDown {
				c.standDown.Store(true)
			}
			req := &shimv1.StartSessionRequest{WorkspaceName: "parser-fix", Source: &shimv1.StartSessionRequest_Fresh{
				Fresh: &shimv1.StartSessionFresh{PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_Plan{Plan: &conversationv1.AgentPermissionModePlan{}},
				}},
			}}

			// Act.
			_, err := c.StartSession(context.Background(), req)

			// Assert.
			if err == nil {
				t.Fatal("the call answered success against a socket nothing is listening on")
			}
			if got := errors.Is(err, ErrStandDownOrdered); got != tt.wantWrap {
				t.Fatalf("errors.Is(err, ErrStandDownOrdered) = %v, want %v: %v", got, tt.wantWrap, err)
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.start_session") {
				t.Fatalf("no %q record for the failed call: %+v", tt.wantLevel, log.Records())
			}
			other := map[bool]string{true: "error", false: "info"}[tt.standDown]
			if hasRecordAt(log, other, "daemon.shimclient.start_session") {
				t.Fatalf("the failed call was ALSO recorded at %q: %+v", other, log.Records())
			}
			record, _ := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantLevel, Operation: "daemon.shimclient.start_session"})
			if _, named := record.Context["shim_pid"]; !named {
				t.Fatalf("the failed call's record names no shim pid: %+v", record)
			}
		})
	}
}

// TestStandDownArmsTheLatchForTheDaemonsOwnTeardown covers the ask that never
// reaches the shim. A KillSession that does not answer is escalated to a
// process stop by the daemon itself, and arming the latch is what lets the
// exit watcher, the redialer and the adopted-death witness read that departure
// as ordinary. A DETACHED client arms nothing: that process is the successor
// daemon's, so this one is ordering no teardown of it.
func TestStandDownArmsTheLatchForTheDaemonsOwnTeardown(t *testing.T) {
	tests := []struct {
		name      string
		detach    bool
		wantArmed bool
	}{
		{name: "this daemon is ordering the teardown", detach: false, wantArmed: true},
		{name: "the process belongs to the successor daemon", detach: true, wantArmed: false},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
			if tt.detach {
				c.Detach()
			}

			// Act.
			armed := c.StandDown()

			// Assert.
			if armed != tt.wantArmed {
				t.Fatalf("StandDown() = %v, want %v", armed, tt.wantArmed)
			}
			if c.StandingDown() != tt.wantArmed {
				t.Fatalf("StandingDown() = %v, want %v", c.StandingDown(), tt.wantArmed)
			}
		})
	}
}

// TestStandingDownReadsTheDaemonsLatchToo is the invariant the immediate
// shutdown needs: the question every consumer asks is whether THIS DAEMON
// ordered the departure, not whether this particular client was the one
// asked. A supervisor that has begun standing down is ending every shim it
// holds, including the clients no teardown walk can name.
func TestStandingDownReadsTheDaemonsLatchToo(t *testing.T) {
	// Arrange.
	c := newBareClient()
	daemon := false
	c.daemonStandDown = func() bool { return daemon }

	// Act.
	daemon = true

	// Assert.
	if !c.StandingDown() {
		t.Fatal("a client of a daemon that is standing down reports StandingDown() = false")
	}
}

// TestPublishExitRecordsADeparturenInsideTheDaemonsStandDownAsOrderly is the
// measured case: one shim ended up with two clients (the supervisor's spawn
// record and the fleet's adopted one) after a refused StartSession left it
// serving. The sweep armed the spawn record's own latch and recorded the exit
// at INFO; the adopted client, armed by nothing, recorded the very same
// departure as `daemon.shimclient.exit` ERROR "shim died".
func TestPublishExitRecordsADepartureInsideTheDaemonsStandDownAsOrderly(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.daemonStandDown = func() bool { return true }

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	if hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("a departure inside the daemon's own stand-down was recorded as a death")
	}
}

// TestPublishExitOutsideTheDaemonsStandDownStaysADeath is that rule's other
// half, and the reason the latch is read rather than assumed: a daemon that is
// NOT standing down has ordered nothing, so an inferred departure is still a
// shim that went missing.
func TestPublishExitOutsideTheDaemonsStandDownStaysADeath(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
	c.daemonStandDown = func() bool { return false }

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an inferred departure outside any stand-down was not recorded as a death")
	}
}

// ---- the daemon-wide latch on the adopted paths ----

// TestTheRedialLadderEndsAtDebugInsideTheDaemonsStandDown is the ladder's half
// of the measured shape: the client itself was never asked to stand down --
// nothing named it -- and the daemon's latch is the only thing that says the
// departure was ordered. Read only from the client's own latch, the ladder
// ended with `daemon.shimclient.redial` WARN "redial stopped" four times over
// one `UpdateShutdownSchedule{now}`.
func TestTheRedialLadderEndsAtDebugInsideTheDaemonsStandDown(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"),
		backoff{Initial: time.Millisecond, Max: 2 * time.Millisecond, Factor: 1},
		func(ids.WorkspaceID) (bool, error) { return true, nil },
		func() bool { return true })
	frames := make(chan *shimv1.WatchSessionResponse)
	errs := make(chan error, 1)
	errs <- io.ErrUnexpectedEOF

	// Act.
	runMonitorToCompletion(t, c, frames, errs)

	// Assert.
	if hasRecordAt(log, "warn", "daemon.shimclient.redial") {
		t.Fatal("the redial ladder warned inside a stand-down this daemon ordered")
	}
}

// TestTheRedialLadderStillWarnsOutsideAnyStandDown is that rule's other half:
// a daemon that ordered nothing still gets the loud record.
// TestTheRedialLadderEndedByAWitnessedDeathAttributesToIt pins the ladder's
// record when the death it witnessed ended it outside any stand-down: INFO,
// naming the death as its cause, beside the one ERROR the death writes.
func TestTheRedialLadderEndedByAWitnessedDeathAttributesToIt(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"),
		backoff{Initial: time.Millisecond, Max: 2 * time.Millisecond, Factor: 1},
		func(ids.WorkspaceID) (bool, error) { return true, nil },
		func() bool { return false })
	frames := make(chan *shimv1.WatchSessionResponse)
	errs := make(chan error, 1)
	errs <- io.ErrUnexpectedEOF

	// Act.
	runMonitorToCompletion(t, c, frames, errs)

	// Assert.
	if !hasRecordSaying(log, "info", "daemon.shimclient.redial", "the redial ladder ended because the shim died; the death is recorded by daemon.shimclient.exit") {
		t.Fatalf("the ladder's end was not attributed to the death: %+v", log.Records())
	}
}

// TestTheExitRecordStatesTheDaemonsLatchToo pins the FIELD, not the level: a
// reader of the measured log could see only `stand_down_asked: false`, which
// says nothing about the question that actually decided the level.
func TestTheExitRecordStatesTheDaemonsLatchToo(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil,
		func() bool { return true })

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	fields := recordFields(t, log, "daemon.shimclient.exit")
	if fields["daemon_stand_down"] != true {
		t.Fatalf("the exit record's daemon_stand_down = %v, want true", fields["daemon_stand_down"])
	}
}

// TestTheExitRecordStatesTheClientsOwnLatchSeparately is the other field, and
// the reason there are two: the adopted client of a shim the daemon ordered
// away was never itself asked, and a record that folded the two into one could
// not say so.
func TestTheExitRecordStatesTheClientsOwnLatchSeparately(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil,
		func() bool { return true })

	// Act.
	c.publishExit(ExitInfo{PID: 4242, Code: -1, Inferred: true})

	// Assert.
	fields := recordFields(t, log, "daemon.shimclient.exit")
	if fields["stand_down_asked"] != false {
		t.Fatalf("the exit record's stand_down_asked = %v, want false", fields["stand_down_asked"])
	}
}

// TestTheAdoptedWitnessReadsTheDaemonsLatch covers the witness itself: the
// socket is gone and the lock is free, and the daemon's own latch is what says
// the departure was ordered rather than suffered.
func TestTheAdoptedWitnessReadsTheDaemonsLatch(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff,
		func(ids.WorkspaceID) (bool, error) { return true, nil }, func() bool { return true })

	// Act.
	c.witnessAdoptedDeath(syscall.ECONNREFUSED)

	// Assert.
	if hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an adopted departure inside the daemon's own stand-down was recorded as a death")
	}
}

// TestAnUnaskedAdoptedDeathIsStillLoud is the invariant's floor: with no latch
// of either kind behind it, an adopted shim that went missing is a death.
func TestAnUnaskedAdoptedDeathIsStillLoud(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff,
		func(ids.WorkspaceID) (bool, error) { return true, nil }, func() bool { return false })

	// Act.
	c.witnessAdoptedDeath(syscall.ECONNREFUSED)

	// Assert.
	if !hasRecordAt(log, "error", "daemon.shimclient.exit") {
		t.Fatal("an adopted death nobody asked for was not recorded as a death")
	}
}

// recordFields returns the context of the last record at one operation.
func recordFields(t *testing.T, log *dlog.TestLogger, operation string) dlog.Context {
	t.Helper()

	for i := len(log.Records()) - 1; i >= 0; i-- {
		if r := log.Records()[i]; r.Operation == operation {
			return r.Context
		}
	}
	t.Fatalf("no record at %q", operation)
	return nil
}

// ---- a refused stream open ----

// TestARefusedStreamOpenIsRecordedAtTheLevelItsCodeMeans pins the record a
// refused WatchBash open writes. not_found and failed_precondition are a
// serving shim answering that it holds no such handle -- the session watcher
// rules on whether that was expected, and calls the ordinary case expected --
// so they are INFO here; a code that means the open itself failed stays ERROR.
// The error is returned in every case.
func TestARefusedStreamOpenIsRecordedAtTheLevelItsCodeMeans(t *testing.T) {
	tests := []struct {
		name      string
		code      connect.Code
		wantLevel string
		wrongLvl  string
	}{
		{name: "the store holds no rows for the run", code: connect.CodeNotFound, wantLevel: "info", wrongLvl: "error"},
		{name: "the shim has no such handle yet", code: connect.CodeFailedPrecondition, wantLevel: "info", wrongLvl: "error"},
		{name: "the shim failed the open", code: connect.CodeInternal, wantLevel: "error", wrongLvl: "info"},
		{name: "the store is unreachable", code: connect.CodeUnavailable, wantLevel: "info", wrongLvl: "error"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f, uds := startFakeShim(t, shortDir(t))
			f.watchBashRefusal = connect.NewError(tt.code, errors.New("the store holds no rows for shell run"))
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

			// Act.
			_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

			// Assert.
			var refusal *StreamOpenError
			if !errors.As(err, &refusal) {
				t.Fatalf("WatchBash() error = %v, want a *StreamOpenError", err)
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.watch_bash") {
				t.Fatalf("no %q record for the refused open: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.watch_bash") {
				t.Fatalf("the refused open was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
		})
	}
}

// TestAStoreOutageOpenIsClassifiedStoreUnreachable pins the classification
// the session watcher rules on: the shim's own unavailable answer is
// ErrStoreUnreachable, never a severing.
func TestAStoreOutageOpenIsClassifiedStoreUnreachable(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	f.watchBashRefusal = connect.NewError(connect.CodeUnavailable, errors.New("WatchBash(toolu_1): the store is unreachable"))
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

	// Assert.
	if !errors.Is(err, ErrStoreUnreachable) {
		t.Fatalf("WatchBash() error = %v, want ErrStoreUnreachable in its chain", err)
	}
}

// TestAnsweredStoreUnreachable pins that only the shim's WIRE answer is the
// store's outage: an unavailable this client made itself (a dial to a socket
// that is gone) is a transport failure.
func TestAnsweredStoreUnreachable(t *testing.T) {
	tests := []struct {
		name string
		err  error
		want bool
	}{
		{name: "a client-synthesized unavailable", err: connect.NewError(connect.CodeUnavailable, errors.New("dial unix: no such file")), want: false},
		{name: "another code", err: connect.NewError(connect.CodeInternal, errors.New("boom")), want: false},
		{name: "no connect error", err: errors.New("EOF"), want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := answeredStoreUnreachable(tt.err)

			// Assert.
			if got != tt.want {
				t.Fatalf("answeredStoreUnreachable(%v) = %v, want %v", tt.err, got, tt.want)
			}
		})
	}
}

// TestAStreamOpenItsCallerAbandonedIsRecordedAtInfo pins that an open whose own
// caller's context ended first -- the watcher closing, the daemon tearing down
// -- is not a shim refusal: it is recorded at INFO with the cause, never at
// ERROR, and the error is still returned.
func TestAStreamOpenItsCallerAbandonedIsRecordedAtInfo(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	f.watchBashRefusal = connect.NewError(connect.CodeInternal, errors.New("never reached"))
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
	ctx, cancel := context.WithCancel(context.Background())
	cancel()

	// Act.
	_, err := c.WatchBash(ctx, &conversationv1.DetachedWorkId{Value: "toolu_1"})

	// Assert.
	if err == nil {
		t.Fatalf("WatchBash() error = nil, want the abandoned open's error")
	}
	if hasRecordAt(log, "error", "daemon.shimclient.watch_bash") {
		t.Fatalf("the abandoned open was recorded at error: %+v", log.Records())
	}
	if !hasRecordAt(log, "info", "daemon.shimclient.watch_bash") {
		t.Fatalf("no info record for the abandoned open: %+v", log.Records())
	}
	if got := recordFields(t, log, "daemon.shimclient.watch_bash")["cause"]; got != context.Canceled.Error() {
		t.Fatalf("cause = %v, want %q", got, context.Canceled.Error())
	}
}

// TestAStreamOpenInsideAnOrderedStandDownIsNotARefusal pins that a stream open
// failing on a shim this daemon asked to stand down is ruled exactly as a
// unary call's failure is: recorded at INFO with both stand-down latches, never
// at ERROR, and returned as a *StreamOpenError wrapping ErrStandDownOrdered
// with the transport's error still in the chain. An open nobody stood down
// stays an ERROR refusal.
//
// MEASURED, deploy 2026-09-29T17:15:29: WatchAgent opens on six shims the
// successor's bounce had stood down came back "incomplete envelope:
// unexpected EOF" and were recorded here at ERROR.
func TestAStreamOpenInsideAnOrderedStandDownIsNotARefusal(t *testing.T) {
	tests := []struct {
		name      string
		standDown bool
		wantLevel string
		wrongLvl  string
		wantWrap  bool
	}{
		{name: "the daemon stood the shim down", standDown: true, wantLevel: "info", wrongLvl: "error", wantWrap: true},
		{name: "nobody asked the shim to stand down", standDown: false, wantLevel: "error", wrongLvl: "info", wantWrap: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f, uds := startFakeShim(t, shortDir(t))
			refusal := connect.NewError(connect.CodeInternal, errors.New("unexpected EOF"))
			f.watchBashRefusal = refusal
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			if tt.standDown {
				c.standDown.Store(true)
			}

			// Act.
			_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

			// Assert.
			var opened *StreamOpenError
			if !errors.As(err, &opened) {
				t.Fatalf("WatchBash() error = %v, want a *StreamOpenError", err)
			}
			if got := errors.Is(err, ErrStandDownOrdered); got != tt.wantWrap {
				t.Fatalf("errors.Is(err, ErrStandDownOrdered) = %v, want %v: %v", got, tt.wantWrap, err)
			}
			if connect.CodeOf(err) != connect.CodeInternal {
				t.Fatalf("connect.CodeOf(err) = %v, want the transport's code kept in the chain", connect.CodeOf(err))
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.watch_bash") {
				t.Fatalf("no %q record for the failed open: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.watch_bash") {
				t.Fatalf("the failed open was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
			if tt.standDown {
				if got := recordFields(t, log, "daemon.shimclient.watch_bash")["stand_down_asked"]; got != true {
					t.Fatalf("stand_down_asked = %v, want true", got)
				}
			}
		})
	}
}

func TestABroughtUpClientCountsOneConnection(t *testing.T) {
	// Arrange
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, _ := newTestSpec(t, dir, uds, helperIdle)

	// Act
	client := spawnReady(t, f, spec)
	collectStates(t, client, 2)

	// Assert
	if got := client.Connections(); got != 1 {
		t.Fatalf("Connections() = %d after bring-up, want 1", got)
	}
}

// The count advances before LinkConnected is published, so a consumer that
// has read the redial's connected state always sees the new count.
func TestARedialCountsItsConnectionBeforeAnnouncingIt(t *testing.T) {
	// Arrange
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	spec, _ := newTestSpec(t, dir, uds, helperIdle)
	client := spawnReady(t, f, spec)
	collectStates(t, client, 2)

	// Act
	f.dropSessions()
	waitForSessionOpen(t, f)
	f.push(healthyUpdate())
	got := collectStates(t, client, 2)

	// Assert
	if got[1] != LinkConnected {
		t.Fatalf("states = %v, want redialing then connected", got)
	}
	if n := client.Connections(); n != 2 {
		t.Fatalf("Connections() = %d once the redial's LinkConnected was read, want 2", n)
	}
}

// ---- a failure the shim's death caused ----

// deathStaging says when, relative to a call's transport failure, the client
// decides that its shim died.
type deathStaging int

const (
	// diedBefore: the exit was reaped before the call failed.
	diedBefore deathStaging = iota
	// exitingUnreaped: the call failed while the process reads exiting and
	// its reap has not landed, the order a SIGKILL's EOF and its reap race in.
	exitingUnreaped
	// neverDied: the process reads running; the link broke under a live shim.
	neverDied
)

// stageDeath arranges c's death per staging, through its process-state seam.
func stageDeath(c *client, staging deathStaging) {
	c.pid = 4242
	switch staging {
	case diedBefore:
		c.publishExit(ExitInfo{PID: 4242, Code: -1, Signal: "killed"})
	case exitingUnreaped:
		c.processExiting = func(int) (bool, error) { return true, nil }
	case neverDied:
		c.processExiting = func(int) (bool, error) { return false, nil }
	}
}

// TestAStreamOpenTheShimsDeathCutIsNotARefusal pins that a WatchAgent-style
// open failing `unavailable` on a shim that died is recorded at INFO with the
// death as its cause and wrapped in ErrShimDied, whether the death verdict
// landed before the failure or raced in after it; with no death the open
// stays an ERROR refusal.
//
// MEASURED, full run on master 8f5ac5a15:
// TestAShimThatDiesAgainBeforeAnyTurnEndsIsLeftDownUntilTheNextPrompt caught
// `daemon.shimclient.watch_agent` ERROR "shim stream refused
// {error=unavailable: unexpected EOF}" for a shim the test had SIGKILLed.
func TestAStreamOpenTheShimsDeathCutIsNotARefusal(t *testing.T) {
	tests := []struct {
		name      string
		staging   deathStaging
		wantLevel string
		wrongLvl  string
		wantDied  bool
	}{
		{name: "the death was decided before the open failed", staging: diedBefore, wantLevel: "info", wrongLvl: "error", wantDied: true},
		{name: "the process was exiting with its reap not yet in", staging: exitingUnreaped, wantLevel: "info", wrongLvl: "error", wantDied: true},
		// A LIVE shim's own unavailable answer is its store's outage
		// (answeredStoreUnreachable), recorded at INFO, never its death.
		{name: "the shim is alive", staging: neverDied, wantLevel: "info", wrongLvl: "error", wantDied: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f, uds := startFakeShim(t, shortDir(t))
			f.watchBashRefusal = connect.NewError(connect.CodeUnavailable, errors.New("unexpected EOF"))
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			stageDeath(c, tt.staging)

			// Act.
			_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

			// Assert.
			var opened *StreamOpenError
			if !errors.As(err, &opened) {
				t.Fatalf("WatchBash() error = %v, want a *StreamOpenError", err)
			}
			if got := errors.Is(err, ErrShimDied); got != tt.wantDied {
				t.Fatalf("errors.Is(err, ErrShimDied) = %v, want %v: %v", got, tt.wantDied, err)
			}
			if connect.CodeOf(err) != connect.CodeUnavailable {
				t.Fatalf("connect.CodeOf(err) = %v, want the transport's code kept in the chain", connect.CodeOf(err))
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.watch_bash") {
				t.Fatalf("no %q record for the failed open: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.watch_bash") {
				t.Fatalf("the failed open was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
		})
	}
}

// TestAGenuineRefusalFromAShimThatLaterDiedStaysARefusal pins that only a
// transport failure is attributed to the death: a shim that answered the open
// with its own refusal refused it, whatever happened to it afterwards.
func TestAGenuineRefusalFromAShimThatLaterDiedStaysARefusal(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	f.watchBashRefusal = connect.NewError(connect.CodeInternal, errors.New("the fold came apart"))
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
	stageDeath(c, diedBefore)

	// Act.
	_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

	// Assert.
	if errors.Is(err, ErrShimDied) {
		t.Fatalf("a refusal the shim answered was attributed to its death: %v", err)
	}
	if !hasRecordAt(log, "error", "daemon.shimclient.watch_bash") {
		t.Fatalf("the shim's own refusal was not recorded at error: %+v", log.Records())
	}
}

// TestAUnaryCallTheShimsDeathCutIsNotAFault is the unary half: a call failing
// at the transport on a shim that died is the death's effect, recorded at INFO
// and wrapped in ErrShimDied; with no death it stays an ERROR.
func TestAUnaryCallTheShimsDeathCutIsNotAFault(t *testing.T) {
	tests := []struct {
		name      string
		staging   deathStaging
		wantLevel string
		wrongLvl  string
		wantDied  bool
	}{
		{name: "the death was decided before the call failed", staging: diedBefore, wantLevel: "info", wrongLvl: "error", wantDied: true},
		{name: "the death was decided while the failed call waited", staging: exitingUnreaped, wantLevel: "info", wrongLvl: "error", wantDied: true},
		{name: "the shim is alive", staging: neverDied, wantLevel: "error", wrongLvl: "info", wantDied: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a socket nothing is listening on, so the call fails
			// `unavailable` at the transport exactly as a killed shim's does.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"),
				filepath.Join(t.TempDir(), "absent.sock"), defaultBackoff, nil, nil)
			stageDeath(c, tt.staging)
			req := &shimv1.ReadTranscriptsRequest{}

			// Act.
			_, err := c.ReadTranscripts(context.Background(), req)

			// Assert.
			if got := errors.Is(err, ErrShimDied); got != tt.wantDied {
				t.Fatalf("errors.Is(err, ErrShimDied) = %v, want %v: %v", got, tt.wantDied, err)
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.read_transcripts") {
				t.Fatalf("no %q record for the failed call: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.read_transcripts") {
				t.Fatalf("the failed call was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
		})
	}
}

// TestAUnaryCallThatCannotDialItsShimIsUnreachable pins ErrShimUnreachable:
// a call whose dial of the shim's socket failed is typed as one no shim saw,
// still recorded at ERROR, while an unavailable the shim itself answered is
// not (2026-11-21 12:56:28: a dial to a socket the shim's replacement had
// removed was told apart from a refusal only by its message).
func TestAUnaryCallThatCannotDialItsShimIsUnreachable(t *testing.T) {
	tests := []struct {
		name            string
		client          func(t *testing.T) Client
		wantUnreachable bool
	}{
		{name: "no socket at the path", wantUnreachable: true, client: func(t *testing.T) Client {
			return newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"), defaultBackoff, nil, nil)
		}},
		{name: "a socket nobody listens on", wantUnreachable: true, client: func(t *testing.T) Client {
			path := filepath.Join(shortDir(t), "stale.sock")
			listener, err := net.ListenUnix("unix", &net.UnixAddr{Name: path, Net: "unix"})
			if err != nil {
				t.Fatal(err)
			}
			listener.SetUnlinkOnClose(false)
			if err := listener.Close(); err != nil {
				t.Fatal(err)
			}
			return newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), path, defaultBackoff, nil, nil)
		}},
		{name: "a shim that answered unavailable", client: func(t *testing.T) Client {
			dir := shortDir(t)
			f, uds := startFakeShim(t, dir)
			f.rollBackSessionErr = connect.NewError(connect.CodeUnavailable, errors.New("the store is unreachable"))
			return adoptReady(t, f, dir, uds)
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			c := tt.client(t)

			// Act.
			_, err := c.RollBackSession(context.Background(), validRollBackSessionRequest())

			// Assert.
			if err == nil {
				t.Fatal("RollBackSession() error = nil, want the failed call")
			}
			if got := errors.Is(err, ErrShimUnreachable); got != tt.wantUnreachable {
				t.Fatalf("errors.Is(err, ErrShimUnreachable) = %v, want %v: %v", got, tt.wantUnreachable, err)
			}
			if errors.Is(err, ErrStandDownOrdered) || errors.Is(err, ErrShimDied) {
				t.Fatalf("err = %v, want neither a stand-down nor a death", err)
			}
		})
	}
}

// TestAnUnreachableShimCallStaysAnError pins the level: an unreachable shim
// is a fault of the client's shim, recorded at ERROR naming it unreachable,
// once.
func TestAnUnreachableShimCallStaysAnError(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"), defaultBackoff, nil, nil)

	// Act.
	_, err := c.RollBackSession(context.Background(), validRollBackSessionRequest())

	// Assert.
	if !errors.Is(err, ErrShimUnreachable) {
		t.Fatalf("err = %v, want it unreachable", err)
	}
	record, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.shimclient.roll_back_session"})
	if !ok || record.Context["unreachable"] != true {
		t.Fatalf("records = %+v, want the failed call at ERROR naming it unreachable", log.Records())
	}
	if hasRecordAt(log, "info", "daemon.shimclient.roll_back_session") {
		t.Fatalf("the failed call was ALSO recorded at info: %+v", log.Records())
	}
}

// TestALivenessBreakOnASpawnedShimIsReadAgainstItsProcess pins the monitor's
// read of a broken liveness stream on a shim this daemon spawned: a SIGKILL's
// EOF outruns the reap but never the process reading exiting, so an exiting
// process is the break's cause -- INFO, no "link broke" WARN, no redial. A
// running process is a severed link, as loud as before.
func TestALivenessBreakOnASpawnedShimIsReadAgainstItsProcess(t *testing.T) {
	tests := []struct {
		name     string
		dies     bool
		wantWarn bool
	}{
		{name: "the process reads exiting", dies: true, wantWarn: false},
		{name: "the shim is alive", dies: false, wantWarn: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a spawned client whose liveness stream has broken.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"),
				backoff{Initial: time.Millisecond, Max: 2 * time.Millisecond, Factor: 1}, nil, nil)
			c.cmd = &exec.Cmd{}
			c.pid = 4242
			c.processExiting = func(int) (bool, error) { return tt.dies, nil }
			frames := make(chan *shimv1.WatchSessionResponse)
			errs := make(chan error, 1)
			errs <- io.ErrUnexpectedEOF
			done := make(chan struct{})

			// Act.
			go func() {
				defer close(done)
				c.monitor(&inertSessionStream{}, frames, errs)
			}()
			if !tt.dies {
				// The live shim's break climbs the ladder; its first rung is
				// the cue to end the client.
				for state := range c.Connectivity() {
					if state == LinkRedialing {
						c.cancelMonitor()
						break
					}
				}
			}
			<-done

			// Assert.
			if got := hasRecordSaying(log, "warn", "daemon.shimclient.redial", "shim link broke; redialing"); got != tt.wantWarn {
				t.Fatalf("a warn record of the broken link = %v, want %v: %+v", got, tt.wantWarn, log.Records())
			}
			wantInfo := !tt.wantWarn
			if got := hasRecordSaying(log, "info", "daemon.shimclient.redial",
				"the liveness stream ended because the shim died; the death is recorded by daemon.shimclient.exit"); got != wantInfo {
				t.Fatalf("an info record attributing the break to the death = %v, want %v: %+v", got, wantInfo, log.Records())
			}
		})
	}
}

// TestAnAdoptedShimsWitnessedDeathIsOneError pins that the witness's evidence
// and the death it decides are ONE error between them: the death's.
func TestAnAdoptedShimsWitnessedDeathIsOneError(t *testing.T) {
	// Arrange.
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), filepath.Join(shortDir(t), "absent.sock"),
		defaultBackoff, func(ids.WorkspaceID) (bool, error) { return true, nil }, nil)
	dialErr := &net.OpError{Op: "dial", Net: "unix", Err: syscall.ENOENT}

	// Act.
	witnessed := c.witnessAdoptedDeath(dialErr)

	// Assert.
	if !witnessed {
		t.Fatalf("the death was not witnessed: %+v", log.Records())
	}
	errorsRecorded := 0
	for _, r := range log.Records() {
		if r.Level == "error" {
			errorsRecorded++
		}
	}
	if errorsRecorded != 1 {
		t.Fatalf("the death wrote %d error records, want 1: %+v", errorsRecorded, log.Records())
	}
}

// killAnswered is a KillSession answer whose session ended.
func killAnswered() *shimv1.KillSessionResponse {
	return &shimv1.KillSessionResponse{Result: &shimv1.KillSessionResponse_Success{Success: &shimv1.KillSessionSuccess{}}}
}

// killRefused is a KillSession answer whose session did not end.
func killRefused() *shimv1.KillSessionResponse {
	return &shimv1.KillSessionResponse{Result: &shimv1.KillSessionResponse_Failure{Failure: &shimv1.KillSessionFailure{
		Cause: &shimv1.KillSessionFailure_QueryRefusedToEnd{QueryRefusedToEnd: &shimv1.KillSessionQueryRefusedToEnd{}},
	}}}
}

// killHangUpWait bounds a wait the test expects to end at once.
const killHangUpWait = 5 * time.Second

// TestKillSessionHangsUpAfterReadingAnEndedSessionsAnswer pins the stand-down
// order: the answer is read, then the connection it came on is hung up, and
// only then does KillSession return to a caller that waits for the exit. The
// shim exits on that hang-up, so it cannot leave before its answer is read.
func TestKillSessionHangsUpAfterReadingAnEndedSessionsAnswer(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.killSessionResp = killAnswered()
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	resp, err := c.KillSession(context.Background(), &shimv1.KillSessionRequest{})

	// Assert.
	if err != nil || resp.GetSuccess() == nil {
		t.Fatalf("KillSession() = %v, %v, want the ended session's answer", resp, err)
	}
	if n := openConns(c.conns); n != 0 {
		t.Fatalf("%d connection(s) to the shim still open when KillSession returned", n)
	}
	select {
	case <-<-f.killHungUp:
	case <-time.After(killHangUpWait):
		t.Fatal("the shim never saw the hang-up")
	}
}

// TestKillSessionHangsUpAfterACallThatFailed covers a kill whose answer was
// never read: the shim may have ended its session (a call bound that expired
// mid-teardown), and such a shim exits only on the hang-up, so the daemon
// hangs up before the failure returns to a caller that waits for the exit.
func TestKillSessionHangsUpAfterACallThatFailed(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.killSessionErr = connect.NewError(connect.CodeDeadlineExceeded, errors.New("the call bound expired mid-teardown"))
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, err := c.KillSession(context.Background(), &shimv1.KillSessionRequest{})

	// Assert.
	if err == nil {
		t.Fatal("KillSession() answered no error, want the call's failure returned whole")
	}
	if n := openConns(c.conns); n != 0 {
		t.Fatalf("%d connection(s) to the shim still open when the failed KillSession returned", n)
	}
	select {
	case <-<-f.killHungUp:
	case <-time.After(killHangUpWait):
		t.Fatal("the shim never saw the hang-up")
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "debug", Operation: "daemon.shimclient.hang_up", Message: "hung up on the shim, which exits on it"})
	if !ok || rec.Context["answered"] != false {
		t.Fatalf("the hang-up after a failed call was not recorded as unanswered: %+v", log.Records())
	}
}

// TestKillSessionKeepsTheConnectionOfARefusedKill covers a kill the shim
// refused: the shim goes on serving, so nothing is hung up on it.
func TestKillSessionKeepsTheConnectionOfARefusedKill(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.killSessionResp = killRefused()
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	resp, err := c.KillSession(context.Background(), &shimv1.KillSessionRequest{})

	// Assert.
	if err != nil || resp.GetFailure() == nil {
		t.Fatalf("KillSession() = %v, %v, want the refusal", resp, err)
	}
	if n := openConns(c.conns); n != 1 {
		t.Fatalf("%d connection(s) to the shim open after a refused kill, want 1", n)
	}
}

// TestTheStandDownLatchFollowsTheShimsAnswerToKillSession pins the latch on
// the shim's answer (2026-11-18, send-slack-link-formatting): a KillSession
// raises it while in flight, a shim that ended its session (or whose answer
// was never read) settles it raised, and a shim that REFUSED leaves it as it
// was, serving on with its watches opening.
func TestTheStandDownLatchFollowsTheShimsAnswerToKillSession(t *testing.T) {
	tests := []struct {
		name          string
		resp          *shimv1.KillSessionResponse
		callErr       error
		armedBefore   bool
		wantStanding  bool
		wantOrdered   bool
		wantRefusalAt string
	}{
		{name: "a refused kill leaves the shim serving", resp: killRefused(), wantRefusalAt: "info"},
		{name: "an ended session settles the stand-down", resp: killAnswered(), wantStanding: true, wantOrdered: true},
		{name: "a kill whose answer was never read settles the stand-down", callErr: connect.NewError(connect.CodeDeadlineExceeded, errors.New("the call bound expired")), wantStanding: true, wantOrdered: true},
		{name: "a refused kill keeps a stand-down armed before it", resp: killRefused(), armedBefore: true, wantStanding: true, wantOrdered: true, wantRefusalAt: "info"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			dir := shortDir(t)
			f, uds := startFakeShim(t, dir)
			f.killSessionResp, f.killSessionErr = tt.resp, tt.callErr
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			if tt.armedBefore {
				c.StandDown()
			}
			var standingInFlight, orderedInFlight bool
			f.duringKillSession = func() { standingInFlight, orderedInFlight = c.StandingDown(), c.StandDownOrdered() }

			// Act.
			_, _ = c.KillSession(context.Background(), &shimv1.KillSessionRequest{})

			// Assert.
			if !standingInFlight || orderedInFlight != tt.armedBefore {
				t.Fatalf("in flight: StandingDown %v, StandDownOrdered %v; want true, %v", standingInFlight, orderedInFlight, tt.armedBefore)
			}
			if c.StandingDown() != tt.wantStanding || c.StandDownOrdered() != tt.wantOrdered {
				t.Fatalf("answered: StandingDown %v, StandDownOrdered %v; want %v, %v", c.StandingDown(), c.StandDownOrdered(), tt.wantStanding, tt.wantOrdered)
			}
			if tt.wantRefusalAt != "" {
				if _, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: tt.wantRefusalAt, Operation: "daemon.shimclient.kill_session",
					Message: "the shim refused the stand-down; it serves on, and its watches open again"}); !ok {
					t.Fatalf("records = %+v, want the refusal recorded", log.Records())
				}
			}
		})
	}
}

// TestKillSessionRecordsAHangUpThatFailed covers a hang-up whose close fails:
// the answer still goes to the caller, whose stop escalation ends the shim,
// and the failure is recorded once at ERROR with the workspace and the cause.
func TestKillSessionRecordsAHangUpThatFailed(t *testing.T) {
	// Arrange.
	dir := shortDir(t)
	f, uds := startFakeShim(t, dir)
	f.killSessionResp = killAnswered()
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
	c.conns.track(&closeConn{err: errors.New("close refused")})

	// Act.
	resp, err := c.KillSession(context.Background(), &shimv1.KillSessionRequest{})

	// Assert.
	if err != nil || resp.GetSuccess() == nil {
		t.Fatalf("KillSession() = %v, %v, want the ended session's answer", resp, err)
	}
	rec, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.shimclient.hang_up"})
	if !ok {
		t.Fatalf("no error record of the failed hang-up: %+v", log.Records())
	}
	if rec.Context["workspace_id"] != "ws-1" || !strings.Contains(fmt.Sprint(rec.Context["error"]), "close refused") {
		t.Fatalf("the failed hang-up's record = %+v, want the workspace and the cause", rec.Context)
	}
}

// validDetach is the smallest legal DetachSession.
func validDetach() *shimv1.DetachSessionRequest {
	return &shimv1.DetachSessionRequest{Successor: &shimv1.CarryShape{Value: "shape-1"}}
}

// TestTheStandDownLatchFollowsTheShimsAnswerToDetachSession pins the latch on
// a detach: raised while the call is in flight, because the shim ends its
// streams before it answers; settled by a success or by an answer never read;
// left as it was by a refusal, and by a request that never reached the shim.
func TestTheStandDownLatchFollowsTheShimsAnswerToDetachSession(t *testing.T) {
	let := &shimv1.DetachSessionResponse{Result: &shimv1.DetachSessionResponse_Success{Success: &shimv1.DetachSessionSuccess{
		Detached: &shimv1.DetachedSession{CarryPath: "/tmp/carry"}}}}
	kept := &shimv1.DetachSessionResponse{Result: &shimv1.DetachSessionResponse_Failure{Failure: &shimv1.DetachSessionFailure{
		Cause: &shimv1.DetachSessionFailure_Busy{Busy: &shimv1.DetachSessionBusy{}}, Detail: "a model change waits"}}}
	tests := []struct {
		name        string
		req         *shimv1.DetachSessionRequest
		resp        *shimv1.DetachSessionResponse
		callErr     error
		wantAsked   bool
		wantOrdered bool
		wantRefusal bool
	}{
		{name: "a session let go settles the stand-down", req: validDetach(), resp: let, wantAsked: true, wantOrdered: true},
		{name: "an answer never read settles the stand-down", req: validDetach(), callErr: connect.NewError(connect.CodeDeadlineExceeded, errors.New("the call bound expired")), wantAsked: true, wantOrdered: true},
		{name: "a shim whose build has no such verb serves on", req: validDetach(), callErr: connect.NewError(connect.CodeUnimplemented, errors.New("no such verb")), wantAsked: true},
		{name: "a refusal leaves the shim serving", req: validDetach(), resp: kept, wantAsked: true, wantRefusal: true},
		{name: "a malformed request never reaches the shim", req: &shimv1.DetachSessionRequest{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f, uds := startFakeShim(t, shortDir(t))
			f.detachSessionResp, f.detachSessionErr = tt.resp, tt.callErr
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			var inFlight bool
			f.duringDetachSession = func() { inFlight = c.StandingDown() && !c.StandDownOrdered() }

			// Act.
			_, _ = c.DetachSession(context.Background(), tt.req)

			// Assert.
			if inFlight != tt.wantAsked {
				t.Fatalf("asked in flight = %v, want %v", inFlight, tt.wantAsked)
			}
			if c.StandingDown() != tt.wantOrdered || c.StandDownOrdered() != tt.wantOrdered {
				t.Fatalf("answered: StandingDown %v, StandDownOrdered %v; want both %v", c.StandingDown(), c.StandDownOrdered(), tt.wantOrdered)
			}
			rec, refused := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "info", Operation: "daemon.shimclient.detach_session",
				Message: "the shim kept its session; it serves on, and its watches open again"})
			if refused != tt.wantRefusal || (refused && rec.Context["detail"] != "a model change waits") {
				t.Fatalf("refusal recorded = %v (%v), want %v with the shim's account", refused, rec.Context, tt.wantRefusal)
			}
		})
	}
}

// TestDetachSessionNeverHangsUpItself covers the order a detach needs: the
// caller tells the session's watcher before the shim may exit, so the
// connection stays up until HangUp.
func TestDetachSessionNeverHangsUpItself(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	f.detachSessionErr = connect.NewError(connect.CodeDeadlineExceeded, errors.New("the call bound expired"))
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, _ = c.DetachSession(context.Background(), validDetach())

	// Assert.
	if n := openConns(c.conns); n != 1 {
		t.Fatalf("%d connection(s) to the shim open after the detach, want 1", n)
	}
}

// TestHangUp covers the caller's own hang-up on a shim that leaves on it, and
// a detached client's, whose process is a successor's.
func TestHangUp(t *testing.T) {
	tests := []struct {
		name       string
		handedOver bool
		wantOpen   int
		wantOrder  bool
	}{
		{name: "a shim this daemon supervises", wantOpen: 0, wantOrder: true},
		{name: "a shim handed to a successor", handedOver: true, wantOpen: 1},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			_, uds := startFakeShim(t, shortDir(t))
			c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			if _, err := c.DescribeCarry(context.Background(), &shimv1.DescribeCarryRequest{}); err != nil {
				t.Fatalf("DescribeCarry() error = %v", err)
			}
			if tt.handedOver {
				c.mu.Lock()
				c.detached = true
				c.mu.Unlock()
			}

			// Act.
			c.HangUp()

			// Assert.
			if n := openConns(c.conns); n != tt.wantOpen || c.StandDownOrdered() != tt.wantOrder {
				t.Fatalf("connections open = %d, ordered = %v; want %d, %v", n, c.StandDownOrdered(), tt.wantOpen, tt.wantOrder)
			}
		})
	}
}

// TestCallerAbandoned pins the one reading of a request its own caller
// withdrew: an ended caller context is recorded at INFO with its cause, and a
// live one records nothing and is not an abandonment.
func TestCallerAbandoned(t *testing.T) {
	tests := []struct {
		name      string
		cancelled bool
		want      bool
	}{
		{name: "the caller's context ended", cancelled: true, want: true},
		{name: "the caller's context is live", cancelled: false, want: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), "/tmp/unused.sock", defaultBackoff, nil, nil)
			ctx, cancel := context.WithCancel(context.Background())
			if tt.cancelled {
				cancel()
			} else {
				defer cancel()
			}

			// Act.
			got := c.callerAbandoned(ctx, "daemon.shimclient.verb", "the request", dlog.Context{"workspace_id": "ws-1"})

			// Assert.
			if got != tt.want {
				t.Fatalf("callerAbandoned() = %v, want %v", got, tt.want)
			}
			if !tt.want {
				if len(log.Records()) != 0 {
					t.Fatalf("a live caller's request was recorded: %+v", log.Records())
				}
				return
			}
			if !hasRecordSaying(log, "info", "daemon.shimclient.verb", "the request was abandoned: its caller's context ended before the shim answered") {
				t.Fatalf("no info record of the abandonment: %+v", log.Records())
			}
			if got := recordFields(t, log, "daemon.shimclient.verb")["cause"]; got != context.Canceled.Error() {
				t.Fatalf("cause = %v, want %q", got, context.Canceled.Error())
			}
		})
	}
}

// TestARequestItsCallerAbandonedIsRecordedAtInfo pins that a unary call and a
// stream open whose own caller's context ended first are both read by
// callerAbandoned: recorded at INFO with the cause, never at ERROR, and the
// error still returned. A site that hand-rolled its own reading would fail
// the shared message.
func TestARequestItsCallerAbandonedIsRecordedAtInfo(t *testing.T) {
	tests := []struct {
		name      string
		operation string
		what      string
		call      func(ctx context.Context, c *client) error
	}{
		{
			name: "a unary call", operation: "daemon.shimclient.send_keepalive", what: "the shim call",
			call: func(ctx context.Context, c *client) error {
				_, err := c.SendKeepalive(ctx, &shimv1.SendKeepaliveRequest{})
				return err
			},
		},
		{
			name: "a stream open", operation: "daemon.shimclient.watch_bash", what: "the stream open",
			call: func(ctx context.Context, c *client) error {
				_, err := c.WatchBash(ctx, &conversationv1.DetachedWorkId{Value: "toolu_1"})
				return err
			},
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			_, uds := startFakeShim(t, shortDir(t))
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			ctx, cancel := context.WithCancel(context.Background())
			cancel()

			// Act.
			err := tt.call(ctx, c)

			// Assert.
			if err == nil {
				t.Fatal("the abandoned request answered no error")
			}
			if hasRecordAt(log, "error", tt.operation) {
				t.Fatalf("the abandoned request was recorded at error: %+v", log.Records())
			}
			if !hasRecordSaying(log, "info", tt.operation, tt.what+" was abandoned: its caller's context ended before the shim answered") {
				t.Fatalf("no info record of the abandonment: %+v", log.Records())
			}
		})
	}
}

// TestACutEnvelopeOnADyingShimIsItsDeath pins that a stream the dying shim
// cut mid-envelope is attributed to the death, as an unavailable one is.
func TestACutEnvelopeOnADyingShimIsItsDeath(t *testing.T) {
	// Arrange
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), "", defaultBackoff, nil, nil)
	stageDeath(c, exitingUnreaped)
	cut := connect.NewError(connect.CodeInvalidArgument, fmt.Errorf("protocol error: incomplete envelope: %w", io.ErrUnexpectedEOF))

	// Act
	_, died := c.diedUnder(cut)

	// Assert
	if !died {
		t.Fatal("a cut envelope on an exiting shim was not attributed to its death")
	}
}

// TestACutUnaryBodyOnADyingShimIsItsDeath pins that a unary response the
// dying shim cut partway through its body is attributed to the death, as a
// cut stream envelope is.
func TestACutUnaryBodyOnADyingShimIsItsDeath(t *testing.T) {
	// Arrange
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), "", defaultBackoff, nil, nil)
	stageDeath(c, exitingUnreaped)
	cut := connect.NewError(connect.CodeUnknown, fmt.Errorf("read message: %w", io.ErrUnexpectedEOF))

	// Act
	_, died := c.diedUnder(cut)

	// Assert
	if !died {
		t.Fatal("a cut unary body on an exiting shim was not attributed to its death")
	}
}

// TestAnInvalidArgumentTheShimAnsweredIsNeverItsDeath pins, across the
// wire, that a shim's own invalid_argument naming an unexpected EOF reaches
// this side without the cause, so it stays the shim's refusal.
func TestAnInvalidArgumentTheShimAnsweredIsNeverItsDeath(t *testing.T) {
	// Arrange
	f, uds := startFakeShim(t, shortDir(t))
	f.watchBashRefusal = connect.NewError(connect.CodeInvalidArgument, io.ErrUnexpectedEOF)
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
	stageDeath(c, diedBefore)

	// Act
	_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

	// Assert
	if errors.Is(err, ErrShimDied) {
		t.Fatalf("a refusal the shim answered was attributed to its death: %v", err)
	}
	if !hasRecordAt(log, "error", "daemon.shimclient.watch_bash") {
		t.Fatalf("the shim's own refusal was not recorded at error: %+v", log.Records())
	}
}

// leaveStaleSocket binds a listener at path and closes it WITHOUT unlinking,
// which is what a shim's death leaves behind.
func leaveStaleSocket(t *testing.T, path string) {
	t.Helper()
	ln, err := net.Listen("unix", path)
	if err != nil {
		t.Fatalf("listen %q: %v", path, err)
	}
	ln.(*net.UnixListener).SetUnlinkOnClose(false)
	if err := ln.Close(); err != nil {
		t.Fatalf("close %q: %v", path, err)
	}
}

// TestPublishExitUnlinksTheGoneShimsSocket: a dead shim's socket file is
// never reclaimed by the kernel, and every relaunch mints a fresh generation,
// so the exit is where the file goes.
func TestPublishExitUnlinksTheGoneShimsSocket(t *testing.T) {
	tests := []struct {
		name string
		// arrange leaves what the shim left at path, and readies the client.
		arrange func(t *testing.T, c *client, path string)
		// wantKept says the path must still exist after the exit.
		wantKept bool
		// wantError says the exit must record the unlink's failure at ERROR.
		wantError bool
	}{
		{name: "a stale socket is unlinked", arrange: func(t *testing.T, _ *client, path string) {
			leaveStaleSocket(t, path)
		}},
		{name: "an absent socket needs nothing", arrange: func(*testing.T, *client, string) {}},
		{name: "a socket something still listens on is kept", wantKept: true, arrange: func(t *testing.T, _ *client, path string) {
			ln, err := net.Listen("unix", path)
			if err != nil {
				t.Fatalf("listen %q: %v", path, err)
			}
			t.Cleanup(func() { _ = ln.Close() })
		}},
		{name: "a detached client's socket stays with the shim it handed on", wantKept: true, arrange: func(t *testing.T, c *client, path string) {
			leaveStaleSocket(t, path)
			c.detached = true
		}},
		{name: "a path that is no socket is kept and the refusal recorded", wantKept: true, wantError: true, arrange: func(t *testing.T, _ *client, path string) {
			if err := os.WriteFile(path, []byte("not a socket"), 0o600); err != nil {
				t.Fatalf("write %q: %v", path, err)
			}
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			log := dlog.NewTestLogger()
			path := filepath.Join(shortDir(t), "ws-1.n2.sock")
			c := newClient(log, ids.WorkspaceID("ws-1"), path, defaultBackoff, nil, nil)
			c.standDown.Store(true)
			tt.arrange(t, c, path)

			// Act
			c.publishExit(ExitInfo{PID: 4242, Code: 0})

			// Assert
			_, statErr := os.Lstat(path)
			if kept := statErr == nil; kept != tt.wantKept {
				t.Fatalf("socket kept = %v (stat: %v), want %v", kept, statErr, tt.wantKept)
			}
			if got := hasRecordAt(log, "error", "daemon.shimclient.exit"); got != tt.wantError {
				t.Fatalf("unlink failure recorded at ERROR = %v, want %v", got, tt.wantError)
			}
		})
	}
}

// TestNetworkChangedReachesTheShim pins that NetworkChanged is a unary call
// on the shim's NetworkChanged verb, recorded under its own operation.
func TestNetworkChangedReachesTheShim(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, err := c.NetworkChanged(context.Background(), &shimv1.NetworkChangedRequest{})

	// Assert.
	if err != nil {
		t.Fatalf("NetworkChanged() error = %v", err)
	}
	if got := f.count("NetworkChanged"); got != 1 {
		t.Fatalf("the shim saw %d NetworkChanged calls, want 1", got)
	}
	if !hasRecordAt(log, "debug", "daemon.shimclient.network_changed") {
		t.Fatalf("no record under daemon.shimclient.network_changed: %+v", log.Records())
	}
}

// TestSetSessionRemoteControlReachesTheShim pins that SetSessionRemoteControl
// is a unary call on the shim's SetSessionRemoteControl verb, recorded under
// its own operation.
func TestSetSessionRemoteControlReachesTheShim(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	log := dlog.NewTestLogger()
	c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, err := c.SetSessionRemoteControl(context.Background(), &shimv1.SetSessionRemoteControlRequest{Enabled: true, Name: "main (doom)"})

	// Assert.
	if err != nil {
		t.Fatalf("SetSessionRemoteControl() error = %v", err)
	}
	if got := f.count("SetSessionRemoteControl"); got != 1 {
		t.Fatalf("the shim saw %d SetSessionRemoteControl calls, want 1", got)
	}
	if !hasRecordAt(log, "debug", "daemon.shimclient.set_session_remote_control") {
		t.Fatalf("no record under daemon.shimclient.set_session_remote_control: %+v", log.Records())
	}
}

// TestEveryWatchBashOpenIsExpected pins the flag: the daemon opens a shell's
// watch only for a handle it heard announced, so the shim waits for the run's
// first row rather than refusing it.
func TestEveryWatchBashOpenIsExpected(t *testing.T) {
	// Arrange.
	f, uds := startFakeShim(t, shortDir(t))
	f.watchBashExpected = make(chan bool, 1)
	c := newClient(dlog.NewTestLogger(), ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)

	// Act.
	_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

	// Assert.
	if err != nil {
		t.Fatalf("WatchBash() error = %v", err)
	}
	if expected := <-f.watchBashExpected; !expected {
		t.Fatal("the WatchBash open did not carry expected")
	}
}

func TestSummarizeConversationReachesTheShim(t *testing.T) {
	tests := []struct {
		name      string
		req       *shimv1.SummarizeConversationRequest
		wantCalls int
	}{
		{name: "a valid request reaches the shim", req: validSummarizeConversationRequest(), wantCalls: 1},
		{name: "an invalid request never does", req: &shimv1.SummarizeConversationRequest{}, wantCalls: 0},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			dir := shortDir(t)
			f, uds := startFakeShim(t, dir)
			client := adoptReady(t, f, dir, uds)

			// Act.
			_, err := client.SummarizeConversation(context.Background(), tt.req)

			// Assert.
			if (err == nil) != (tt.wantCalls == 1) {
				t.Fatalf("SummarizeConversation() error = %v, want an error exactly when the request is invalid", err)
			}
			if got := f.count("SummarizeConversation"); got != tt.wantCalls {
				t.Fatalf("SummarizeConversation calls = %d, want %d", got, tt.wantCalls)
			}
		})
	}
}

// TestAUnaryCallCutByTheHandoversDetachIsNotAFault pins the handover's
// sibling of the stand-down rule: a call still in flight when Detach ran is
// on a shim that is the successor's, so its failure (the successor stopping
// that shim, as measured) is not this daemon's. It is recorded at INFO and
// wrapped as ErrDetached, with the transport error kept in the chain, so the
// start it served reads it as its shim taken.
//
// MEASURED, deploy 2026-12-06T01:58:56Z: a 47s SummarizeConversation the
// successor's stop of the handed-over shim ended was recorded at ERROR here
// and at three sites above it, and opened a cold_gate_reopen_failed fault.
func TestAUnaryCallCutByTheHandoversDetachIsNotAFault(t *testing.T) {
	tests := []struct {
		name      string
		detached  bool
		wantLevel string
		wrongLvl  string
		wantWrap  bool
	}{
		{name: "the handover detached the shim", detached: true, wantLevel: "info", wrongLvl: "error", wantWrap: true},
		{name: "nothing detached the shim", detached: false, wantLevel: "error", wrongLvl: "info", wantWrap: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange: a client whose socket nothing is listening on, so the
			// call fails at the transport exactly as a closed link's does.
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"),
				filepath.Join(t.TempDir(), "absent.sock"), defaultBackoff, nil, nil)
			if tt.detached {
				c.Detach()
			}
			req := &shimv1.StartSessionRequest{WorkspaceName: "parser-fix", Source: &shimv1.StartSessionRequest_Fresh{
				Fresh: &shimv1.StartSessionFresh{PermissionMode: &conversationv1.AgentPermissionMode{
					Mode: &conversationv1.AgentPermissionMode_Plan{Plan: &conversationv1.AgentPermissionModePlan{}},
				}},
			}}

			// Act.
			_, err := c.StartSession(context.Background(), req)

			// Assert.
			if err == nil {
				t.Fatal("the call answered success against a socket nothing is listening on")
			}
			if got := errors.Is(err, ErrDetached); got != tt.wantWrap {
				t.Fatalf("errors.Is(err, ErrDetached) = %v, want %v: %v", got, tt.wantWrap, err)
			}
			if errors.Is(err, ErrStandDownOrdered) {
				t.Fatalf("a detach was read as a stand-down: %v", err)
			}
			if connect.CodeOf(err) != connect.CodeUnavailable {
				t.Fatalf("connect.CodeOf(err) = %v, want the transport's code kept in the chain", connect.CodeOf(err))
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.start_session") {
				t.Fatalf("no %q record for the failed call: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.start_session") {
				t.Fatalf("the failed call was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
		})
	}
}

// TestAStreamOpenAfterTheHandoversDetachIsNotARefusal is the stream open's
// side of the same rule: an open that fails on a detached client ended in
// the handover, and is recorded at INFO wrapped as ErrDetached.
func TestAStreamOpenAfterTheHandoversDetachIsNotARefusal(t *testing.T) {
	tests := []struct {
		name      string
		detached  bool
		wantLevel string
		wrongLvl  string
		wantWrap  bool
	}{
		{name: "the handover detached the shim", detached: true, wantLevel: "info", wrongLvl: "error", wantWrap: true},
		{name: "nothing detached the shim", detached: false, wantLevel: "error", wrongLvl: "info", wantWrap: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f, uds := startFakeShim(t, shortDir(t))
			f.watchBashRefusal = connect.NewError(connect.CodeInternal, errors.New("unexpected EOF"))
			log := dlog.NewTestLogger()
			c := newClient(log, ids.WorkspaceID("ws-1"), uds, defaultBackoff, nil, nil)
			if tt.detached {
				c.Detach()
			}

			// Act.
			_, err := c.WatchBash(context.Background(), &conversationv1.DetachedWorkId{Value: "toolu_1"})

			// Assert.
			var opened *StreamOpenError
			if !errors.As(err, &opened) {
				t.Fatalf("WatchBash() error = %v, want a *StreamOpenError", err)
			}
			if got := errors.Is(err, ErrDetached); got != tt.wantWrap {
				t.Fatalf("errors.Is(err, ErrDetached) = %v, want %v: %v", got, tt.wantWrap, err)
			}
			if !hasRecordAt(log, tt.wantLevel, "daemon.shimclient.watch_bash") {
				t.Fatalf("no %q record for the failed open: %+v", tt.wantLevel, log.Records())
			}
			if hasRecordAt(log, tt.wrongLvl, "daemon.shimclient.watch_bash") {
				t.Fatalf("the failed open was ALSO recorded at %q: %+v", tt.wrongLvl, log.Records())
			}
		})
	}
}
