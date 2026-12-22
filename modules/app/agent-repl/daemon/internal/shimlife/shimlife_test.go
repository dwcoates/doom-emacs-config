package shimlife

import (
	"context"
	"testing"
)

func TestTheStartCauseRidesTheContext(t *testing.T) {
	tests := []struct {
		name   string
		ctx    context.Context
		want   StartCause
		wantOK bool
	}{
		{name: "a stated cause is read back", ctx: WithStart(context.Background(), StartPrompt), want: StartPrompt, wantOK: true},
		{name: "no cause stated is none", ctx: context.Background()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, ok := StartOf(tt.ctx)

			// Assert
			if got != tt.want || ok != tt.wantOK {
				t.Fatalf("StartOf = %q, %v; want %q, %v", got, ok, tt.want, tt.wantOK)
			}
		})
	}
}

func TestTheStandDownReasonRidesTheContext(t *testing.T) {
	tests := []struct {
		name   string
		ctx    context.Context
		want   StandDownReason
		wantOK bool
	}{
		{name: "a stated reason is read back", ctx: WithStandDown(context.Background(), StandDownHibernate), want: StandDownHibernate, wantOK: true},
		{name: "no reason stated is none", ctx: context.Background()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, ok := StandDownOf(tt.ctx)

			// Assert
			if got != tt.want || ok != tt.wantOK {
				t.Fatalf("StandDownOf = %q, %v; want %q, %v", got, ok, tt.want, tt.wantOK)
			}
		})
	}
}

func TestTheStandDownDetailRidesTheContext(t *testing.T) {
	cases := []struct {
		name   string
		ctx    context.Context
		want   string
		stated bool
	}{
		{name: "a stated detail", ctx: WithStandDownDetail(context.Background(), "parked after its idle grace"), want: "parked after its idle grace", stated: true},
		{name: "no detail", ctx: context.Background()},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			got, stated := StandDownDetailOf(tc.ctx)

			// Assert
			if got != tc.want || stated != tc.stated {
				t.Fatalf("StandDownDetailOf = %q, %v; want %q, %v", got, stated, tc.want, tc.stated)
			}
		})
	}
}

func TestEveryStartCauseSaysWhetherItIsForWork(t *testing.T) {
	work := map[StartCause]bool{
		StartPrompt: true, StartColdGateAnswer: false, StartCreate: true, StartFork: true,
		StartThread: true, StartMerge: true, StartCompaction: true,
		StartRelaunch: false, StartKeepalive: false, StartBoot: false, StartTakeover: false,
		StartRestart: false, StartRebind: false, StartSettings: false, StartSwap: false, StartUnstated: false,
		StartMergeLeftLine: false,
	}
	for cause, want := range work {
		t.Run(string(cause), func(t *testing.T) {
			// Act / Assert
			if got := cause.ForWork(); got != want {
				t.Fatalf("%s.ForWork() = %v, want %v", cause, got, want)
			}
		})
	}
}

func TestEveryStartCauseSaysWhetherTheUserStartedIt(t *testing.T) {
	user := map[StartCause]bool{
		StartRestart: true, StartRelaunch: true, StartRebind: true, StartSwap: true, StartColdGateAnswer: true,
		StartPrompt: false, StartKeepalive: false, StartBoot: false, StartTakeover: false, StartSettings: false, StartMerge: false,
		StartMergeLeftLine: true,
	}
	for cause, want := range user {
		t.Run(string(cause), func(t *testing.T) {
			// Act / Assert
			if got := cause.UserStarted(); got != want {
				t.Fatalf("%s.UserStarted() = %v, want %v", cause, got, want)
			}
		})
	}
}

func TestEveryStandDownReasonSaysWhetherAStandingColdGateOutlivesIt(t *testing.T) {
	keeps := map[StandDownReason]bool{
		StandDownKeepaliveCycle: true, StandDownHibernate: true, StandDownCacheLapse: true, StandDownFold: true,
		StandDownColdGate: true, StandDownSettingsVisit: true, StandDownIdle: true, StandDownCacheCold: true,
		StandDownMergeQueued: true,
		StandDownKill:        false, StandDownRebind: false, StandDownHandover: false, StandDownShutdown: false,
		StandDownLanded: false, StandDownReplaced: false, StandDownUnstated: false,
	}
	for reason, want := range keeps {
		t.Run(string(reason), func(t *testing.T) {
			// Act / Assert
			if got := reason.KeepsColdGate(); got != want {
				t.Fatalf("%s.KeepsColdGate() = %v, want %v", reason, got, want)
			}
		})
	}
}
