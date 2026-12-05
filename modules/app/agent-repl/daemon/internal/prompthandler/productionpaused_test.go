package prompthandler

import (
	"context"
	"errors"
	"path/filepath"
	"reflect"
	"slices"
	"strings"
	"testing"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/ids"
	"agent-repld/internal/prompts"
	"agent-repld/internal/wsm"
)

// pausedSince is when the harness's production checks were paused.
var pausedSince = time.Date(2026, 11, 25, 12, 0, 0, 0, time.UTC)

// asProductionMediator makes theWorkspace its repository's lead, whose
// production checks are PAUSED or running.
func asProductionMediator(h *harness, paused bool) {
	h.production.leadOf, h.production.leadRepo = theWorkspace, "/repos/one/.git"
	if paused {
		h.production.pause = wsm.ProductionPause{Paused: true, Since: pausedSince}
	}
}

func TestAPausedProductionMediatorsPromptOpensWithThePauseNote(t *testing.T) {
	// Arrange
	h := newHarness(t)
	asProductionMediator(h, true)

	// Act
	_, err := h.submit("what are you doing?")

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if got, want := forwardedTexts(t, h), []string{prompts.Wrap("paused since: 2026-11-25T12:00:00Z\n\n"), "what are you doing?"}; !reflect.DeepEqual(got, want) {
		t.Fatalf("forwarded blocks = %q, want %q", got, want)
	}
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opProductionPaused}); !ok || rec.Context["repo"] != "/repos/one/.git" {
		t.Fatalf("records = %+v, want the note at INFO naming the repository", h.log.Records())
	}
}

func TestAPromptCarriesNoPauseNoteUnlessItsMediatorsChecksArePaused(t *testing.T) {
	cases := []struct {
		name    string
		arrange func(h *harness)
		origin  conversationv1.PromptOrigin
	}{
		{name: "a mediator whose checks run", arrange: func(h *harness) { asProductionMediator(h, false) },
			origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		{name: "a workspace that is no production mediator", arrange: func(*harness) {},
			origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		{name: "a daemon-born brief to a paused mediator", arrange: func(h *harness) { asProductionMediator(h, true) },
			origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			tc.arrange(h)

			// Act
			_, err := h.h.Submit(context.Background(), theWorkspace, userSaid("hello"), "key-1", tc.origin, nil, wsm.DeliveryOrdinary, nil)

			// Assert
			if err != nil {
				t.Fatalf("Submit: %v", err)
			}
			if got := forwardedTexts(t, h); !reflect.DeepEqual(got, []string{"hello"}) {
				t.Fatalf("forwarded blocks = %q, want the words alone", got)
			}
		})
	}
}

func TestAPauseNoteThatCannotBeReadForwardsNothing(t *testing.T) {
	// Arrange
	cause := errors.New("the state database is locked")
	h := newHarness(t)
	h.production.leadErr = cause

	// Act
	_, err := h.submit("hello")

	// Assert
	if !errors.Is(err, cause) || len(h.queue.forwarded()) != 0 {
		t.Fatalf("Submit = %v, forwarded %d; want the cause and nothing forwarded", err, len(h.queue.forwarded()))
	}
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opProductionPaused,
		Message: "could not read whether the workspace leads a repository whose production checks are paused; the prompt was not forwarded"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", h.log.Records())
	}
}

func TestOnlyTheUsersOwnPromptPausesItsLeadsProductionChecks(t *testing.T) {
	agent := ids.WorkspaceID("ws-agent")
	cases := []struct {
		name   string
		origin conversationv1.PromptOrigin
		sentBy *ids.WorkspaceID
		want   []ids.WorkspaceID
	}{
		{name: "the user's prompt pauses them", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT, want: []ids.WorkspaceID{theWorkspace}},
		{name: "another workspace's agent's prompt pauses nothing", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_AGENT_SENT, sentBy: &agent},
		{name: "a daemon-born brief pauses nothing", origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)

			// Act
			_, err := h.h.Submit(context.Background(), theWorkspace, userSaid("hello"), "key-1", tc.origin, tc.sentBy, wsm.DeliveryOrdinary, nil)

			// Assert
			if err != nil || !slices.Equal(h.production.pausedFor(), tc.want) {
				t.Fatalf("Submit = %v, paused for %v; want %v", err, h.production.pausedFor(), tc.want)
			}
		})
	}
}

func TestAPauseForTheUserThatFailsStillForwardsThePrompt(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.production.pauseForUserErr = errors.New("the state database is locked")

	// Act
	_, err := h.submit("hello")

	// Assert
	if err != nil || !reflect.DeepEqual(forwardedTexts(t, h), []string{"hello"}) {
		t.Fatalf("Submit = %v, forwarded %q; want the prompt forwarded", err, forwardedTexts(t, h))
	}
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opProductionPaused,
		Message: "the user's prompt to the repository's lead could not pause its production checks; the prompt is forwarded unpaused"}); !ok {
		t.Fatalf("records = %+v, want the failure at ERROR", h.log.Records())
	}
}

func TestTheProductionPausedBriefSplicesItsStart(t *testing.T) {
	// Arrange
	dir := filepath.Join("..", "..", "..", "prompts")

	// Act
	note, err := productionPausedNote(dir, pausedSince)

	// Assert
	if err != nil || !strings.HasPrefix(note, prompts.MetaOpen) || !strings.Contains(note, "since 2026-11-25T12:00:00Z") {
		t.Fatalf("productionPausedNote = (%q, %v), want the meta-wrapped brief naming when the pause began", note, err)
	}
}
