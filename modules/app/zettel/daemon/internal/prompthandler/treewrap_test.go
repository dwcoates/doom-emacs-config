package prompthandler

import (
	"context"
	"errors"
	"path/filepath"
	"reflect"
	"strings"
	"testing"

	conversationv1 "zettel/proto/conversation/v1"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/prompts"
	"zettel/daemon/internal/wsm"
)

func TestAPromptOpensWithTheTreeWrapNoteWhileAWidthIsSet(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.treeWrap = 40

	// Act
	_, err := h.submit("what are you doing?")

	// Assert
	if err != nil {
		t.Fatalf("Submit: %v", err)
	}
	if got, want := forwardedTexts(t, h), []string{prompts.Wrap("trees at 40 columns\n\n"), "what are you doing?"}; !reflect.DeepEqual(got, want) {
		t.Fatalf("forwarded blocks = %q, want %q", got, want)
	}
	if rec, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "info", Operation: opTreeWrapTold}); !ok || rec.Context["columns"] != uint32(40) {
		t.Fatalf("records = %+v, want the note at INFO naming the columns", h.log.Records())
	}
}

func TestAPromptCarriesNoTreeWrapNoteUnlessAWidthIsSetAndTheOriginIsADirective(t *testing.T) {
	cases := []struct {
		name    string
		columns uint32
		origin  conversationv1.PromptOrigin
	}{
		{name: "no width set", columns: 0, origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT},
		{name: "a daemon-born brief to a workspace with a width", columns: 40, origin: conversationv1.PromptOrigin_PROMPT_ORIGIN_PRODUCTION_MEDIATION},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			h := newHarness(t)
			h.db.treeWrap = tc.columns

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

func TestATreeWrapNoteThatCannotBeReadForwardsNothing(t *testing.T) {
	// Arrange
	cause := errors.New("the state database is locked")
	h := newHarness(t)
	h.db.treeWrapErr = cause

	// Act
	_, err := h.submit("hello")

	// Assert
	if !errors.Is(err, cause) || len(h.queue.forwarded()) != 0 {
		t.Fatalf("Submit = %v, forwarded %d; want the cause and nothing forwarded", err, len(h.queue.forwarded()))
	}
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opTreeWrapTold, Message: "could not read the workspace's tree-wrap width; the prompt was not forwarded"}); !ok {
		t.Fatalf("records = %+v, want the read failure at ERROR", h.log.Records())
	}
}

func TestATreeWrapNoteWhoseBriefIsMissingForwardsNothing(t *testing.T) {
	// Arrange
	h := newHarness(t)
	h.db.treeWrap = 40
	h.h.deps.PromptsDir = t.TempDir()

	// Act
	_, err := h.submit("hello")

	// Assert
	if err == nil || len(h.queue.forwarded()) != 0 {
		t.Fatalf("Submit = %v, forwarded %d; want an error and nothing forwarded", err, len(h.queue.forwarded()))
	}
	if _, ok := dlog.FindRecord(h.log.Records(), dlog.RecordQuery{Level: "error", Operation: opTreeWrapTold}); !ok {
		t.Fatalf("records = %+v, want the compose failure at ERROR", h.log.Records())
	}
}

func TestTheTreeWrapBriefSplicesItsColumns(t *testing.T) {
	// Arrange
	dir := filepath.Join("..", "..", "..", "prompts")

	// Act
	note, err := treeWrapNote(dir, 40)

	// Assert
	if err != nil || !strings.HasPrefix(note, prompts.MetaOpen) || strings.Count(note, "40 columns") < 2 {
		t.Fatalf("treeWrapNote = (%q, %v), want the meta-wrapped brief naming 40 columns", note, err)
	}
}
