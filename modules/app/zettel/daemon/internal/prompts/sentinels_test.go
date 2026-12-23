package prompts

import (
	"testing"

	"zettel/daemon/internal/dlog"
)

func TestStripSentinelsRemovesTheSpanAndTheWhitespaceItLeaves(t *testing.T) {
	tests := []struct {
		name string
		in   string
		want string
	}{
		{
			name: "no sentinels",
			in:   "plain text",
			want: "plain text",
		},
		{
			name: "a span stored under another program name is removed too",
			in:   "before <!--earlier-name:meta-->injected<!--/earlier-name:meta--> after",
			want: "before after",
		},
		{
			name: "a marker naming no program is prose",
			in:   "write <!--:meta--> here",
			want: "write <!--:meta--> here",
		},
		{
			name: "span alone leaves nothing",
			in:   Wrap("injected"),
			want: "",
		},
		{
			name: "span on its own line leaves no blank line",
			in:   "before\n" + Wrap("injected") + "\nafter",
			want: "before\nafter",
		},
		{
			name: "span inline collapses to one space",
			in:   "before " + Wrap("injected") + " after",
			want: "before after",
		},
		{
			name: "span at the start takes its trailing whitespace",
			in:   Wrap("injected") + "\n\nafter",
			want: "after",
		},
		{
			name: "span at the end takes its leading whitespace",
			in:   "before\n\n" + Wrap("injected"),
			want: "before",
		},
		{
			name: "span with no surrounding whitespace closes up",
			in:   "a" + Wrap("injected") + "b",
			want: "ab",
		},
		{
			name: "two spans",
			in:   Wrap("one") + "\nkept\n" + Wrap("two") + "\nalso kept",
			want: "kept\nalso kept",
		},
		{
			name: "empty span",
			in:   "before\n" + Wrap("") + "\nafter",
			want: "before\nafter",
		},
		{
			name: "span carrying a newline",
			in:   "before\n" + Wrap("line one\nline two") + "\nafter",
			want: "before\nafter",
		},
		{
			name: "blank line preserved where no span was removed",
			in:   "a\n\nb",
			want: "a\n\nb",
		},
		{
			name: "empty input",
			in:   "",
			want: "",
		},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			got, err := StripSentinels(tc.in)

			// Assert.
			if err != nil {
				t.Fatalf("StripSentinels: %v", err)
			}
			if got != tc.want {
				t.Fatalf("StripSentinels = %q, want %q", got, tc.want)
			}
		})
	}
}

func TestStripSentinelsFailsOnAnUnbalancedMarker(t *testing.T) {
	tests := []struct {
		name string
		in   string
	}{
		{name: "open never closes", in: "a" + MetaOpen + "b"},
		{name: "close never opened", in: "a" + MetaClose + "b"},
		{name: "stray close before a balanced span", in: "a" + MetaClose + "b" + Wrap("c")},
		{name: "second open never closes", in: Wrap("a") + MetaOpen + "b"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			_, err := StripSentinels(tc.in)

			// Assert.
			if err == nil {
				t.Fatal("StripSentinels accepted an unbalanced marker")
			}
		})
	}
}

func TestWrapProducesAStrippableSpan(t *testing.T) {
	// Arrange: the daemon wraps its own injected spans with the same markers.
	text := "a " + Wrap("daemon note") + " b"

	// Act.
	got, err := StripSentinels(text)

	// Assert.
	if err != nil {
		t.Fatalf("StripSentinels: %v", err)
	}
	if got != "a b" {
		t.Fatalf("StripSentinels = %q, want %q", got, "a b")
	}
}

func TestStripSentinelsKeepsTheUserTextOfAMixedPrompt(t *testing.T) {
	// Arrange: an Emacs metaprompt injection around a user's own turn.
	text := Wrap("read the metaprompt") + "\n\nfix the bug in status.el\n\n" + Wrap("respond in full")

	// Act.
	got, err := StripSentinels(text)

	// Assert.
	if err != nil {
		t.Fatalf("StripSentinels: %v", err)
	}
	if got != "fix the bug in status.el" {
		t.Fatalf("StripSentinels = %q, want the user text alone", got)
	}
}

func TestSentinelStripperDrawsABalancedPromptStrippedAndRecordsNothing(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	strip := SentinelStripper(log)

	// Act
	got := strip("a " + Wrap("daemon note") + " b")

	// Assert
	if got != "a b" {
		t.Fatalf("drawn = %q, want %q", got, "a b")
	}
	if records := log.Records(); len(records) != 0 {
		t.Fatalf("records = %+v, want none", records)
	}
}

func TestSentinelStripperDrawsAnUnbalancedPromptUnstrippedAndRecordsIt(t *testing.T) {
	// Arrange
	log := dlog.NewTestLogger()
	strip := SentinelStripper(log)
	text := "a" + MetaOpen + "b"

	// Act
	got := strip(text)

	// Assert: the text is drawn as it stands, and the warning names the cause.
	if got != text {
		t.Fatalf("drawn = %q, want the text unstripped %q", got, text)
	}
	r, ok := dlog.FindRecord(log.Records(), dlog.RecordQuery{Level: "warn", Operation: "daemon.cmd.strip_sentinels"})
	if !ok {
		t.Fatalf("records = %+v, want the unbalanced prompt's warning", log.Records())
	}
	if r.Context["error"] == nil || r.Context["error"] == "" {
		t.Fatalf("warning context = %+v, want the parse error", r.Context)
	}
}
