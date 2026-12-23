package classifier

import (
	"context"
	"errors"
	"strings"
	"testing"

	"zettel/daemon/internal/vendorcall"

	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/prompts"
)

func TestFakeImperative(t *testing.T) {
	tests := []struct {
		name   string
		prompt string
		want   bool
	}{
		{name: "a plain command", prompt: "rename the helper to loadAll", want: true},
		{name: "a list of commands", prompt: "add the test.\nthen commit it.", want: true},
		{name: "a question mark anywhere", prompt: "rename the helper, ok?", want: false},
		{name: "an interrogative opener without a question mark", prompt: "Why does the helper load twice", want: false},
		{name: "an opener that only starts a longer word", prompt: "isolate the helper", want: true},
		{name: "an empty prompt", prompt: "", want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			j := NewFakeImperative()
			// Act
			got, err := j.Imperative(context.Background(), tt.prompt)
			// Assert
			if err != nil {
				t.Fatalf("Imperative: %v", err)
			}
			if got.Imperative != tt.want || got.Reason == "" {
				t.Fatalf("verdict = %+v, want imperative %v with a reason", got, tt.want)
			}
		})
	}
}

// imperativeBrief is the loaded brief every imperative-judge subject is
// served, so no test reads the prompts directory.
var imperativeBrief = prompts.Prompt{
	Name:         BriefImperative,
	Body:         "{{token_imperative}} {{token_other}} {{message}}",
	Placeholders: []string{"token_imperative", "token_other", "message"},
}

// imperativeJudge builds a vendor judge whose run answers OUT and RUNERR, and
// records the question the model was handed.
func imperativeJudge(t *testing.T, out string, runErr error, asked *string) *vendorJudge {
	t.Helper()
	guard := permissiveGuard(t)
	j := newVendorJudge(guard, headless.New(guard, "fake-claude", func(string, []vendorcall.Call) {}), "unused")
	j.load = func(string, string) (prompts.Prompt, error) { return imperativeBrief, nil }
	j.splice = func(_ prompts.Prompt, values map[string]string) (string, error) {
		return values["token_imperative"] + "|" + values["token_other"] + "|" + values["message"], nil
	}
	j.run = func(_ context.Context, question string) (string, error) {
		*asked = question
		return out, runErr
	}
	return j
}

func TestVendorImperativeReadsTheModelsAnswer(t *testing.T) {
	tests := []struct {
		name string
		out  string
		want bool
	}{
		{name: "the imperative token", out: " " + TokenImperative + "\n", want: true},
		{name: "the other token", out: TokenOther, want: false},
		{name: "reasoning before the token", out: "Asks for work only.\n\n" + TokenImperative, want: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var asked string
			j := imperativeJudge(t, tt.out, nil, &asked)
			// Act
			got, err := j.Imperative(context.Background(), "fix the bug")
			// Assert
			if err != nil || got.Imperative != tt.want {
				t.Fatalf("Imperative = %+v, %v; want imperative %v", got, err, tt.want)
			}
			if want := TokenImperative + "|" + TokenOther + "|fix the bug"; asked != want {
				t.Fatalf("asked %q, want the brief spliced as %q", asked, want)
			}
		})
	}
}

func TestVendorImperativeFailsLoudly(t *testing.T) {
	tests := []struct {
		name    string
		out     string
		runErr  error
		wantErr string
	}{
		{name: "an answer that is neither token", out: "maybe", wantErr: "neither"},
		{name: "a token followed by prose", out: TokenImperative + "\nit asks for work", wantErr: "neither"},
		{name: "a run that fails", runErr: errors.New("exec died"), wantErr: "exec died"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			var asked string
			j := imperativeJudge(t, tt.out, tt.runErr, &asked)
			// Act
			got, err := j.Imperative(context.Background(), "fix the bug")
			// Assert
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) || got.Imperative {
				t.Fatalf("Imperative = %+v, %v; want an error naming %q", got, err, tt.wantErr)
			}
		})
	}
}

func TestVendorImperativeRefusesUnderTheVendorGuard(t *testing.T) {
	// Arrange
	var asked string
	j := imperativeJudge(t, TokenImperative, nil, &asked)
	j.guard = forbiddingGuard(t)

	// Act
	got, err := j.Imperative(context.Background(), "fix the bug")

	// Assert: nothing was asked of the model.
	if err == nil || got.Imperative || asked != "" {
		t.Fatalf("Imperative = %+v, %v (asked %q); want a refusal before any run", got, err, asked)
	}
}
