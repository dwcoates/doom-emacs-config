package classifier

import (
	"context"
	"fmt"
	"strings"

	"agent-repld/internal/envc"
	"agent-repld/internal/headless"
)

// BriefImperative is the imperative question's brief, read from the prompts
// directory AT USE TIME, as BriefRouting is.
const BriefImperative = "imperative-prompt-classifier"

// The two answer tokens the brief instructs the model to reply with, spliced
// into the brief from here so the question and the answer parser cannot
// drift apart.
const (
	// TokenImperative is the answer for a message that purely asks for work.
	TokenImperative = "PROMPT_IMPERATIVE"
	// TokenOther is the answer for every other message: a question, a mix of
	// a question and a request, or a remark.
	TokenOther = "PROMPT_OTHER"
)

// ImperativeSite is the guard site name the imperative judge's run asks under.
const ImperativeSite = "classifier"

// ImperativeVerdict is the judge's answer.
type ImperativeVerdict struct {
	// Imperative reports that the message PURELY asks for work to be done:
	// no question in it and nothing else it asks for.
	Imperative bool
	// Reason is the evidence the verdict carries.
	Reason string
}

// ImperativeJudge decides whether a prompt is purely imperative. An error is
// not a verdict: the caller records it and takes the path a prompt that is
// not imperative takes.
type ImperativeJudge interface {
	// Imperative judges one message.
	Imperative(ctx context.Context, text string) (ImperativeVerdict, error)
}

// The evidence the imperative judges state.
const (
	imperativeReason      = "the imperative classifier answered imperative"
	notImperativeReason   = "the imperative classifier answered other"
	fakeImperativeReason  = "the scripted classifier saw no question in the prompt"
	fakeInterrogateReason = "the scripted classifier saw a question in the prompt"
)

// interrogativeOpeners are the words a message opens with when it asks a
// question. The `-fake` judge's whole rule, with a question mark anywhere.
var interrogativeOpeners = []string{
	"who", "whom", "whose", "what", "when", "where", "why", "which", "how",
	"is", "are", "was", "were", "do", "does", "did", "can", "could", "would",
	"should", "will", "shall", "may", "might", "has", "have", "had",
}

// NewImperative builds the real judge: a headless vendor run, refused by guard
// when vendor calls are forbidden.
func NewImperative(guard envc.VendorGuard, runner headless.Runner, promptsDir string) ImperativeJudge {
	return newVendorJudge(guard, runner, promptsDir)
}

// NewFakeImperative builds the `-fake` judge: a message with no question mark
// that does not open with an interrogative word is imperative. It invokes
// nothing.
func NewFakeImperative() ImperativeJudge {
	return fakeJudge{}
}

func (fakeJudge) Imperative(_ context.Context, text string) (ImperativeVerdict, error) {
	if strings.Contains(text, "?") {
		return ImperativeVerdict{Reason: fakeInterrogateReason}, nil
	}
	fields := strings.Fields(text)
	if len(fields) > 0 {
		first := strings.ToLower(strings.Trim(fields[0], ".,!;:\"'"))
		for _, word := range interrogativeOpeners {
			if first == word {
				return ImperativeVerdict{Reason: fakeInterrogateReason}, nil
			}
		}
	}
	return ImperativeVerdict{Imperative: true, Reason: fakeImperativeReason}, nil
}

func (j *vendorJudge) Imperative(ctx context.Context, text string) (ImperativeVerdict, error) {
	if err := j.guard.Check(ImperativeSite); err != nil {
		return ImperativeVerdict{}, fmt.Errorf("classify the prompt as imperative: %w", err)
	}
	if j.headless == nil || j.headless.Bin() == "" {
		return ImperativeVerdict{}, fmt.Errorf("classify the prompt as imperative: no vendor binary is configured")
	}
	brief, err := j.load(j.promptsDir, BriefImperative)
	if err != nil {
		return ImperativeVerdict{}, fmt.Errorf("read the %s brief: %w", BriefImperative, err)
	}
	question, err := j.splice(brief, map[string]string{
		"token_imperative": TokenImperative,
		"token_other":      TokenOther,
		"message":          text,
	})
	if err != nil {
		return ImperativeVerdict{}, fmt.Errorf("splice the %s brief: %w", BriefImperative, err)
	}
	out, err := j.run(ctx, question)
	if err != nil {
		return ImperativeVerdict{}, fmt.Errorf("run the imperative classifier: %w", err)
	}
	switch strings.TrimSpace(out) {
	case TokenImperative:
		return ImperativeVerdict{Imperative: true, Reason: imperativeReason}, nil
	case TokenOther:
		return ImperativeVerdict{Reason: notImperativeReason}, nil
	default:
		return ImperativeVerdict{}, fmt.Errorf("the imperative classifier answered %q, which is neither %s nor %s",
			strings.TrimSpace(out), TokenImperative, TokenOther)
	}
}
