package classifier

import (
	"os"
	"regexp"
	"testing"
)

func TestAnswerToken(t *testing.T) {
	tests := []struct {
		name string
		out  string
		want string
	}{
		{name: "the token alone", out: TokenHold, want: TokenHold},
		{name: "the token padded", out: " \t" + TokenHold + " \n", want: TokenHold},
		{name: "reasoning then a blank line then the token", out: "Duplicate message; doubt → pass through.\n\n" + TokenAfterToolCall, want: TokenAfterToolCall},
		{name: "reasoning on the line before the token", out: "Bears on the running work.\n" + TokenInterrupt + "\n", want: TokenInterrupt},
		{name: "carriage-return line ends", out: "reasoning\r\n" + TokenOther + "\r\n", want: TokenOther},
		{name: "a token followed by prose is the prose", out: TokenHold + "\nbecause it is unrelated", want: "because it is unrelated"},
		{name: "an empty answer", out: "  \n ", want: ""},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got := answerToken(tt.out)
			// Assert
			if got != tt.want {
				t.Fatalf("answerToken(%q) = %q, want %q", tt.out, got, tt.want)
			}
		})
	}
}

// TestClassifierParsersShareAnswerToken pins that every classifier reads its
// model's answer through answerToken, so a parser hand-rolled at one site
// cannot drift back to rejecting reasoning before the token.
func TestClassifierParsersShareAnswerToken(t *testing.T) {
	for _, file := range []string{"vendor.go", "imperative.go"} {
		t.Run(file, func(t *testing.T) {
			// Arrange
			src, err := os.ReadFile(file)
			if err != nil {
				t.Fatalf("read %s: %v", file, err)
			}
			// Assert
			if !regexp.MustCompile(`switch answerToken\(out\) \{`).Match(src) {
				t.Fatalf("%s does not switch on answerToken(out)", file)
			}
			if regexp.MustCompile(`switch strings\.TrimSpace\(out\)`).Match(src) {
				t.Fatalf("%s still hand-rolls its answer parsing", file)
			}
		})
	}
}
