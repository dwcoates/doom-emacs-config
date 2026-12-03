package classifier

import "strings"

// answerToken is the token a classifier's answer ends on: its last non-blank
// line, trimmed. A brief asks for the token alone, but a model sometimes
// writes a line of reasoning before it, so the contract every classifier
// brief states is that the token stands alone on the answer's LAST line and
// whatever precedes it is not read. The caller still matches the result
// against its own tokens and fails on anything else.
func answerToken(out string) string {
	lines := strings.Split(strings.TrimSpace(out), "\n")
	return strings.TrimSpace(lines[len(lines)-1])
}
