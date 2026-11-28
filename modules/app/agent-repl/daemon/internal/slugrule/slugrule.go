// Package slugrule holds the limits of a workspace name's slug: the one place
// the daemon's naming call, its validator and the names the daemon mints
// itself (the production mediator's children) read them from. The rule's
// wording is prompts/workspace-name-rule.md, which every brief that asks an
// agent for a workspace name splices in.
package slugrule

import "strings"

const (
	// WordLimit is the "4 words max" the naming rule states. Raised from
	// three (owner ruling, 2026-10-11).
	WordLimit = 4
	// MaxLen bounds the slug's length in characters.
	MaxLen = 40
)

// WordCount counts the words in a naming answer: its runs of ASCII letters
// and digits.
func WordCount(answer string) int {
	return len(strings.FieldsFunc(answer, func(r rune) bool {
		return !(r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9')
	}))
}

// Fits reports whether SLUG is within both limits.
func Fits(slug string) bool {
	return WordCount(slug) <= WordLimit && len(slug) <= MaxLen
}
