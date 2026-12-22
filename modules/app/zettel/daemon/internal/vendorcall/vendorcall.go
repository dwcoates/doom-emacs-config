// Package vendorcall is one vendor call of a one-shot run as plain numbers:
// its model and the tokens it used. It holds no proto, so a program that runs
// the vendor CLI (internal/headless) and is not the daemon states what it
// spent without importing a core package; the daemon files these calls as
// spend entries (vendorspend.TallyHeadless).
package vendorcall

// Tokens is a call's usage, by kind.
type Tokens struct {
	UncachedInput uint64
	CacheRead     uint64
	CacheWrite5M  uint64
	CacheWrite1H  uint64
	Output        uint64
}

// Call is one vendor call of a one-shot run: its model and its usage.
type Call struct {
	Model  string
	Tokens Tokens
}
