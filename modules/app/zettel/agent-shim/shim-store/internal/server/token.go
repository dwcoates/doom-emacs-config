package server

import (
	"crypto/rand"
	"crypto/sha256"
	"encoding/hex"
	"fmt"
	"strings"
	"sync"
)

// tokenBytes is the minted token's entropy: 128 bits, hex-encoded.
const tokenBytes = 16

// lifeBytes is a store process's life id: 64 random bits, hex-encoded, drawn
// once per process and carried as every token's prefix.
const lifeBytes = 8

// tokenEntry is what a minted token resolves to: the book the watch follows,
// and the global write ordinal the opening page was read at.
type tokenEntry struct {
	agentID string
	pinSeq  uint64
}

// tokenRegistry mints and consumes watch tokens.
//
// IN MEMORY AND SINGLE-USE, BOTH DELIBERATELY. A token is a capability minted
// at one OpenAgentSession and spent by exactly one WatchAgentSession: a second
// watch on the same token, or any token from a previous store process, is
// refused, and the caller re-opens. Nothing here survives a restart, so "the
// store restarted" and "you already used this" are the same recovery for the
// caller.
//
// THE TWO ARE STILL TOLD APART IN THE STORE'S OWN RECORD. Every token carries
// the life id of the process that minted it (`<life>.<hex>`), so a token from a
// previous life is recognized as such (previousLife): the store records its own
// restart's aftermath at INFO, a designed case, while a token this life never
// minted or already spent stays a refusal at WARN, a caller defect.
type tokenRegistry struct {
	life    string
	mu      sync.Mutex
	entries map[string]tokenEntry
}

// newTokenRegistry draws this process's life id. crypto/rand never fails on a
// supported platform (it crashes the program instead), so a returned error is
// an invariant broken, and the store refuses to run without a life id.
func newTokenRegistry() *tokenRegistry {
	raw := make([]byte, lifeBytes)
	if _, err := rand.Read(raw); err != nil {
		panic(fmt.Sprintf("shim-store server: drawing the store's life id: %v", err))
	}
	return &tokenRegistry{life: hex.EncodeToString(raw), entries: map[string]tokenEntry{}}
}

// mint returns a fresh random token, `<life>.<32 hex>`, bound to agentID at
// pinSeq.
func (r *tokenRegistry) mint(agentID string, pinSeq uint64) (string, error) {
	raw := make([]byte, tokenBytes)
	if _, err := rand.Read(raw); err != nil {
		return "", fmt.Errorf("shim-store server: minting a watch token: %w", err)
	}
	token := r.life + "." + hex.EncodeToString(raw)
	r.mu.Lock()
	defer r.mu.Unlock()
	r.entries[token] = tokenEntry{agentID: agentID, pinSeq: pinSeq}
	return token, nil
}

// consume resolves a token and RETIRES it in the same critical section, so two
// concurrent watches on one token cannot both succeed.
func (r *tokenRegistry) consume(token string) (tokenEntry, bool) {
	r.mu.Lock()
	defer r.mu.Unlock()
	entry, ok := r.entries[token]
	if !ok {
		return tokenEntry{}, false
	}
	delete(r.entries, token)
	return entry, true
}

// previousLife reports whether token was minted by a previous life of this
// store: it parses as `<life>.<hex>` with a well-formed life id that is not
// this registry's. A dotless or malformed token is not a previous life's.
func (r *tokenRegistry) previousLife(token string) bool {
	life, rest, ok := strings.Cut(token, ".")
	if !ok || life == r.life || !isHex(life, 2*lifeBytes) || !isHex(rest, 2*tokenBytes) {
		return false
	}
	return true
}

// isHex reports whether s is exactly n lowercase hex digits.
func isHex(s string, n int) bool {
	if len(s) != n {
		return false
	}
	for _, c := range s {
		if (c < '0' || c > '9') && (c < 'a' || c > 'f') {
			return false
		}
	}
	return true
}

// outstanding is the number of minted, unspent tokens. Diagnostics only.
func (r *tokenRegistry) outstanding() int {
	r.mu.Lock()
	defer r.mu.Unlock()
	return len(r.entries)
}

// tokenHash is the only form of a token that may be logged: a sha256 prefix.
// The token itself is a capability, and a log is not a place to publish one.
func tokenHash(token string) string {
	sum := sha256.Sum256([]byte(token))
	return hex.EncodeToString(sum[:])[:12]
}
