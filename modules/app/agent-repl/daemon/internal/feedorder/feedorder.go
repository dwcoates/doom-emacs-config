// Package feedorder is the ONE spelling of a feed row's order key
// (frontend.v1.FeedRowOrder.key), shared by the feed resolver that mints keys
// (resolve/feed, order.go) and the store's layout steps that repair stored
// ones (wsm), so a key a repair writes is exactly the key the resolver would
// have minted:
//
//	<class><at_ms:16 hex><ordinal:8 hex>   an entry base: a conversation place
//	<base>.<n:8 hex>                       a follower of that base
//
// The fixed-width hex fields make key order the numeric order of the places,
// and '.' (0x2E) sorts below every hex digit, so a follower lands between its
// base and the next entry.
package feedorder

import (
	"fmt"
	"strconv"
	"strings"
)

// The plane classes a key leads with.
const (
	// ClassInherited is a fork's inherited past, which sorts before
	// everything the fork produced.
	ClassInherited byte = '1'
	// ClassOwn is the workspace's own conversation, history and live alike.
	ClassOwn byte = '2'
)

// FollowSep separates a follower's base from its follow count.
const FollowSep = '.'

// EntryBase is the base every row drawn at one conversation place shares:
// CLASS, then the place's AT_MS and ORDINAL.
func EntryBase(class byte, atMs int64, ordinal uint32) string {
	return fmt.Sprintf("%c%016x%08x", class, uint64(atMs), ordinal)
}

// Follower is the key of BASE's Nth follower.
func Follower(base string, n uint32) string {
	return fmt.Sprintf("%s%c%08x", base, FollowSep, n)
}

// SplitFollower answers the base and follow count of follower KEY, and false
// when KEY is no follower. A follower whose count cannot be read is an error.
func SplitFollower(key string) (string, uint32, bool, error) {
	i := strings.IndexByte(key, FollowSep)
	if i < 0 {
		return "", 0, false, nil
	}
	n, err := strconv.ParseUint(key[i+1:], 16, 32)
	if err != nil {
		return "", 0, true, fmt.Errorf("the order key %q has no follow count: %w", key, err)
	}
	return key[:i], uint32(n), true, nil
}
