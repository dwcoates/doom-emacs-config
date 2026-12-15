// Package feedorder is the ONE spelling of a feed row's order key
// (frontend.v1.FeedRowOrder.key), shared by the feed resolver that mints keys
// (resolve/feed, order.go) and the store's layout steps that repair stored
// ones (wsm), so a key a repair writes is exactly the key the resolver would
// have minted:
//
//	<class><at_ms:16 hex><ordinal:8 hex>   an entry base: a conversation place
//	<base>.<n:8 hex>                       a follower of that base
//	~<at_ms:16 hex><n:8 hex>               a pinned row (ClassPin)
//
// The fixed-width hex fields make key order the numeric order of the places,
// and '.' (0x2E) sorts below every hex digit, so a follower lands between its
// base and the next entry.
package feedorder

import (
	"fmt"
	"strconv"
	"strings"

	frontendv1 "agentrepl/proto/frontend/v1"
)

// The plane classes a key leads with.
const (
	// ClassInherited is a fork's inherited past, which sorts before
	// everything the fork produced.
	ClassInherited byte = '1'
	// ClassOwn is the workspace's own conversation, history and live alike.
	ClassOwn byte = '2'
	// ClassPin is a pinned row's (frontend.v1 FeedRowOrder.pinned), which
	// sorts after every plane class, so a pinned row stands below every
	// placed row of its feed.
	ClassPin byte = '~'
)

// IsPin reports whether KEY is a pinned row's key.
func IsPin(key string) bool {
	return key != "" && key[0] == ClassPin
}

// RowOrder is the order a row keyed at KEY carries: the key, stated pinned
// exactly when it is a pin key, so the pinned condition can never disagree
// with the key a reader sorts by. The resolver stamps it on every row it
// publishes, and a layout step re-keying a stored row writes it into the row.
func RowOrder(key string) *frontendv1.FeedRowOrder {
	order := &frontendv1.FeedRowOrder{Key: key}
	if IsPin(key) {
		order.Pinned = &frontendv1.FeedRowOrderPinned{}
	}
	return order
}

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

// atMsWidth is the width of a base's moment field, which follows its class.
const atMsWidth = 16

// AtMs answers the moment a key's base was minted at: the AT_MS field of an
// entry base, an entry's row or a follower of either. A key that is a bare
// class (a replay's base when its feed held nothing to follow) has no moment,
// and answers false. A key too short to hold the field, or whose field is not
// hex, is an error.
func AtMs(key string) (int64, bool, error) {
	if len(key) == 1 {
		return 0, false, nil
	}
	if len(key) < 1+atMsWidth {
		return 0, false, fmt.Errorf("the order key %q is too short to carry a moment", key)
	}
	at, err := strconv.ParseUint(key[1:1+atMsWidth], 16, 63)
	if err != nil {
		return 0, false, fmt.Errorf("the order key %q carries no readable moment: %w", key, err)
	}
	return int64(at), true, nil
}
