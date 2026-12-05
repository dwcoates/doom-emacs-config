// Package shorthash shortens a commit or a content hash for a person to read.
package shorthash

// Of is the hash SHA's first n characters, the whole of it when it is no
// longer: the one way the daemon shortens a commit or a content hash for a
// person to read (TestNoHashIsAbbreviatedOutsideAbbrev).
func Of(sha string, n int) string {
	if len(sha) > n {
		return sha[:n]
	}
	return sha
}
