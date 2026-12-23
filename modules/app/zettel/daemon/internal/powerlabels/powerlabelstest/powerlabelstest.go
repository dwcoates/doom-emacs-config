// Package powerlabelstest is a scripted powerlabels.Reader for tests.
package powerlabelstest

import "zettel/daemon/internal/powerlabels"

// Reader answers the labels it holds.
type Reader struct {
	Labels powerlabels.Labels
}

// AC is a reader of a host on AC power in its standard energy mode.
func AC() *Reader {
	return &Reader{Labels: powerlabels.Labels{Source: "ac", Mode: powerlabels.ModeStandard}}
}

// Read implements powerlabels.Reader.
func (r *Reader) Read() powerlabels.Labels { return r.Labels }
