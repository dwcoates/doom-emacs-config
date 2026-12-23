package main

import (
	"testing"

	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/resolve/topbar"
)

func TestColumnsFanHandsTheColumnsToTheTrackerAndTheTitleToTheRoster(t *testing.T) {
	cases := []struct {
		name    string
		columns topbar.SharedColumns
	}{
		{name: "a title", columns: topbar.SharedColumns{Title: "Fix the footer.", Tokens: "12k", Model: "Sonnet"}},
		{name: "a retracted title", columns: topbar.SharedColumns{Tokens: "12k"}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			var children topbar.SharedColumns
			title := "unstated"
			fan := columnsFan{
				children: func(_ ids.WorkspaceID, c topbar.SharedColumns) { children = c },
				title:    func(_ ids.WorkspaceID, s string) { title = s },
			}

			// Act.
			fan.SetSharedColumns("w1", tc.columns)

			// Assert.
			if children != tc.columns || title != tc.columns.Title {
				t.Fatalf("children = %+v, title = %q, want %+v", children, title, tc.columns)
			}
		})
	}
}
