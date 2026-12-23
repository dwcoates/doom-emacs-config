package suites

import (
	"slices"
	"testing"

	"zettel/testrun/roster"
	"zettel/testrun/testenv"
)

func TestOnlyASourceReadingSuitesChunksAreToldWhatGitIgnores(t *testing.T) {
	named := testenv.IgnoredFile + "=/w/ignored.json"
	tests := []struct {
		name  string
		reuse *roster.Reuse
		list  string
		want  []string
	}{
		{name: "a suite reading sources alone", reuse: &roster.Reuse{SourcesOnly: true}, list: "/w/ignored.json", want: []string{named}},
		{name: "any other keyed suite", reuse: &roster.Reuse{}, list: "/w/ignored.json"},
		{name: "a never-reused suite", list: "/w/ignored.json"},
		{name: "a plan no run will execute", reuse: &roster.Reuse{SourcesOnly: true}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			l := Layout{Module: "/m", Work: "/w", IgnoredList: tt.list}
			s := roster.Suite{Name: "scans", Kind: roster.GoModule, Path: "scans", Reuse: tt.reuse}

			// Act
			p := moduleBuild(l, s.Name, "/m/scans", "", false).pkgOf(l, s, ".")

			// Assert
			if !slices.Equal(p.ChunkEnv, tt.want) {
				t.Fatalf("ChunkEnv = %v, want %v", p.ChunkEnv, tt.want)
			}
		})
	}
}
