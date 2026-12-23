package workspace

import (
	"reflect"
	"strings"
	"testing"

	"zettel/daemon/internal/wsm"
)

// titlingOf is a titling question over HELD labels (urls https://h/<i>) and
// FRESH new urls.
func titlingOf(held []string, fresh ...string) linkTitling {
	links := make([]wsm.WorkspaceLink, len(held))
	for i, label := range held {
		links[i] = wsm.WorkspaceLink{URL: "https://h/" + string(rune('a'+i)), Label: label}
	}
	return newLinkTitling(links, fresh)
}

func TestLinkTitlingListsHeldThenNewLinksNumbered(t *testing.T) {
	// Arrange.
	titling := titlingOf([]string{"The design doc"}, "https://n/1")

	// Act.
	got := titling.listing()

	// Assert.
	want := "LINK 1 HELD https://h/a LABEL The design doc\nLINK 2 NEW https://n/1"
	if got != want {
		t.Fatalf("listing = %q, want %q", got, want)
	}
}

func TestLinkTitlingParsesAValidAnswer(t *testing.T) {
	tests := []struct {
		name   string
		held   []string
		fresh  []string
		answer string
		want   map[int]string
	}{
		{name: "each new link titled", held: []string{"The design doc"}, fresh: []string{"https://n/1"},
			answer: "2: Discussing determinism of Game Review", want: map[int]string{1: "Discussing determinism of Game Review"}},
		{name: "a held link retitled beside the new one", held: []string{"Discussing determinism"}, fresh: []string{"https://n/1"},
			answer: "1: Discussing determinism with Marcos\n2: Discussing determinism with Dmitry",
			want:   map[int]string{0: "Discussing determinism with Marcos", 1: "Discussing determinism with Dmitry"}},
		{name: "quotes, a full stop, blank lines and spacing are dropped", fresh: []string{"https://n/1"},
			answer: "\n  1 :  \"The Game Review design doc.\"  \n\n", want: map[int]string{0: "The Game Review design doc"}},
		{name: "two held links already alike block nothing they do not touch", held: []string{"Response link x", "Response link x"}, fresh: []string{"https://n/1"},
			answer: "3: The Game Review design doc", want: map[int]string{2: "The Game Review design doc"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			titling := titlingOf(tt.held, tt.fresh...)

			// Act.
			got, err := titling.parse(tt.answer)

			// Assert.
			if err != nil || !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("parse = %v, %v; want %v", got, err, tt.want)
			}
		})
	}
}

func TestLinkTitlingRefusesAnInvalidAnswer(t *testing.T) {
	tests := []struct {
		name    string
		answer  string
		wantErr string
	}{
		{name: "a line not of the shape", answer: "The design doc", wantErr: "is not `<number>: <title>`"},
		{name: "a number no link has", answer: "3: The Game Review doc", wantErr: "names no listed link"},
		{name: "a link titled twice", answer: "2: The Game Review doc\n2: Another Game Review doc", wantErr: "titled more than once"},
		{name: "a title the menu does not draw", answer: "2: Doc", wantErr: "is not one the menu draws"},
		{name: "a new link left untitled", answer: "1: The renamed held doc", wantErr: "the new link 2 is not titled"},
		{name: "a new title reading like a held label", answer: "2: the design DOC", wantErr: "would both read"},
		{name: "two titles reading alike", answer: "1: Game Review doc\n2: Game Review doc", wantErr: "would both read"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			titling := titlingOf([]string{"The design doc"}, "https://n/1")

			// Act.
			_, err := titling.parse(tt.answer)

			// Assert.
			if err == nil || !strings.Contains(err.Error(), tt.wantErr) {
				t.Fatalf("parse = %v, want an error containing %q", err, tt.wantErr)
			}
		})
	}
}

func TestLinkTitlingWritesAddsAndChangedRetitles(t *testing.T) {
	// Arrange: the held "Same label" is titled as it already reads, so it is
	// no retitle; the pull request's new link names its pull request.
	titling := titlingOf([]string{"Discussing determinism", "Same label"}, "https://github.com/o/r/pull/7")
	titles := map[int]string{0: "Discussing determinism with Marcos", 1: "Same label", 2: "Fix the Game Review cache"}

	// Act.
	adds, retitles := titling.writes(titles)

	// Assert.
	wantAdds := []wsm.LinkAdd{{URL: "https://github.com/o/r/pull/7", Label: "Fix the Game Review cache", PullRequest: &wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 7}}}
	wantRetitles := []wsm.LinkRetitle{{URL: "https://h/a", Label: "Discussing determinism with Marcos", From: "Discussing determinism"}}
	if !reflect.DeepEqual(adds, wantAdds) || !reflect.DeepEqual(retitles, wantRetitles) {
		t.Fatalf("writes = %+v, %+v; want %+v, %+v", adds, retitles, wantAdds, wantRetitles)
	}
}
