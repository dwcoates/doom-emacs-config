package workspace

import (
	"context"
	"errors"
	"reflect"
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/dlog"
	"agent-repld/internal/headless"
	"agent-repld/internal/ids"
	"agent-repld/internal/resolve/topbar"
	"agent-repld/internal/textline"
	"agent-repld/internal/wsm"
)

var (
	docLink    = wsm.WorkspaceLink{URL: "https://example.com/doc", Label: "The design doc", Shown: true}
	ticketLink = wsm.WorkspaceLink{URL: "https://example.com/ticket", Label: "The tracking ticket", Shown: true}
)

func TestLinkVerbsRecordAndRepublish(t *testing.T) {
	tests := []struct {
		name       string
		standing   []wsm.WorkspaceLink
		act        func(v Verbs) ([]wsm.WorkspaceLink, error)
		want       []wsm.WorkspaceLink
		wantTopbar []topbar.Link
		wantLine   string
	}{
		{name: "a set stores the link and hands the title it",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", docLink.URL, docLink.Label, false, "")
			},
			want: []wsm.WorkspaceLink{docLink}, wantTopbar: []topbar.Link{{Label: docLink.Label, URL: docLink.URL}}, wantLine: "set a link"},
		{name: "an owned set stores the link owned",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", docLink.URL, docLink.Label, true, "")
			},
			want: []wsm.WorkspaceLink{{URL: docLink.URL, Label: docLink.Label, Shown: true, Owned: true}}, wantTopbar: []topbar.Link{{Label: docLink.Label, URL: docLink.URL, Owned: true}}, wantLine: "set a link"},
		{name: "a removal hands the title the rest", standing: []wsm.WorkspaceLink{ticketLink, docLink},
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.RemoveLink(context.Background(), "w1", ticketLink.URL)
			},
			want: []wsm.WorkspaceLink{docLink}, wantTopbar: []topbar.Link{{Label: docLink.Label, URL: docLink.URL}}, wantLine: "removed a link"},
		{name: "a show hands the title only the shown links", standing: []wsm.WorkspaceLink{ticketLink, docLink},
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.ShowLinks(context.Background(), "w1", []string{docLink.URL})
			},
			want:       []wsm.WorkspaceLink{{URL: ticketLink.URL, Label: ticketLink.Label}, docLink},
			wantTopbar: []topbar.Link{{Label: docLink.Label, URL: docLink.URL}}, wantLine: "chose the shown links"},
		{name: "a clear hands the title none", standing: []wsm.WorkspaceLink{docLink},
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.ClearLinks(context.Background(), "w1")
			},
			want: nil, wantTopbar: nil, wantLine: "cleared the links"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": tt.standing}

			// Act.
			got, err := tt.act(f.verbs)

			// Assert.
			if err != nil {
				t.Fatalf("verb: %v", err)
			}
			if !reflect.DeepEqual(got, tt.want) {
				t.Errorf("answered links = %+v, want %+v", got, tt.want)
			}
			if !reflect.DeepEqual(f.topbarLinks, [][]topbar.Link{tt.wantTopbar}) {
				t.Errorf("topbar links = %+v, want [%+v]", f.topbarLinks, tt.wantTopbar)
			}
			if want := []openOwnedTold{{WS: "w1", Open: false}}; !reflect.DeepEqual(f.sidebar.openOwned, want) {
				t.Errorf("sidebar told %+v, want %+v alongside the topbar", f.sidebar.openOwned, want)
			}
			if !reflect.DeepEqual(f.merge.linksChanged, []ids.WorkspaceID{"w1"}) {
				t.Errorf("merge heads restated for %v, want once for w1", f.merge.linksChanged)
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opChangeLinks})
			if !ok || r.Message != tt.wantLine || r.Context["workspace"] != "w1" {
				t.Errorf("record = %+v, want an INFO %s saying %q and naming the workspace", r, opChangeLinks, tt.wantLine)
			}
		})
	}
}

func TestLinkVerbsRefuse(t *testing.T) {
	tests := []struct {
		name       string
		act        func(v Verbs) ([]wsm.WorkspaceLink, error)
		arm        string
		wantFields map[string]any
	}{
		{name: "a url that is not http or https",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "ftp://example.com/x", "An ftp link", false, "")
			}, arm: ArmInvalidLink, wantFields: map[string]any{"url": "ftp://example.com/x"}},
		{name: "a url carrying whitespace",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/a b", "A spaced link", false, "")
			}, arm: ArmInvalidLink, wantFields: map[string]any{"url": "https://example.com/a b"}},
		{name: "a one-word label",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/x", "Doc", false, "")
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "Doc"}},
		{name: "a nine-word label",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/x", "one two three four five six seven eight nine", false, "")
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "one two three four five six seven eight nine"}},
		{name: "a label of two sentences",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/x", "The doc. Read it", false, "")
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "The doc. Read it"}},
		{name: "a label on two lines",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/x", "The design\ndoc", false, "")
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "The design\ndoc"}},
		{name: "a label with whitespace at its end",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "w1", "https://example.com/x", "The design doc ", false, "")
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "The design doc "}},
		{name: "removing a link the workspace does not hold",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.RemoveLink(context.Background(), "w1", "https://example.com/absent")
			}, arm: ArmUnknownLink, wantFields: map[string]any{"url": "https://example.com/absent"}},
		{name: "showing a link the workspace does not hold",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.ShowLinks(context.Background(), "w1", []string{"https://example.com/absent"})
			}, arm: ArmUnknownLink, wantFields: map[string]any{"url": "https://example.com/absent"}},
		{name: "showing more links than the menu shows",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.ShowLinks(context.Background(), "w1", []string{"a", "b", "c", "d", "e", "f"})
			}, arm: ArmTooManyShown, wantFields: map[string]any{"named": uint32(6), "limit": uint32(5)}},
		{name: "relabeling to a label the menu does not draw",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.RelabelLinks(context.Background(), "w1", []wsm.LinkLabel{{URL: docLink.URL, Label: "Doc"}})
			}, arm: ArmInvalidLabel, wantFields: map[string]any{"label": "Doc"}},
		{name: "relabeling a link the workspace does not hold",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.RelabelLinks(context.Background(), "w1", []wsm.LinkLabel{{URL: "https://example.com/absent", Label: "The absent doc"}})
			}, arm: ArmUnknownLink, wantFields: map[string]any{"url": "https://example.com/absent"}},
		{name: "a workspace that is not registered",
			act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
				return v.SetLink(context.Background(), "absent", docLink.URL, docLink.Label, false, "")
			}, arm: ArmUnknownWorkspace, wantFields: map[string]any{}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {docLink}}

			// Act.
			got, err := tt.act(f.verbs)

			// Assert: a typed refusal carrying its fields, nothing written, and
			// nothing published.
			refusal := asRefusal(t, err, tt.arm)
			for name, want := range tt.wantFields {
				if refusal.Fields[name] != want {
					t.Errorf("refusal field %s = %v, want %v", name, refusal.Fields[name], want)
				}
			}
			if got != nil {
				t.Errorf("answered links = %+v, want none", got)
			}
			if !reflect.DeepEqual(f.db.links["w1"], []wsm.WorkspaceLink{docLink}) || len(f.topbarLinks) != 0 || len(f.merge.linksChanged) != 0 {
				t.Errorf("links = %+v and published %+v, want the standing link untouched and nothing published", f.db.links["w1"], f.topbarLinks)
			}
			if tt.arm == ArmUnknownWorkspace {
				return
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRefusal})
			if !ok || r.Context["arm"] != tt.arm || r.Context["rpc"] != rpcChangeWorkspaceLinks {
				t.Errorf("refusal record = %+v, want an INFO refusal of %s naming %s", r, rpcChangeWorkspaceLinks, tt.arm)
			}
		})
	}
}

func TestOwningAPullRequestAnotherWorkspaceOwnsIsRefusedNamingTheOwner(t *testing.T) {
	const url = "https://github.com/o/r/pull/7"
	tests := []struct {
		name string
		// ownerRegistered is whether the owner's row can be read.
		ownerRegistered bool
	}{
		{name: "the refusal names the owner", ownerRegistered: true},
		{name: "an owner whose row cannot be read fails loudly"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			if tt.ownerRegistered {
				owner := f.workspace("w2", t.TempDir())
				owner.Name = "owner"
				f.db.with(owner)
			}
			f.db.linksErr = &wsm.PullRequestOwnedElsewhereError{PullRequest: wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 7}, Owner: "w2", OwnerName: "owner"}

			// Act
			_, err := f.verbs.SetLink(context.Background(), "w1", url, "The pull request", false, "")

			// Assert
			if !tt.ownerRegistered {
				if err == nil || !errors.Is(err, wsm.ErrNotFound) {
					t.Fatalf("SetLink = %v, want the owner's read failure", err)
				}
				r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opChangeLinks})
				if !ok || r.Context["owner"] != "w2" || r.Context["pull_request"] != "o/r#7" || r.Context["cause"] == nil {
					t.Fatalf("record = %+v, want an ERROR naming the owner, the pull request and the cause", r)
				}
				return
			}
			refusal := asRefusal(t, err, ArmPullRequestOwnedElsewhere)
			owner, _ := refusal.Fields["owner"].(*workspacev1.WorkspaceRef)
			if refusal.Fields["url"] != url || refusal.Fields["owner_name"] != "owner" || owner.GetId() != "w2" {
				t.Fatalf("refusal fields = %+v, want the url, and the owner by ref and name", refusal.Fields)
			}
			if len(f.topbarLinks) != 0 {
				t.Fatalf("topbar links = %+v, want nothing published", f.topbarLinks)
			}
		})
	}
}

func TestLinkVerbsFailLoudlyWhenTheStoreWillNotWrite(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.linksErr = errors.New("disk full")

	// Act.
	_, err := f.verbs.SetLink(context.Background(), "w1", docLink.URL, docLink.Label, false, "")

	// Assert: the error surfaces, is recorded with its context, and the title
	// is not handed links the store does not hold.
	if !errors.Is(err, f.db.linksErr) {
		t.Fatalf("SetLink = %v, want the store's error", err)
	}
	if len(f.topbarLinks) != 0 {
		t.Errorf("topbar links = %+v, want none", f.topbarLinks)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opChangeLinks})
	if !ok || r.Context["url"] != docLink.URL || r.Context["workspace"] != "w1" || r.Context["cause"] == nil {
		t.Errorf("record = %+v, want an ERROR %s naming the workspace, the url and the cause", r, opChangeLinks)
	}
}

func TestValidLinkLabel(t *testing.T) {
	tests := []struct {
		name  string
		label string
		ok    bool
	}{
		{name: "two words", label: "Design doc", ok: true},
		{name: "eight words", label: "one two three four five six seven eight", ok: true},
		{name: "a closing period", label: "The design doc.", ok: true},
		{name: "a dotted word inside", label: "The v1.2 release notes", ok: true},
		{name: "one word", label: "Doc"},
		{name: "nine words", label: "one two three four five six seven eight nine"},
		{name: "a second sentence after a question", label: "Why? Because of this"},
		{name: "a second sentence after an exclamation", label: "Read this! Then that"},
		{name: "a line break", label: "Design\ndoc"},
		{name: "leading whitespace", label: " Design doc"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			err := validLinkLabel(tt.label)

			// Assert.
			if (err == nil) != tt.ok {
				t.Fatalf("validLinkLabel(%q) = %v, want ok=%v", tt.label, err, tt.ok)
			}
		})
	}
}

func TestValidLinkLabelIsTheSharedOneSentenceRule(t *testing.T) {
	// Arrange — a label breaking the shared rule.
	label := "Read this! Then that"

	// Act
	got := validLinkLabel(label)

	// Assert — the refusal is textline.OneSentence's own, never a second
	// spelling of the rule.
	want := textline.OneSentence("label", label, minLinkLabelWords, maxLinkLabelWords)
	if got == nil || want == nil || got.Error() != want.Error() {
		t.Fatalf("validLinkLabel = %v, want textline.OneSentence's %v", got, want)
	}
}

func TestShownLinksKeepsTheShownInOrder(t *testing.T) {
	// Arrange.
	unshown := wsm.WorkspaceLink{URL: "https://example.com/old", Label: "An older draft"}

	// Act.
	got := ShownLinks([]wsm.WorkspaceLink{ticketLink, unshown, docLink})

	// Assert.
	want := []topbar.Link{{Label: ticketLink.Label, URL: ticketLink.URL}, {Label: docLink.Label, URL: docLink.URL}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("ShownLinks = %+v, want %+v", got, want)
	}
}

func TestShownLinksCarriesOwnership(t *testing.T) {
	// Arrange.
	owned := wsm.WorkspaceLink{URL: "https://github.com/a/b/pull/1", Label: "The pull request", Shown: true, Owned: true}

	// Act.
	got := ShownLinks([]wsm.WorkspaceLink{owned})

	// Assert.
	want := []topbar.Link{{Label: owned.Label, URL: owned.URL, Owned: true}}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("ShownLinks = %+v, want %+v", got, want)
	}
}

func TestShownLinksCarriesWhetherEachIsSubscribed(t *testing.T) {
	// Arrange.
	key := wsm.PullRequestKey{Owner: "a", Repo: "b", Number: 1}
	followed := wsm.WorkspaceLink{URL: key.String(), Label: "The pull request", Shown: true, PullRequest: &key, Follow: &wsm.LinkFollow{}}
	thread := wsm.WorkspaceLink{URL: "https://chesscom.slack.com/archives/C0439CR3S3A/p1784225803782699", Label: "The thread", Shown: true, SlackSubscribed: true}
	plain := wsm.WorkspaceLink{URL: "https://example.com/doc", Label: "The doc", Shown: true}

	// Act.
	got := ShownLinks([]wsm.WorkspaceLink{followed, thread, plain})

	// Assert.
	want := []topbar.Link{
		{Label: followed.Label, URL: followed.URL, Subscribed: true},
		{Label: thread.Label, URL: thread.URL, Subscribed: true},
		{Label: plain.Label, URL: plain.URL},
	}
	if !reflect.DeepEqual(got, want) {
		t.Fatalf("ShownLinks = %+v, want %+v", got, want)
	}
}

func TestLinksView(t *testing.T) {
	unshown := wsm.WorkspaceLink{URL: "https://example.com/old", Label: "An older draft"}
	shownArm := &agentreplv1.WorkspaceLinkPlacement{Placement: &agentreplv1.WorkspaceLinkPlacement_Shown{Shown: &agentreplv1.WorkspaceLinkPlacementShown{}}}
	unshownArm := &agentreplv1.WorkspaceLinkPlacement{Placement: &agentreplv1.WorkspaceLinkPlacement_Unshown{Unshown: &agentreplv1.WorkspaceLinkPlacementUnshown{}}}
	referenceArm := &agentreplv1.WorkspaceLinkOwnership{Ownership: &agentreplv1.WorkspaceLinkOwnership_Reference{Reference: &agentreplv1.WorkspaceLinkReference{}}}
	// An owned link carries how the daemon follows it: this pull request is
	// owned and holds no subscription.
	ownedArm := &agentreplv1.WorkspaceLinkOwnership{Ownership: &agentreplv1.WorkspaceLinkOwnership_Owned{Owned: &agentreplv1.WorkspaceLinkOwned{
		Follow: &agentreplv1.WorkspaceLinkOwnedFollow{Standing: &agentreplv1.WorkspaceLinkOwnedFollow_Unsubscribed{Unsubscribed: &agentreplv1.WorkspaceLinkOwnedFollowUnsubscribed{}}}}}}
	pull := wsm.WorkspaceLink{URL: "https://github.com/a/b/pull/7", Label: "The fix itself", Shown: true, Owned: true,
		PullRequest: &wsm.PullRequestKey{Owner: "a", Repo: "b", Number: 7}}
	five := []wsm.WorkspaceLink{docLink, docLink, docLink, docLink, docLink}
	tests := []struct {
		name  string
		links []wsm.WorkspaceLink
		want  *agentreplv1.WorkspaceLinks
	}{
		{name: "no links leave the whole menu free", links: nil,
			want: &agentreplv1.WorkspaceLinks{Links: []*agentreplv1.WorkspaceLink{},
				Menu: &agentreplv1.WorkspaceLinksMenu{Standing: &agentreplv1.WorkspaceLinksMenu_Room{Room: &agentreplv1.WorkspaceLinksMenuRoom{Free: 5}}}}},
		{name: "each link carries its placement, and room counts only the shown", links: []wsm.WorkspaceLink{docLink, unshown},
			want: &agentreplv1.WorkspaceLinks{Links: []*agentreplv1.WorkspaceLink{
				{Url: docLink.URL, Label: docLink.Label, Placement: shownArm, Ownership: referenceArm},
				{Url: unshown.URL, Label: unshown.Label, Placement: unshownArm, Ownership: referenceArm}},
				Menu: &agentreplv1.WorkspaceLinksMenu{Standing: &agentreplv1.WorkspaceLinksMenu_Room{Room: &agentreplv1.WorkspaceLinksMenuRoom{Free: 4}}}}},
		{name: "five shown links fill the menu", links: five,
			want: func() *agentreplv1.WorkspaceLinks {
				out := LinksView(five[:4], LinkFollows{})
				out.Links = append(out.Links, &agentreplv1.WorkspaceLink{Url: docLink.URL, Label: docLink.Label, Placement: shownArm, Ownership: referenceArm})
				out.Menu = &agentreplv1.WorkspaceLinksMenu{Standing: &agentreplv1.WorkspaceLinksMenu_Full{Full: &agentreplv1.WorkspaceLinksMenuFull{Limit: 5}}}
				return out
			}()},
		{name: "an owned link carries the owned arm", links: []wsm.WorkspaceLink{pull},
			want: &agentreplv1.WorkspaceLinks{Links: []*agentreplv1.WorkspaceLink{
				{Url: pull.URL, Label: pull.Label, Placement: shownArm, Ownership: ownedArm}},
				Menu: &agentreplv1.WorkspaceLinksMenu{Standing: &agentreplv1.WorkspaceLinksMenu_Room{Room: &agentreplv1.WorkspaceLinksMenuRoom{Free: 4}}}}},
		{name: "a full menu counts the unshown", links: append([]wsm.WorkspaceLink{unshown}, five...),
			want: func() *agentreplv1.WorkspaceLinks {
				out := LinksView(append([]wsm.WorkspaceLink{unshown}, five...), LinkFollows{})
				out.Menu = &agentreplv1.WorkspaceLinksMenu{Standing: &agentreplv1.WorkspaceLinksMenu_Full{Full: &agentreplv1.WorkspaceLinksMenuFull{Limit: 5, Unshown: 1}}}
				return out
			}()},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			got := LinksView(tt.links, LinkFollows{})

			// Assert.
			if !proto.Equal(got, tt.want) {
				t.Fatalf("LinksView = %v, want %v", got, tt.want)
			}
		})
	}
}

func TestSetLinkWakesTheWatcherForAPullRequest(t *testing.T) {
	prURL := "https://github.com/ChessCom/explanation-engine/pull/42"
	pr := wsm.PullRequestKey{Owner: "ChessCom", Repo: "explanation-engine", Number: 42}
	tests := []struct {
		name     string
		url      string
		owned    bool
		wantPR   bool
		wantWake bool
	}{
		{name: "an owned pull request wakes the Watcher to follow it", url: prURL, owned: true, wantPR: true, wantWake: true},
		{name: "a referenced pull request wakes the Watcher to read its state", url: prURL, wantPR: true, wantWake: true},
		{name: "an owned link that is no pull request wakes nothing", url: docLink.URL, owned: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())

			// Act.
			_, err := f.verbs.SetLink(context.Background(), "w1", tt.url, "The pull request", tt.owned, "")

			// Assert.
			if err != nil || len(f.db.linkSets) != 1 {
				t.Fatalf("SetLink = %v with %d sets, want one set written", err, len(f.db.linkSets))
			}
			set := f.db.linkSets[0]
			if set.Owned != tt.owned || (set.PullRequest != nil) != tt.wantPR || (set.PullRequest != nil && *set.PullRequest != pr) {
				t.Errorf("set = %+v, want owned %v naming the pull request %v", set, tt.owned, tt.wantPR)
			}
			if (f.follows.wakes == 1) != tt.wantWake {
				t.Errorf("wakes = %d, want a wake %v", f.follows.wakes, tt.wantWake)
			}
		})
	}
}

func TestAWakeTheWatcherDoesNotAnswerLeavesTheLinkStored(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.follows.wakeErr = errors.New("watcher down")

	// Act.
	links, err := f.verbs.SetLink(context.Background(), "w1", "https://github.com/ChessCom/explanation-engine/pull/42", "The pull request", true, "")

	// Assert.
	if err != nil || len(links) != 1 {
		t.Fatalf("SetLink = %+v, %v; want the link stored", links, err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opChangeLinks,
		Message: "the Watcher did not answer the wake; it derives the follow at its next tick"}); !ok {
		t.Error("no record of the unanswered wake")
	}
}

func TestSetLinkRepublishesTheLinksOfTheWorkspacesFollowers(t *testing.T) {
	prURL := "https://github.com/ChessCom/explanation-engine/pull/42"
	tests := []struct {
		name  string
		url   string
		owned bool
		want  []ids.WorkspaceID
	}{
		{name: "an owned pull request republishes every follower", url: prURL, owned: true, want: []ids.WorkspaceID{"w1", "w2", "w3"}},
		{name: "a referenced pull request republishes only its workspace", url: prURL, want: []ids.WorkspaceID{"w1"}},
		{name: "an owned link that is no pull request republishes only its workspace", url: docLink.URL, owned: true, want: []ids.WorkspaceID{"w1"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			for _, ws := range []ids.WorkspaceID{"w1", "w2", "w3"} {
				f.workspace(ws, t.TempDir())
			}
			f.db.subscribers = map[ids.WorkspaceID][]wsm.WorkspaceSubscription{"w1": {{Subscriber: "w2", Followed: "w1"}, {Subscriber: "w3", Followed: "w1"}}}

			// Act.
			_, err := f.verbs.SetLink(context.Background(), "w1", tt.url, "The pull request", tt.owned, "")

			// Assert.
			if err != nil {
				t.Fatalf("SetLink: %v", err)
			}
			var got []ids.WorkspaceID
			for _, told := range f.sidebar.openOwned {
				got = append(got, told.WS)
			}
			if !reflect.DeepEqual(got, tt.want) {
				t.Errorf("republished %v, want %v", got, tt.want)
			}
		})
	}
}

func TestSetLinkFailsLoudlyWhenTheFollowersCannotBeRead(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.subscribersErr = errors.New("the subscriptions are unreadable")

	// Act.
	_, err := f.verbs.SetLink(context.Background(), "w1", "https://github.com/ChessCom/explanation-engine/pull/42", "The pull request", true, "")

	// Assert.
	if err == nil || !strings.Contains(err.Error(), "the subscriptions are unreadable") {
		t.Fatalf("SetLink = %v, want the followers' read failure", err)
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: "error", Operation: "daemon.workspace.republish_links",
		Message: "could not read the workspace's followers to republish their links"}); !ok {
		t.Error("no error record of the followers' read failure")
	}
}

func TestLinksViewSaysHowAnOwnedLinkIsFollowed(t *testing.T) {
	pr := &wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 1}
	held := LinkFollows{Subscriptions: map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription{*pr: {}}}
	tests := []struct {
		name    string
		link    wsm.WorkspaceLink
		follows LinkFollows
		arm     string
	}{
		{name: "a reference", link: wsm.WorkspaceLink{URL: "u", PullRequest: pr}, arm: "reference"},
		{name: "owned and followed", link: wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}}, follows: held, arm: "following"},
		{name: "owned and ended", link: wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{Ended: &wsm.PullRequestEnd{Merged: true}}}, arm: "ended"},
		{name: "owned and unsubscribed", link: wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr}, arm: "unsubscribed"},
		{name: "owned and followed, the Watcher not answering", link: wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}},
			follows: LinkFollows{Unreachable: "down"}, arm: "watcher_unreachable"},
		{name: "owned and followed, ended before the Watcher answered", link: wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}}, arm: "unsubscribed"},
		{name: "owned and no pull request", link: wsm.WorkspaceLink{URL: "u", Owned: true}, arm: "not_followable"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act.
			rel := LinksView([]wsm.WorkspaceLink{tt.link}, tt.follows).GetLinks()[0].GetOwnership()

			// Assert.
			got := "reference"
			if owned := rel.GetOwned(); owned != nil {
				got = string(owned.GetFollow().ProtoReflect().WhichOneof(owned.GetFollow().ProtoReflect().Descriptor().Oneofs().ByName("standing")).Name())
			}
			if got != tt.arm {
				t.Fatalf("ownership = %v, want %s", rel, tt.arm)
			}
		})
	}
}

func TestLinkFollowsOfAsksTheWatcherOnlyForALiveOwnedFollow(t *testing.T) {
	pr := &wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 1}
	tests := []struct {
		name    string
		links   []wsm.WorkspaceLink
		subsErr error
		want    LinkFollows
		asked   bool
	}{
		{name: "no owned follow asks nothing", links: []wsm.WorkspaceLink{{URL: "u", PullRequest: pr, Follow: &wsm.LinkFollow{}}}},
		{name: "an ended owned follow asks nothing", links: []wsm.WorkspaceLink{{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{Ended: &wsm.PullRequestEnd{}}}}},
		{name: "a live owned follow asks", links: []wsm.WorkspaceLink{{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}}}, asked: true,
			want: LinkFollows{Subscriptions: map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription{*pr: {}}}},
		{name: "a Watcher that does not answer is unreachable", links: []wsm.WorkspaceLink{{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}}},
			subsErr: errors.New("watcher down"), asked: true, want: LinkFollows{Unreachable: "watcher down"}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.follows.subs = map[ids.WorkspaceID]map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription{"w1": {*pr: {}}}
			f.follows.subsErr = tt.subsErr

			// Act.
			got := f.verbs.LinkFollowsOf(context.Background(), "w1", tt.links)

			// Assert.
			if (f.follows.subscriptionsAsked == 1) != tt.asked || got.Unreachable != tt.want.Unreachable || len(got.Subscriptions) != len(tt.want.Subscriptions) {
				t.Fatalf("LinkFollowsOf = %+v asked %d, want %+v asked %v", got, f.follows.subscriptionsAsked, tt.want, tt.asked)
			}
			if tt.subsErr != nil {
				if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opChangeLinks,
					Message: "the Watcher did not answer for the workspace's subscriptions; its owned links draw it unreachable"}); !ok {
					t.Error("no record of the unanswered ask")
				}
			}
		})
	}
}

// slackPost is a Slack post announcing docLink, as a finish stage stores it.
const slackPost = "https://acme.slack.com/archives/C1/p1730000000123456"

func TestAnOwnedLinkAnnouncesAStoredLink(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {docLink}}

	// Act
	links, err := f.verbs.SetLink(context.Background(), "w1", slackPost, "The pull request's announcement", true, docLink.URL)

	// Assert
	if err != nil {
		t.Fatalf("SetLink: %v", err)
	}
	if links[0].URL != slackPost || links[0].Announces != docLink.URL {
		t.Fatalf("links = %+v, want the post announcing the doc", links)
	}
	view := LinksView(links, LinkFollows{})
	if got := view.GetLinks()[0].GetOwnership().GetOwned().GetAnnounces().GetUrl(); got != docLink.URL {
		t.Fatalf("view = %v, want the announcement read back as owned.announces", view.GetLinks()[0])
	}
	if view.GetLinks()[1].GetOwnership().GetOwned().GetAnnounces() != nil {
		t.Fatalf("view = %v, want the announced link to announce nothing", view.GetLinks()[1])
	}
}

func TestAnAnnouncementOfAnUnheldLinkIsRefused(t *testing.T) {
	// Arrange
	f := newFixture(t)
	f.workspace("w1", t.TempDir())

	// Act
	_, err := f.verbs.SetLink(context.Background(), "w1", slackPost, "The pull request's announcement", true, docLink.URL)

	// Assert
	refusal, refused := AsRefusal(err)
	if !refused || refusal.Arm != ArmUnknownAnnouncedLink || refusal.Fields["url"] != docLink.URL {
		t.Fatalf("SetLink = %v, want unknown_announced_link naming the url", err)
	}
	if len(f.db.links["w1"]) != 0 {
		t.Fatalf("links = %+v, want nothing stored", f.db.links["w1"])
	}
}

func TestAnOwnedSubpageOfAnOwnedGNSPageIsRefusedNamingThePage(t *testing.T) {
	// Arrange
	const page, subpage = "https://gns.example.com/key/teams.core", "https://gns.example.com/key/teams.core.notes"
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {{URL: page, Label: "The team's page", Owned: true, Shown: true}}}
	f.db.linksErr = &wsm.SubpageOfOwnedLinkError{URL: subpage, OwnedPageURL: page}

	// Act
	got, err := f.verbs.SetLink(context.Background(), "w1", subpage, "The team's notes page", true, "")

	// Assert
	refusal := asRefusal(t, err, ArmSubpageOfOwnedLink)
	if refusal.Fields["url"] != subpage || refusal.Fields["owned_page_url"] != page {
		t.Errorf("refusal fields = %v, want the subpage and the owned page", refusal.Fields)
	}
	if got != nil || len(f.db.links["w1"]) != 1 || len(f.topbarLinks) != 0 {
		t.Errorf("answered %+v, links %+v, published %+v; want nothing stored or published", got, f.db.links["w1"], f.topbarLinks)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRefusal})
	if !ok || r.Context["arm"] != ArmSubpageOfOwnedLink || r.Context["arm_owned_page_url"] != page {
		t.Errorf("refusal record = %+v, want an INFO refusal naming the owned page", r)
	}
}

func TestAShowLeavingAnOwnedLinkOutIsRefusedNamingBoth(t *testing.T) {
	// Arrange
	const owned, reference = "https://example.com/owned", "https://example.com/reference"
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {docLink}}
	f.db.linksErr = &wsm.OwnedLinkUnshownError{OwnedURL: owned, ReferenceURL: reference}

	// Act
	got, err := f.verbs.ShowLinks(context.Background(), "w1", []string{reference})

	// Assert
	refusal := asRefusal(t, err, ArmOwnedLinkUnshown)
	if refusal.Fields["owned_url"] != owned || refusal.Fields["reference_url"] != reference {
		t.Errorf("refusal fields = %v, want the owned link and the reference", refusal.Fields)
	}
	if got != nil || len(f.topbarLinks) != 0 {
		t.Errorf("answered %+v, published %+v; want nothing", got, f.topbarLinks)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opRefusal})
	if !ok || r.Context["arm"] != ArmOwnedLinkUnshown || r.Context["arm_owned_url"] != owned {
		t.Errorf("refusal record = %+v, want an INFO refusal naming the owned link", r)
	}
}

func TestAnOwnedLinkFollowedShowsTheWatchersSubscription(t *testing.T) {
	// Arrange
	pr := &wsm.PullRequestKey{Owner: "o", Repo: "r", Number: 1}
	link := wsm.WorkspaceLink{URL: "u", Owned: true, PullRequest: pr, Follow: &wsm.LinkFollow{}}
	subscription := &agentreplv1.PullRequestSubscription{}

	// Act
	sub := LinksView([]wsm.WorkspaceLink{link}, LinkFollows{Subscriptions: map[wsm.PullRequestKey]*agentreplv1.PullRequestSubscription{*pr: subscription}}).
		GetLinks()[0].GetOwnership().GetOwned().GetFollow().GetFollowing().GetSubscription()

	// Assert
	if sub != subscription {
		t.Fatalf("subscription = %v, want the Watcher's", sub)
	}
}

func TestRepublishLinksTellsBothViews(t *testing.T) {
	tests := []struct {
		name     string
		links    []wsm.WorkspaceLink
		wantOpen bool
	}{
		{name: "an owned open pull request is open", links: []wsm.WorkspaceLink{ownedPullRequest(1, false)}, wantOpen: true},
		{name: "a merged owned pull request is not", links: []wsm.WorkspaceLink{ownedPullRequest(1, true)}, wantOpen: false},
		{name: "no links hold none", wantOpen: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": tt.links}

			// Act.
			err := f.verbs.RepublishLinks(context.Background(), "w1")

			// Assert.
			if err != nil {
				t.Fatalf("RepublishLinks: %v", err)
			}
			if want := []openOwnedTold{{WS: "w1", Open: tt.wantOpen}}; !reflect.DeepEqual(f.sidebar.openOwned, want) {
				t.Errorf("sidebar told %+v, want %+v", f.sidebar.openOwned, want)
			}
			if len(f.topbarLinks) != 1 {
				t.Errorf("topbar links = %+v, want one publication", f.topbarLinks)
			}
		})
	}
}

func TestRepublishLinksSurfacesAnUnreadableLinkSet(t *testing.T) {
	// Arrange.
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.linksReadErr = errFake

	// Act.
	err := f.verbs.RepublishLinks(context.Background(), "w1")

	// Assert: surfaced, recorded with its cause, and nothing published.
	if !errors.Is(err, errFake) {
		t.Fatalf("RepublishLinks = %v, want the read failure", err)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opRepublishLinks})
	if !ok || r.Context["workspace"] != "w1" || r.Context["cause"] != errFake.Error() {
		t.Errorf("record = %+v, want an ERROR naming the workspace and the cause", r)
	}
	if len(f.topbarLinks) != 0 || len(f.sidebar.openOwned) != 0 {
		t.Errorf("topbar links = %v, sidebar told %v; want none published", f.topbarLinks, f.sidebar.openOwned)
	}
}

func TestPullRequestEndedRepublishesAndTellsOnAMerge(t *testing.T) {
	tests := []struct {
		name     string
		links    []wsm.WorkspaceLink
		merged   bool
		wantTold bool
	}{
		{name: "the last owned pull request's merge tells the workspace", links: []wsm.WorkspaceLink{ownedPullRequest(1, true)}, merged: true, wantTold: true},
		{name: "a close without a merge tells the workspace nothing", links: []wsm.WorkspaceLink{ownedPullRequest(1, false)}, merged: false, wantTold: false},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := mergedNoticeFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": tt.links}

			// Act.
			err := f.verbs.PullRequestEnded(context.Background(), "w1", tt.merged)

			// Assert.
			if err != nil {
				t.Fatalf("PullRequestEnded: %v", err)
			}
			if len(f.sidebar.openOwned) != 1 {
				t.Errorf("sidebar told %+v, want one republication", f.sidebar.openOwned)
			}
			if f.db.closedFlags["w1"] {
				t.Error("the workspace closed; its merged pull requests only tell it")
			}
			var told int
			for _, sub := range f.queue.submissions {
				if sub.WS == "w1" && sub.Origin == conversationv1.PromptOrigin_PROMPT_ORIGIN_DERIVED_WORKSPACE_NOTICE {
					told++
				}
			}
			if (told == 1) != tt.wantTold || told > 1 {
				t.Errorf("notices = %d, want told %v once", told, tt.wantTold)
			}
		})
	}
}

func TestPullRequestEndedTellsNothingWhenTheLinksCannotBeRead(t *testing.T) {
	// Arrange.
	f := mergedNoticeFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.linksReadErr = errFake

	// Act.
	err := f.verbs.PullRequestEnded(context.Background(), "w1", true)

	// Assert.
	if !errors.Is(err, errFake) {
		t.Fatalf("PullRequestEnded = %v, want the read failure", err)
	}
	if len(f.queue.submissions) != 0 {
		t.Errorf("submissions = %+v, want nothing told when the links cannot be read", f.queue.submissions)
	}
}

func TestRepublishLinksCarriesEachPullRequestsState(t *testing.T) {
	// Arrange.
	merged := wsm.WorkspaceLink{URL: "https://github.com/a/b/pull/7", Label: "The fix itself", Shown: true, Owned: true, State: wsm.PullRequestStateMerged}
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {merged, docLink}}

	// Act.
	err := f.verbs.RepublishLinks(context.Background(), "w1")

	// Assert: the topbar takes each pull request's state for its badge.
	if err != nil {
		t.Fatalf("RepublishLinks: %v", err)
	}
	want := [][]topbar.Link{{{Label: merged.Label, URL: merged.URL, Owned: true, State: wsm.PullRequestStateMerged}, {Label: docLink.Label, URL: docLink.URL}}}
	if !reflect.DeepEqual(f.topbarLinks, want) {
		t.Errorf("topbar links = %+v, want %+v", f.topbarLinks, want)
	}
}

// titlingFixture is a fixture whose workspace w1 holds HELD and whose
// link titling call answers ANSWERS in turn.
func titlingFixture(t *testing.T, held []wsm.WorkspaceLink, answers ...headlessAnswer) *fixture {
	t.Helper()
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": held}
	f.headless.answers = answers
	return f
}

func TestAddResponseLinksStoresEachNewLinkUnderItsModelTitle(t *testing.T) {
	// Arrange: link 1 is held, link 2 is new.
	f := titlingFixture(t, []wsm.WorkspaceLink{{URL: docLink.URL, Label: "mine a", Owned: true, Shown: true}},
		headlessAnswer{text: "2: Discussing determinism of Game Review"})

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{docLink.URL, "https://example.com/new"}, "the response text")

	// Assert: the held link is untouched, the new one is a reference under
	// its title, and the title is told.
	if err != nil {
		t.Fatalf("AddResponseLinks: %v", err)
	}
	want := []wsm.WorkspaceLink{
		{URL: "https://example.com/new", Label: "Discussing determinism of Game Review", Shown: true},
		{URL: docLink.URL, Label: "mine a", Owned: true, Shown: true},
	}
	if got := f.db.links["w1"]; !reflect.DeepEqual(got, want) {
		t.Errorf("links = %+v, want %+v", got, want)
	}
	if len(f.topbarLinks) != 1 {
		t.Errorf("topbar publications = %d, want 1", len(f.topbarLinks))
	}
}

func TestAddResponseLinksAsksHaikuWithTheResponseAndEveryLink(t *testing.T) {
	// Arrange.
	f := titlingFixture(t, []wsm.WorkspaceLink{docLink}, headlessAnswer{text: "2: Discussing determinism of Game Review"})

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://example.com/new"}, "we discussed determinism")

	// Assert.
	if err != nil || len(f.headless.calls) != 1 {
		t.Fatalf("AddResponseLinks = %v after %d calls, want one call", err, len(f.headless.calls))
	}
	call := f.headless.calls[0]
	wantLines := []string{"LINK 1 HELD " + docLink.URL + " LABEL " + docLink.Label, "LINK 2 NEW https://example.com/new", "we discussed determinism"}
	for _, line := range wantLines {
		if !strings.Contains(call.Prompt, line) {
			t.Errorf("prompt %q lacks %q", call.Prompt, line)
		}
	}
	if call.Site != LinkTitlesSite || call.Model != headless.ModelHaiku || call.Kind != headless.KindInference || call.Timeout != LinkTitlesTimeout {
		t.Errorf("request = %+v, want Haiku inference at %s bounded by %v", call, LinkTitlesSite, LinkTitlesTimeout)
	}
}

func TestAddResponseLinksRetitlesAHeldLinkToTellItApart(t *testing.T) {
	// Arrange.
	held := wsm.WorkspaceLink{URL: "https://w.slack.com/archives/C1/p1", Label: "Discussing determinism of Game Review", Shown: true}
	f := titlingFixture(t, []wsm.WorkspaceLink{held},
		headlessAnswer{text: "1: Discussing determinism of Game Review with Marcos\n2: Discussing determinism of Game Review with Dmitry"})

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://w.slack.com/archives/C1/p2"}, "Dmitry weighed in too")

	// Assert.
	want := []wsm.WorkspaceLink{
		{URL: "https://w.slack.com/archives/C1/p2", Label: "Discussing determinism of Game Review with Dmitry", Shown: true},
		{URL: held.URL, Label: "Discussing determinism of Game Review with Marcos", Shown: true},
	}
	if got := f.db.links["w1"]; err != nil || !reflect.DeepEqual(got, want) {
		t.Fatalf("links = %+v, %v; want %+v", got, err, want)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelInfo, Operation: opAddResponseLinks})
	if !ok || !reflect.DeepEqual(r.Context["retitled"], []string{held.URL}) {
		t.Errorf("record = %+v, want an INFO naming the retitled link", r)
	}
}

func TestAddResponseLinksRetriesAnInvalidAnswerOnce(t *testing.T) {
	// Arrange: the first answer leaves the new link untitled.
	f := titlingFixture(t, nil, headlessAnswer{text: "nonsense"}, headlessAnswer{text: "1: The Game Review design doc"})

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://example.com/new"}, "the response")

	// Assert.
	if err != nil || len(f.headless.calls) != 2 {
		t.Fatalf("AddResponseLinks = %v after %d calls, want success on the second", err, len(f.headless.calls))
	}
	if got := f.db.links["w1"]; len(got) != 1 || got[0].Label != "The Game Review design doc" {
		t.Errorf("links = %+v, want the retry's title", got)
	}
}

func TestAddResponseLinksStoresNothingWhenTheTitlingCallFails(t *testing.T) {
	tests := []struct {
		name      string
		answers   []headlessAnswer
		noRunner  bool
		wantCause string
	}{
		{name: "every answer is invalid", answers: []headlessAnswer{{text: "1: Doc"}}, wantCause: headless.CauseInvalidAnswer},
		{name: "the call never answers", answers: []headlessAnswer{{err: errFake}}, wantCause: headless.CauseOf(errFake)},
		{name: "no headless runner", noRunner: true},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := titlingFixture(t, nil, tt.answers...)
			if tt.noRunner {
				f.verbs.(*verbs).deps.Headless = nil
			}

			// Act.
			err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://example.com/new"}, "the response")

			// Assert: the failure surfaces, is recorded once at ERROR, and
			// nothing is stored or published.
			if err == nil {
				t.Fatal("AddResponseLinks = nil, want the titling failure")
			}
			if len(f.db.links["w1"]) != 0 || len(f.topbarLinks) != 0 {
				t.Errorf("links = %+v and published %+v, want nothing", f.db.links["w1"], f.topbarLinks)
			}
			r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opLinkTitles})
			if !ok || !reflect.DeepEqual(r.Context["urls"], []string{"https://example.com/new"}) || (tt.wantCause != "" && r.Context["cause"] != tt.wantCause) {
				t.Errorf("record = %+v, want an ERROR %s naming the urls and the cause %q", r, opLinkTitles, tt.wantCause)
			}
		})
	}
}

func TestAddResponseLinksPublishesNothingWhenAllAreHeld(t *testing.T) {
	// Arrange.
	f := titlingFixture(t, []wsm.WorkspaceLink{docLink})

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{docLink.URL}, "the response")

	// Assert: no titling call is made for links already held.
	if err != nil || len(f.topbarLinks) != 0 || len(f.headless.calls) != 0 {
		t.Fatalf("AddResponseLinks = %v with %d publications and %d calls, want nil, none and none", err, len(f.topbarLinks), len(f.headless.calls))
	}
}

func TestAddResponseLinksFailsLoudlyWhenTheStoreWillNotWrite(t *testing.T) {
	// Arrange.
	f := titlingFixture(t, nil, headlessAnswer{text: "1: The Game Review design doc"})
	f.db.linksErr = errors.New("disk full")

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://example.com/new"}, "the response")

	// Assert.
	if !errors.Is(err, f.db.linksErr) {
		t.Fatalf("AddResponseLinks = %v, want the store's error", err)
	}
	r, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opAddResponseLinks})
	if !ok || r.Context["adds"] == nil || r.Context["cause"] == nil {
		t.Errorf("record = %+v, want an ERROR %s naming the adds and the cause", r, opAddResponseLinks)
	}
	if len(f.topbarLinks) != 0 {
		t.Errorf("topbar links = %+v, want none", f.topbarLinks)
	}
}

func TestAddResponseLinksFailsLoudlyWhenTheLinksCannotBeRead(t *testing.T) {
	// Arrange.
	f := titlingFixture(t, nil)
	f.db.linksReadErr = errFake

	// Act.
	err := f.verbs.AddResponseLinks(context.Background(), "w1", []string{"https://example.com/new"}, "the response")

	// Assert.
	if !errors.Is(err, errFake) || len(f.headless.calls) != 0 {
		t.Fatalf("AddResponseLinks = %v after %d calls, want the read failure and no call", err, len(f.headless.calls))
	}
	if _, ok := dlog.FindRecord(f.log.logger.Records(), dlog.RecordQuery{Level: dlog.LevelError, Operation: opAddResponseLinks}); !ok {
		t.Errorf("records = %+v, want an ERROR %s", f.log.logger.Records(), opAddResponseLinks)
	}
}

func TestRelabelLinksRelabelsTogetherAndRepublishes(t *testing.T) {
	// Arrange.
	other := wsm.WorkspaceLink{URL: "https://example.com/other", Label: "The other doc", Shown: true}
	f := newFixture(t)
	f.workspace("w1", t.TempDir())
	f.db.links = map[ids.WorkspaceID][]wsm.WorkspaceLink{"w1": {docLink, other}}
	labels := []wsm.LinkLabel{{URL: docLink.URL, Label: "Design doc for Marcos"}, {URL: other.URL, Label: "Design doc for Dmitry"}}

	// Act.
	got, err := f.verbs.RelabelLinks(context.Background(), "w1", labels)

	// Assert.
	if err != nil || len(got) != 2 || got[0].Label != "Design doc for Marcos" || got[1].Label != "Design doc for Dmitry" {
		t.Fatalf("RelabelLinks = %+v, %v; want both relabeled", got, err)
	}
	if !reflect.DeepEqual(f.db.relabels, [][]wsm.LinkLabel{labels}) || len(f.topbarLinks) != 1 {
		t.Errorf("relabels = %+v, publications %d; want the one write and one publication", f.db.relabels, len(f.topbarLinks))
	}
}

func TestLinkVerbsRefuseADuplicateLabel(t *testing.T) {
	tests := []struct {
		name string
		act  func(v Verbs) ([]wsm.WorkspaceLink, error)
	}{
		{name: "a set", act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
			return v.SetLink(context.Background(), "w1", "https://example.com/x", "The design doc", false, "")
		}},
		{name: "a relabel", act: func(v Verbs) ([]wsm.WorkspaceLink, error) {
			return v.RelabelLinks(context.Background(), "w1", []wsm.LinkLabel{{URL: "https://example.com/x", Label: "The design doc"}})
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			f := newFixture(t)
			f.workspace("w1", t.TempDir())
			f.db.linksErr = &wsm.DuplicateLabelError{URL: "https://example.com/x", Label: "The design doc", OtherURL: docLink.URL}

			// Act.
			got, err := tt.act(f.verbs)

			// Assert.
			refusal := asRefusal(t, err, ArmDuplicateLabel)
			want := map[string]any{"url": "https://example.com/x", "label": "The design doc", "other_url": docLink.URL}
			for name, v := range want {
				if refusal.Fields[name] != v {
					t.Errorf("refusal field %s = %v, want %v", name, refusal.Fields[name], v)
				}
			}
			if got != nil || len(f.topbarLinks) != 0 {
				t.Errorf("answered %+v and published %+v, want nothing", got, f.topbarLinks)
			}
		})
	}
}
