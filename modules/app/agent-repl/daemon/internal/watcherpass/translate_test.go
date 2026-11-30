package watcherpass

import (
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"
	"google.golang.org/protobuf/reflect/protoregistry"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	watcherv1 "agentrepl/proto/watcher/v1"
	workspacev1 "agentrepl/proto/workspace/v1"
)

// THE MIRRORS ARE CHECKED BY THEIR DESCRIPTORS. Every watcher.v1 message
// named like an agentrepl.v1 one is its mirror, field for field and number for
// number, but for the exceptions below; so a core change that gains, loses or
// respells a field fails here before Translate ever drops it.

// mirrorExceptions are the fields a core message holds that its mirror leaves
// out by design, each with why.
var mirrorExceptions = map[protoreflect.FullName][]protoreflect.Name{
	// The Watcher names a workspace or a repository by id; the daemon fills
	// the dir from its registry (FillDirs).
	"workspace.v1.WorkspaceRef":  {"dir"},
	"workspace.v1.RepositoryRef": {"dir"},
	// Refusals the daemon makes itself, before the Watcher is asked: a text
	// naming no pull request or run, and an origin not on github.com.
	"agentrepl.v1.SubscribePullRequestError":       {"unparsable"},
	"agentrepl.v1.SubscribeGithubMergeQueueError":  {"not_on_github"},
	"agentrepl.v1.SubscribeGithubWorkflowRunError": {"unparsable", "not_on_github"},
}

// mirrorOf names the core message or enum watcher.v1's NAME mirrors.
func mirrorOf(name protoreflect.FullName) protoreflect.FullName {
	switch name {
	case "watcher.v1.Workspace":
		return "workspace.v1.WorkspaceRef"
	case "watcher.v1.Repository":
		return "workspace.v1.RepositoryRef"
	}
	if rest, ok := strings.CutPrefix(string(name), "watcher.v1."); ok {
		return protoreflect.FullName("agentrepl.v1." + rest)
	}
	return name
}

// hostInputs are the requests the daemon builds by hand for the Watcher, so
// mirror nothing whole: each rpc's own test pins what it passes.
func handBuilt(t *testing.T) map[protoreflect.FullName]bool {
	t.Helper()
	out := map[protoreflect.FullName]bool{}
	methods := watcherService(t).Methods()
	for i := 0; i < methods.Len(); i++ {
		out[methods.Get(i).Input().FullName()] = true
	}
	return out
}

func watcherService(t *testing.T) protoreflect.ServiceDescriptor {
	t.Helper()
	d, err := protoregistry.GlobalFiles.FindDescriptorByName("watcher.v1.Watcher")
	if err != nil {
		t.Fatal(err)
	}
	return d.(protoreflect.ServiceDescriptor)
}

// compareMessages answers every way W fails to mirror CORE.
func compareMessages(w, core protoreflect.MessageDescriptor) []string {
	var out []string
	dropped := map[protoreflect.Name]bool{}
	for _, n := range mirrorExceptions[core.FullName()] {
		dropped[n] = true
	}
	coreFields, wFields := core.Fields(), w.Fields()
	for i := 0; i < coreFields.Len(); i++ {
		cf := coreFields.Get(i)
		wf := wFields.ByNumber(cf.Number())
		switch {
		case dropped[cf.Name()]:
			if wf != nil {
				out = append(out, string(cf.Name())+" is an exception the mirror holds")
			}
			continue
		case wf == nil:
			out = append(out, string(cf.Name())+" is missing")
			continue
		}
		if wf.Name() != cf.Name() || wf.Kind() != cf.Kind() || wf.Cardinality() != cf.Cardinality() || wf.HasPresence() != cf.HasPresence() {
			out = append(out, string(cf.Name())+" is spelled, typed or counted differently")
		}
		if (wf.ContainingOneof() == nil) != (cf.ContainingOneof() == nil) ||
			(wf.ContainingOneof() != nil && wf.ContainingOneof().Name() != cf.ContainingOneof().Name()) {
			out = append(out, string(cf.Name())+" stands in another oneof")
		}
		switch {
		case wf.Message() != nil && cf.Message() != nil && mirrorOf(wf.Message().FullName()) != cf.Message().FullName():
			out = append(out, string(cf.Name())+" holds "+string(wf.Message().FullName())+", no mirror of "+string(cf.Message().FullName()))
		case wf.Enum() != nil && cf.Enum() != nil && mirrorOf(wf.Enum().FullName()) != cf.Enum().FullName():
			out = append(out, string(cf.Name())+" holds "+string(wf.Enum().FullName())+", no mirror of "+string(cf.Enum().FullName()))
		}
	}
	for i := 0; i < wFields.Len(); i++ {
		if wf := wFields.Get(i); coreFields.ByNumber(wf.Number()) == nil {
			out = append(out, string(wf.Name())+" is the mirror's alone")
		}
	}
	return out
}

func TestEveryMirrorIsItsCoreMessageFieldForField(t *testing.T) {
	// Arrange
	built := handBuilt(t)
	checked := 0

	// Act, Assert
	protoregistry.GlobalFiles.RangeFilesByPackage("watcher.v1", func(file protoreflect.FileDescriptor) bool {
		messages := file.Messages()
		for i := 0; i < messages.Len(); i++ {
			w := messages.Get(i)
			if built[w.FullName()] {
				continue
			}
			d, err := protoregistry.GlobalFiles.FindDescriptorByName(mirrorOf(w.FullName()))
			if err != nil {
				continue
			}
			checked++
			if failures := compareMessages(w, d.(protoreflect.MessageDescriptor)); len(failures) > 0 {
				t.Errorf("%s mirrors %s, but: %s", w.FullName(), d.FullName(), strings.Join(failures, "; "))
			}
		}
		enums := file.Enums()
		for i := 0; i < enums.Len(); i++ {
			w := enums.Get(i)
			d, err := protoregistry.GlobalFiles.FindDescriptorByName(mirrorOf(w.FullName()))
			if err != nil {
				continue
			}
			checked++
			core := d.(protoreflect.EnumDescriptor)
			if w.Values().Len() != core.Values().Len() {
				t.Errorf("%s holds %d values, %s %d", w.FullName(), w.Values().Len(), core.FullName(), core.Values().Len())
			}
			for j := 0; j < w.Values().Len(); j++ {
				if v := w.Values().Get(j); core.Values().ByNumber(v.Number()) == nil || core.Values().ByNumber(v.Number()).Name() != v.Name() {
					t.Errorf("%s's %s is not %s's", w.FullName(), v.Name(), core.FullName())
				}
			}
		}
		return true
	})
	if checked == 0 {
		t.Fatal("no mirror was checked")
	}
}

func TestEveryWatcherAnswerHasAMirrorToBeAnsweredAs(t *testing.T) {
	// Arrange
	methods := watcherService(t).Methods()

	// Act, Assert
	for i := 0; i < methods.Len(); i++ {
		m := methods.Get(i)
		if m.Name() == "ReconcileFollows" {
			// A wake, answered to no one.
			continue
		}
		if _, err := protoregistry.GlobalFiles.FindDescriptorByName(mirrorOf(m.Output().FullName())); err != nil {
			t.Errorf("%s answers %s, which mirrors no core message", m.Name(), m.Output().FullName())
		}
	}
}

func TestTranslateAnswersTheMirrorFieldForField(t *testing.T) {
	// Arrange
	from := &watcherv1.UnsubscribePullRequestResponse{Result: &watcherv1.UnsubscribePullRequestResponse_Success{Success: &watcherv1.UnsubscribePullRequestSuccess{
		Ended: &watcherv1.UnsubscribePullRequestSuccess_Unsubscribed{Unsubscribed: &watcherv1.UnsubscribePullRequestSuccessUnsubscribed{}}}}}

	// Act
	got := Translate(from, &agentreplv1.UnsubscribePullRequestResponse{})

	// Assert
	if got.GetSuccess().GetUnsubscribed() == nil {
		t.Fatalf("Translate = %v, want the unsubscribed arm", got)
	}
}

func TestTranslatePanicsOnAMessageThatDoesNotReadAsItsMirror(t *testing.T) {
	// Arrange: a string read as a message field is no mirror.
	from := &watcherv1.ReadGateChecksRequest{Path: "x"}
	defer func() {
		// Assert
		if recover() == nil {
			t.Fatal("Translate read a message that is no mirror")
		}
	}()

	// Act
	Translate(from, &agentreplv1.SubscribePullRequestResponse{})
}

func TestFillDirsFillsEveryRefByItsID(t *testing.T) {
	// Arrange
	msg := &agentreplv1.ListSlackThreadSubscriptionsResponse{Result: &agentreplv1.ListSlackThreadSubscriptionsResponse_Success{Success: &agentreplv1.ListSlackThreadSubscriptionsSuccess{
		Subscriptions: []*agentreplv1.SlackThreadSubscription{{Subscriber: &workspacev1.WorkspaceRef{Id: "w1"}}, {Subscriber: &workspacev1.WorkspaceRef{Id: "gone"}},
			{Subscriber: &workspacev1.WorkspaceRef{Id: "w1", Dir: "/kept"}}}}}}
	dirs := Dirs{Workspace: func(id string) string { return map[string]string{"w1": "/w1"}[id] }}

	// Act
	FillDirs(msg, dirs)

	// Assert
	got := msg.GetSuccess().GetSubscriptions()
	if got[0].GetSubscriber().GetDir() != "/w1" || got[1].GetSubscriber().GetDir() != "" || got[2].GetSubscriber().GetDir() != "/kept" {
		t.Fatalf("dirs = %q, %q, %q; want the registry's, none for an unknown id, and a set one kept", got[0].GetSubscriber().GetDir(), got[1].GetSubscriber().GetDir(), got[2].GetSubscriber().GetDir())
	}
}

func TestFillDirsFillsARepositoryRef(t *testing.T) {
	// Arrange
	msg := &workspacev1.RepositoryRef{Id: "r1"}

	// Act
	FillDirs(msg, Dirs{Repository: func(string) string { return "/r1" }})

	// Assert
	if !proto.Equal(msg, &workspacev1.RepositoryRef{Id: "r1", Dir: "/r1"}) {
		t.Fatalf("ref = %v, want its dir filled", msg)
	}
}
