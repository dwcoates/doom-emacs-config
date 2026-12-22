package main

import (
	"errors"
	"reflect"
	"strings"
	"testing"

	"google.golang.org/protobuf/proto"

	workspacev1 "zettel/proto/workspace/v1"
	zettelv1 "zettel/proto/zettel/v1"
)

func TestGatherSendsTheCallersQuestionToEveryNamedTarget(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "gather", "-workspaces", "a, b,,c", "-prompt", "what is your status?", "-as-user")

	// Assert
	req := only[*zettelv1.GatherWorkspacesRequest](t, f)
	if code != exitSuccess || req.GetCaller().GetId() != "ws-caller" || !reflect.DeepEqual(req.GetTargetNames(), []string{"a", "b", "c"}) ||
		req.GetSaid().GetContent().GetBlocks()[0].GetText().GetText() != "what is your status?" || !req.GetAsUser() || req.GetIdempotencyKey() == "" {
		t.Fatalf("exit %d, request %v; want the calling workspace gathering from a, b and c as the user asked", code, req)
	}
}

func TestGatherIsMalformedWithoutTargetsOrAPrompt(t *testing.T) {
	tests := []struct {
		name string
		args []string
	}{
		{"no targets", []string{"-prompt", "status?"}},
		{"only blank targets", []string{"-workspaces", " , ", "-prompt", "status?"}},
		{"no prompt", []string{"-workspaces", "a"}},
		{"a positional", []string{"-workspaces", "a", "-prompt", "status?", "extra"}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"gather"}, tc.args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, requests %v; want a usage failure and nothing sent", code, f.client.requests)
			}
		})
	}
}

func TestGatherSaysEachRefusedTargetOfAGatherItMade(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.gathered = &zettelv1.GatherWorkspacesResponse{Result: &zettelv1.GatherWorkspacesResponse_Success{Success: &zettelv1.GatherWorkspacesSuccess{
		Gather:   &zettelv1.GatherRef{Id: "g-1"},
		Accepted: []*zettelv1.GatherTarget{{Name: "a"}},
		Refused:  []*zettelv1.GatherRefusedTarget{{Name: "b", Cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_Finished{Finished: &zettelv1.GatherRefusalFinished{}}}}},
	}}}

	// Act
	code := f.run(workspaceNoun, "gather", "-workspaces", "a,b", "-prompt", "status?")

	// Assert
	if code != exitSuccess || !strings.Contains(f.out.String(), "g-1") || !strings.Contains(f.errOut.String(), "b is closed, so it is not gathered from") {
		t.Fatalf("exit %d, stdout %q, stderr %q; want the gather printed and b's refusal said", code, f.out.String(), f.errOut.String())
	}
}

func TestGatherThatMadeNoGatherExitsRefused(t *testing.T) {
	// Arrange
	f := newCLIFixture()
	f.client.gathered = &zettelv1.GatherWorkspacesResponse{Result: &zettelv1.GatherWorkspacesResponse_Error{Error: &zettelv1.GatherWorkspacesError{
		Cause: &zettelv1.GatherWorkspacesError_CallerFinished{CallerFinished: &zettelv1.GatherWorkspacesCallerFinished{}}}}}

	// Act
	code := f.run(workspaceNoun, "gather", "-workspaces", "a", "-prompt", "status?")

	// Assert
	if code != exitRefused || !strings.Contains(f.errOut.String(), "this workspace is closed") {
		t.Fatalf("exit %d, stderr %q; want the refusal said", code, f.errOut.String())
	}
}

func TestGatherStatusReadsTheNamedGather(t *testing.T) {
	// Arrange
	f := newCLIFixture()

	// Act
	code := f.run(workspaceNoun, "gather-status", "g-1")

	// Assert
	req := only[*zettelv1.GetGatherStatusRequest](t, f)
	if code != exitSuccess || req.GetGather().GetId() != "g-1" {
		t.Fatalf("exit %d, request %v; want g-1 read", code, req)
	}
}

func TestGatherStatusIsMalformedWithoutOneGather(t *testing.T) {
	for _, args := range [][]string{{}, {"g-1", "g-2"}, {" "}} {
		t.Run(strings.Join(args, ","), func(t *testing.T) {
			// Arrange
			f := newCLIFixture()

			// Act
			code := f.run(workspaceNoun, append([]string{"gather-status"}, args...)...)

			// Assert
			if code != exitFailure || len(f.client.requests) != 0 {
				t.Fatalf("exit %d, requests %v; want a usage failure", code, f.client.requests)
			}
		})
	}
}

var gatherRefusalCases = []struct {
	name string
	err  *zettelv1.GatherWorkspacesError
	want string
}{
	{name: "unknown_caller", err: &zettelv1.GatherWorkspacesError{Cause: &zettelv1.GatherWorkspacesError_UnknownCaller{UnknownCaller: &zettelv1.GatherWorkspacesUnknownCaller{}}},
		want: "this workspace is unknown to the daemon, so it cannot gather"},
	{name: "caller_closed", err: &zettelv1.GatherWorkspacesError{Cause: &zettelv1.GatherWorkspacesError_CallerFinished{CallerFinished: &zettelv1.GatherWorkspacesCallerFinished{}}},
		want: "this workspace is closed, so no answer could reach it"},
	{name: "none_accepted", err: &zettelv1.GatherWorkspacesError{Cause: &zettelv1.GatherWorkspacesError_NoneAccepted{NoneAccepted: &zettelv1.GatherWorkspacesNoneAccepted{
		Refused: []*zettelv1.GatherRefusedTarget{
			{Name: "a", Cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_Finished{Finished: &zettelv1.GatherRefusalFinished{}}}},
			{Name: "b", Cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_Merging{Merging: &zettelv1.GatherRefusalMerging{}}}},
		}}}},
		want: "no target took the prompt, so no gather was made: a is closed, so it is not gathered from; b is being merged, so it is not gathered from"},
}

func TestDescribeGatherRefusalSaysEachArm(t *testing.T) {
	for _, tt := range gatherRefusalCases {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := describeGatherRefusal(tt.err)

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("describeGatherRefusal = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestDescribeGatherRefusalCoversEveryArm(t *testing.T) {
	// Arrange
	var cased []proto.Message
	for _, tt := range gatherRefusalCases {
		cased = append(cased, tt.err)
	}

	// Act / Assert
	for _, name := range uncasedArms(&zettelv1.GatherWorkspacesError{}, "cause", cased) {
		t.Errorf("GatherWorkspacesError arm %s has no case: give describeGatherRefusal a sentence for it and a case here", name)
	}
}

var gatherTargetRefusalCases = []struct {
	name  string
	cause *zettelv1.GatherRefusal
	want  string
}{
	{name: "unknown_workspace", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_UnknownWorkspace{UnknownWorkspace: &zettelv1.GatherRefusalUnknownWorkspace{}}},
		want: sayNoWorkspace("peer")},
	{name: "closed", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_Finished{Finished: &zettelv1.GatherRefusalFinished{}}},
		want: "peer is closed, so it is not gathered from"},
	{name: "is_caller", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_IsCaller{IsCaller: &zettelv1.GatherRefusalIsCaller{}}},
		want: "peer is this workspace, which never gathers from itself"},
	{name: "needs_input", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_NeedsInput{NeedsInput: &zettelv1.GatherRefusalNeedsInput{}}},
		want: "peer has a question or permission waiting on the user, so it is not gathered from"},
	{name: "merging", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_Merging{Merging: &zettelv1.GatherRefusalMerging{}}},
		want: "peer is being merged, so it is not gathered from"},
	{name: "ambiguous_name", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_AmbiguousName{AmbiguousName: &zettelv1.GatherRefusalAmbiguousName{
		Workspaces: []*workspacev1.WorkspaceRef{{Id: "1", Dir: "/w/one"}, {Id: "2", Dir: "/w/two"}}}}},
		want: "several open workspaces are named peer (/w/one, /w/two), so it is not gathered from"},
	{name: "prompt_refused", cause: &zettelv1.GatherRefusal{Cause: &zettelv1.GatherRefusal_PromptRefused{PromptRefused: &zettelv1.SubmitPromptError{
		Reason: &zettelv1.SubmitPromptError_NoSession{NoSession: &zettelv1.SubmitPromptNoSession{}}}}},
		want: "peer has no live session to deliver to"},
}

func TestDescribeGatherTargetRefusalSaysEachArm(t *testing.T) {
	for _, tt := range gatherTargetRefusalCases {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := describeGatherTargetRefusal(&zettelv1.GatherRefusedTarget{Name: "peer", Cause: tt.cause})

			// Assert
			if err != nil || got != tt.want {
				t.Fatalf("describeGatherTargetRefusal = %q, %v; want %q", got, err, tt.want)
			}
		})
	}
}

func TestDescribeGatherTargetRefusalCoversEveryArm(t *testing.T) {
	// Arrange
	var cased []proto.Message
	for _, tt := range gatherTargetRefusalCases {
		cased = append(cased, tt.cause)
	}

	// Act / Assert
	for _, name := range uncasedArms(&zettelv1.GatherRefusal{}, "cause", cased) {
		t.Errorf("GatherRefusal arm %s has no case: give describeGatherTargetRefusal a sentence for it and a case here", name)
	}
}

func TestDescribeGatherStatusRefusalSaysEachArm(t *testing.T) {
	// Arrange
	unknown := &zettelv1.GetGatherStatusError{Cause: &zettelv1.GetGatherStatusError_UnknownGather{UnknownGather: &zettelv1.GetGatherStatusUnknownGather{}}}

	// Act
	got, err := describeGatherStatusRefusal("g-1", unknown)

	// Assert
	if err != nil || got != "the daemon has no gather g-1" {
		t.Fatalf("describeGatherStatusRefusal = %q, %v", got, err)
	}
	for _, name := range uncasedArms(&zettelv1.GetGatherStatusError{}, "cause", []proto.Message{unknown}) {
		t.Errorf("GetGatherStatusError arm %s has no case", name)
	}
}

func TestADescribedGatherRefusalWithNoCauseIsABug(t *testing.T) {
	tests := []struct {
		name     string
		describe func() (string, error)
	}{
		{"the gather's error", func() (string, error) { return describeGatherRefusal(&zettelv1.GatherWorkspacesError{}) }},
		{"a target's refusal", func() (string, error) {
			return describeGatherTargetRefusal(&zettelv1.GatherRefusedTarget{Name: "peer", Cause: &zettelv1.GatherRefusal{}})
		}},
		{"the status read's error", func() (string, error) { return describeGatherStatusRefusal("g", &zettelv1.GetGatherStatusError{}) }},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			got, err := tt.describe()

			// Assert
			if !errors.Is(err, errUndescribedGatherRefusal) || got != "" {
				t.Fatalf("describe = %q, %v; want errUndescribedGatherRefusal", got, err)
			}
		})
	}
}

func TestGatherTargetNames(t *testing.T) {
	tests := []struct {
		flag string
		want []string
	}{
		{"", nil},
		{"a", []string{"a"}},
		{" a , b ,, c ", []string{"a", "b", "c"}},
	}
	for _, tt := range tests {
		t.Run(tt.flag, func(t *testing.T) {
			// Act, Assert
			if got := gatherTargetNames(tt.flag); !reflect.DeepEqual(got, tt.want) {
				t.Fatalf("gatherTargetNames(%q) = %v, want %v", tt.flag, got, tt.want)
			}
		})
	}
}
