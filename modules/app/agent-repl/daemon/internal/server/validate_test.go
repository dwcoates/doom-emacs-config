package server

import (
	"context"
	"strings"
	"testing"

	"connectrpc.com/connect"

	agentreplv1 "agentrepl/proto/agentrepl/v1"
	conversationv1 "agentrepl/proto/conversation/v1"
	frontendv1 "agentrepl/proto/frontend/v1"
	repoconfigv1 "agentrepl/proto/repoconfig/v1"
	workspacev1 "agentrepl/proto/workspace/v1"

	"agent-repld/internal/workspace"
)

// said is one well-formed composed prompt.
func said(text string) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{
		Content: &conversationv1.UserContent{
			Blocks: []*conversationv1.UserContentBlock{{
				Block: &conversationv1.UserContentBlock_Text{
					Text: &conversationv1.TextBlock{Text: text},
				},
			}},
		},
	}
}

// TestUnsetWorkspaceRefIsInvalidArgument pins that an unset non-optional
// message-typed field is refused AT ONCE, naming the field.
func TestUnsetWorkspaceRefIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.SelectWorkspace(context.Background(),
		connect.NewRequest(&agentreplv1.SelectWorkspaceRequest{}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestEmptyWorkspaceIDIsInvalidArgument pins that `id` is the sole identifier: a
// ref with only a dir identifies nothing.
func TestEmptyWorkspaceIDIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.SelectWorkspace(context.Background(),
		connect.NewRequest(&agentreplv1.SelectWorkspaceRequest{
			Workspace: &workspacev1.WorkspaceRef{Dir: testWorkspaceDir},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestUnsetOneofIsInvalidArgument pins that an unset oneof is an error rather
// than a defaulted arm.
func TestUnsetOneofIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.Interrupt(context.Background(),
		connect.NewRequest(&agentreplv1.InterruptRequest{Workspace: ref()}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestUnspecifiedPromptOriginIsInvalidArgument pins that SubmitPrompt's origin
// is REQUIRED: the UNSPECIFIED enum value is not a value.
func TestUnspecifiedPromptOriginIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.SubmitPrompt(context.Background(),
		connect.NewRequest(&agentreplv1.SubmitPromptRequest{
			Workspace:      ref(),
			Said:           said("hello"),
			IdempotencyKey: "k1",
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestAPresentDeliveryMustNameOneTheDaemonHonors pins SubmitPromptRequest's
// optional delivery: absent is the ordinary delivery, UNSPECIFIED is never
// sent, and an unknown value is never read as the ordinary delivery.
func TestAPresentDeliveryMustNameOneTheDaemonHonors(t *testing.T) {
	tests := []struct {
		name     string
		delivery agentreplv1.SubmitPromptDelivery
	}{
		{name: "UNSPECIFIED is never sent", delivery: agentreplv1.SubmitPromptDelivery_SUBMIT_PROMPT_DELIVERY_UNSPECIFIED},
		{name: "an unknown value is refused", delivery: agentreplv1.SubmitPromptDelivery(99)},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)
			req := submitRequest()
			req.Delivery = &tc.delivery

			// Act.
			_, err := h.Client.SubmitPrompt(context.Background(), connect.NewRequest(req))

			// Assert.
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
		})
	}
}

// TestEmptyPromptBlocksIsInvalidArgument pins that a prompt with no blocks is
// refused: a submission that says nothing is not a submission.
func TestEmptyPromptBlocksIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.SubmitPrompt(context.Background(),
		connect.NewRequest(&agentreplv1.SubmitPromptRequest{
			Workspace:      ref(),
			Said:           &conversationv1.UserSaid{Content: &conversationv1.UserContent{}},
			IdempotencyKey: "k1",
			Origin:         conversationv1.PromptOrigin_PROMPT_ORIGIN_USER_SENT,
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestEmptyFeedIDValueIsInvalidArgument pins that a present-but-empty FeedId is
// a validation failure rather than an undecodable-feed refusal.
func TestEmptyFeedIDValueIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.OpenFeed(context.Background(),
		connect.NewRequest(&agentreplv1.OpenFeedRequest{
			Workspace: ref(),
			Feed:      &frontendv1.FeedId{},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestUnsetDrainReasonIsInvalidArgument pins that a scheduled drain names its
// reason: the daemon never guesses one.
func TestUnsetDrainReasonIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.UpdateShutdownSchedule(context.Background(),
		connect.NewRequest(&agentreplv1.UpdateShutdownScheduleRequest{
			Action: &agentreplv1.UpdateShutdownScheduleRequest_Schedule{
				Schedule: &agentreplv1.UpdateShutdownScheduleSchedule{AtMs: 1},
			},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestRepositoryRefNamingNothingIsInvalidArgument pins that a ref naming
// neither an id nor a dir identifies nothing.
func TestRepositoryRefNamingNothingIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.CreateWorkspace(context.Background(),
		connect.NewRequest(&agentreplv1.CreateWorkspaceRequest{
			Repository: &workspacev1.RepositoryRef{},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

// TestUnsetClientLogLevelIsInvalidArgument pins that a client record names its
// level.
func TestUnsetClientLogLevelIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.ClientLog(context.Background(),
		connect.NewRequest(&agentreplv1.ClientLogRequest{
			Source: &agentreplv1.ClientLogRequest_Workspace{Workspace: ref()},
			Record: &agentreplv1.ClientLogRecord{Site: "0123456789ab", Template: "a test record", Operation: "webapp.x", Message: "m"},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
	if err == nil || !strings.Contains(err.Error(), "level") {
		t.Fatalf("err = %v, want it to name the field level", err)
	}
}

// TestBlankOperatorDrainNoteIsInvalidArgument pins drain_reason.proto's own
// rule: the operator arm's note is REQUIRED NON-BLANK. An operator reason with
// nothing to say is `maintenance`, and the daemon does not accept one dressed
// as the other.
func TestBlankOperatorDrainNoteIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.UpdateShutdownSchedule(context.Background(),
		connect.NewRequest(&agentreplv1.UpdateShutdownScheduleRequest{
			Action: &agentreplv1.UpdateShutdownScheduleRequest_Schedule{
				Schedule: &agentreplv1.UpdateShutdownScheduleSchedule{
					AtMs: 1,
					Reason: &agentreplv1.DrainReason{
						Kind: &agentreplv1.DrainReason_Operator{
							Operator: &agentreplv1.DrainReasonOperator{Note: "   "},
						},
					},
				},
			},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
	if !strings.Contains(err.Error(), "note") {
		t.Fatalf("err = %v, want it to name the field note", err)
	}
}

// TestOperatorDrainNoteIsAccepted pins that a real note passes: the presence
// check must not refuse the arm it exists to protect.
func TestOperatorDrainNoteIsAccepted(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.UpdateShutdownSchedule(context.Background(),
		connect.NewRequest(&agentreplv1.UpdateShutdownScheduleRequest{
			Action: &agentreplv1.UpdateShutdownScheduleRequest_Schedule{
				Schedule: &agentreplv1.UpdateShutdownScheduleSchedule{
					AtMs: 1,
					Reason: &agentreplv1.DrainReason{
						Kind: &agentreplv1.DrainReason_Operator{
							Operator: &agentreplv1.DrainReasonOperator{Note: "rebooting the host"},
						},
					},
				},
			},
		}))

	// Assert.
	if err != nil {
		t.Fatalf("UpdateShutdownSchedule with a real operator note = %v, want a success", err)
	}
}

func TestEditHeldPromptRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  func() *agentreplv1.EditHeldPromptRequest
	}{
		{"no turn", func() *agentreplv1.EditHeldPromptRequest {
			req := editRequest("begin")
			req.Turn = nil
			return req
		}},
		{"a blank turn", func() *agentreplv1.EditHeldPromptRequest {
			req := editRequest("begin")
			req.Turn = &conversationv1.TurnId{}
			return req
		}},
		{"no step", func() *agentreplv1.EditHeldPromptRequest {
			req := editRequest("begin")
			req.Action = nil
			return req
		}},
		{"a commit with no content", func() *agentreplv1.EditHeldPromptRequest {
			req := editRequest("begin")
			req.Action = &agentreplv1.EditHeldPromptRequest_Commit{Commit: &agentreplv1.EditHeldPromptCommit{}}
			return req
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.EditHeldPrompt(context.Background(), connect.NewRequest(tt.req()))

			// Assert.
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
		})
	}
}

func TestEachRequestValidatorNamesTheFieldItRefusesWithTargetsAndSources(t *testing.T) {
	tests := []struct {
		name  string
		check func() *connect.Error
		field string
	}{
		{
			name: "command support with no workspace",
			check: func() *connect.Error {
				return validateRequestCommandSupportRequest(&agentreplv1.RequestCommandSupportRequest{})
			},
			field: "workspace",
		},
		{
			name: "command support with no command",
			check: func() *connect.Error {
				return validateRequestCommandSupportRequest(&agentreplv1.RequestCommandSupportRequest{Workspace: ref()})
			},
			field: "command",
		},
		{
			name: "register with no dir",
			check: func() *connect.Error {
				return validateRegisterWorkspaceRequest(&agentreplv1.RegisterWorkspaceRequest{})
			},
			field: "dir",
		},
		{
			name: "set backlogged with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceBackloggedRequest(&agentreplv1.SetWorkspaceBackloggedRequest{})
			},
			field: "workspace",
		},
		{
			name: "set workspace name with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceNameRequest(&agentreplv1.SetWorkspaceNameRequest{Name: "better-name"})
			},
			field: "workspace",
		},
		{
			name: "set workspace name with a blank name",
			check: func() *connect.Error {
				return validateSetWorkspaceNameRequest(&agentreplv1.SetWorkspaceNameRequest{Workspace: ref(), Name: " "})
			},
			field: "name",
		},
		{
			name: "set workspace summary with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceSummaryRequest(&agentreplv1.SetWorkspaceSummaryRequest{LongSummary: "Fix it. Now.", ShortSummary: "Fix the footer"})
			},
			field: "workspace",
		},
		{
			name: "set workspace summary with a blank long summary",
			check: func() *connect.Error {
				return validateSetWorkspaceSummaryRequest(&agentreplv1.SetWorkspaceSummaryRequest{Workspace: ref(), LongSummary: " ", ShortSummary: "Fix the footer"})
			},
			field: "long_summary",
		},
		{
			name: "set workspace summary with a blank short summary",
			check: func() *connect.Error {
				return validateSetWorkspaceSummaryRequest(&agentreplv1.SetWorkspaceSummaryRequest{Workspace: ref(), LongSummary: "Fix it. Now.", ShortSummary: " "})
			},
			field: "short_summary",
		},
		{
			name: "set workspace activity with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceActivityRequest(&agentreplv1.SetWorkspaceActivityRequest{Activity: "Fixed the footer."})
			},
			field: "workspace",
		},
		{
			name: "set workspace activity with a blank activity",
			check: func() *connect.Error {
				return validateSetWorkspaceActivityRequest(&agentreplv1.SetWorkspaceActivityRequest{Workspace: ref(), Activity: " "})
			},
			field: "activity",
		},
		{
			name: "validate workspace name with a blank name",
			check: func() *connect.Error {
				return validateValidateWorkspaceNameRequest(&agentreplv1.ValidateWorkspaceNameRequest{Name: " "})
			},
			field: "name",
		},
		{
			name: "change links with no workspace",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{})
			},
			field: "workspace",
		},
		{
			name: "change links with no change arm",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref()})
			},
			field: "change",
		},
		{
			name: "change links with a set of a blank url",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: " ", Label: "The doc"}}})
			},
			field: "set.url",
		},
		{
			name: "change links with a set of a blank label",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: "https://x", Label: " "}}})
			},
			field: "set.label",
		},
		{
			name: "change links with a set saying no ownership",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Set{Set: &agentreplv1.ChangeWorkspaceLinksSet{Url: "https://x", Label: "The doc"}}})
			},
			field: "set.ownership",
		},
		{
			name: "change links with a removal of a blank url",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Remove{Remove: &agentreplv1.ChangeWorkspaceLinksRemove{}}})
			},
			field: "remove.url",
		},
		{
			name: "change links with an empty show",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Show{Show: &agentreplv1.ChangeWorkspaceLinksShow{}}})
			},
			field: "show.urls",
		},
		{
			name: "change links with a show of a blank url",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Show{Show: &agentreplv1.ChangeWorkspaceLinksShow{Urls: []string{" "}}}})
			},
			field: "show.urls",
		},
		{
			name: "change links with a show naming a url twice",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Show{Show: &agentreplv1.ChangeWorkspaceLinksShow{Urls: []string{"https://x", "https://x"}}}})
			},
			field: "show.urls",
		},
		{
			name: "change links with an empty relabel",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: nil}}})
			},
			field: "relabel.labels",
		},
		{
			name: "change links with a relabel of a blank url",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: []*agentreplv1.ChangeWorkspaceLinksRelabeling{{Url: " ", Label: "The doc"}}}}})
			},
			field: "relabel.labels.url",
		},
		{
			name: "change links with a relabel to a blank label",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: []*agentreplv1.ChangeWorkspaceLinksRelabeling{{Url: "https://x", Label: " "}}}}})
			},
			field: "relabel.labels.label",
		},
		{
			name: "change links with a relabel naming a url twice",
			check: func() *connect.Error {
				return validateChangeWorkspaceLinksRequest(&agentreplv1.ChangeWorkspaceLinksRequest{Workspace: ref(), Change: &agentreplv1.ChangeWorkspaceLinksRequest_Relabel{Relabel: &agentreplv1.ChangeWorkspaceLinksRelabel{Labels: []*agentreplv1.ChangeWorkspaceLinksRelabeling{{Url: "https://x", Label: "The doc"}, {Url: "https://x", Label: "The other doc"}}}}})
			},
			field: "relabel.labels",
		},
		{
			name: "swap with no workspace",
			check: func() *connect.Error {
				return validateSwapWorkspacesRequest(&agentreplv1.SwapWorkspacesRequest{
					Target: &workspacev1.WorkspaceRef{Id: "ws-2"},
				})
			},
			field: "workspace",
		},
		{
			name: "set backlogged with no visibility arm",
			check: func() *connect.Error {
				return validateSetWorkspaceBackloggedRequest(&agentreplv1.SetWorkspaceBackloggedRequest{Workspace: ref()})
			},
			field: "visibility",
		},
		{
			name: "set parent with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceParentRequest(&agentreplv1.SetWorkspaceParentRequest{})
			},
			field: "workspace",
		},
		{
			name: "set parent with no parent arm",
			check: func() *connect.Error {
				return validateSetWorkspaceParentRequest(&agentreplv1.SetWorkspaceParentRequest{Workspace: ref()})
			},
			field: "parent",
		},
		{
			name: "set parent as a child of no workspace",
			check: func() *connect.Error {
				return validateSetWorkspaceParentRequest(&agentreplv1.SetWorkspaceParentRequest{Workspace: ref(),
					Parent: &agentreplv1.SetWorkspaceParentRequest_ChildOf{ChildOf: &agentreplv1.SetWorkspaceParentChild{}}})
			},
			field: "child_of.parent",
		},
		{
			name: "move with no workspace",
			check: func() *connect.Error {
				return validateMoveWorkspaceRequest(&agentreplv1.MoveWorkspaceRequest{
					Target: &workspacev1.WorkspaceRef{Id: "ws-2"},
				})
			},
			field: "workspace",
		},
		{
			name: "move with no target",
			check: func() *connect.Error {
				return validateMoveWorkspaceRequest(&agentreplv1.MoveWorkspaceRequest{Workspace: ref()})
			},
			field: "target",
		},
		{
			name: "move of a workspace onto its own tab",
			check: func() *connect.Error {
				return validateMoveWorkspaceRequest(&agentreplv1.MoveWorkspaceRequest{
					Workspace: ref(), Target: ref(),
				})
			},
			field: "target",
		},
		{
			name: "swap with no target",
			check: func() *connect.Error {
				return validateSwapWorkspacesRequest(&agentreplv1.SwapWorkspacesRequest{Workspace: ref()})
			},
			field: "target",
		},
		{
			name: "swap of a workspace with itself",
			check: func() *connect.Error {
				return validateSwapWorkspacesRequest(&agentreplv1.SwapWorkspacesRequest{
					Workspace: ref(), Target: ref(),
				})
			},
			field: "target",
		},
		{name: "create with no requester", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) { r.Requester = nil }))
		}, field: "requester"},
		{name: "create with a requesting workspace naming nothing", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Requester = workspaceRequester(&workspacev1.WorkspaceRef{})
			}))
		}, field: "requester.workspace.workspace.id"},
		{name: "create with no context origin", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) { r.ContextOrigin = nil }))
		}, field: "context_origin"},
		{name: "create forking no workspace", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.ContextOrigin = forkContext(&workspacev1.WorkspaceRef{})
			}))
		}, field: "context_origin.fork.workspace.id"},
		{name: "create with no relationship", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{}}
			}))
		}, field: "standard.relationship"},
		{name: "create of a child naming no parent", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{Relationship: childRelationship(&workspacev1.WorkspaceRef{})}}
			}))
		}, field: "standard.relationship.child.parent.id"},
		{name: "create with a landing target naming no arm", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{
					Relationship: peerRelationship(), LandingTarget: &agentreplv1.WorkspaceLandingTarget{}}}
			}))
		}, field: "standard.landing_target"},
		{name: "create landing into no workspace", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{
					Relationship: peerRelationship(), LandingTarget: &agentreplv1.WorkspaceLandingTarget{Target: &agentreplv1.WorkspaceLandingTarget_Workspace{
						Workspace: &agentreplv1.WorkspaceLandingTargetWorkspace{Workspace: &workspacev1.WorkspaceRef{}}}}}}
			}))
		}, field: "standard.landing_target.workspace.workspace.id"},
		{name: "create of a one-shot with no relationship", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: &agentreplv1.CreateWorkspaceOneShot{Prompt: workspace.SaidText("fix the feed")}}
			}))
		}, field: "one_shot.relationship"},
		{name: "create of a one-shot whose context names no workspace", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_OneShot{OneShot: &agentreplv1.CreateWorkspaceOneShot{
					Prompt: workspace.SaidText("fix the feed"), Relationship: peerRelationship(), Context: &agentreplv1.CreateWorkspaceOneShotContext{}}}
			}))
		}, field: "one_shot.context.workspace"},
		{name: "create with a placement naming no target", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Placement = &agentreplv1.CreateWorkspacePlacement{}
			}))
		}, field: "placement.target"},
		{name: "create with a placement into a blank subsection name", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Placement = &agentreplv1.CreateWorkspacePlacement{Target: &agentreplv1.CreateWorkspacePlacement_Subsection{Subsection: " "}}
			}))
		}, field: "placement.subsection"},
		{name: "create naming no originator", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) { r.Originator = nil }))
		}, field: "originator"},
		{name: "create with an originator naming no arm", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) { r.Originator = &agentreplv1.WorkspaceOriginator{} }))
		}, field: "originator"},
		{name: "an emoji-ack create naming no slack message", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) { r.Originator = emojiAckOriginator() }))
		}, field: "originator.emoji_ack"},
		{name: "create with a builtin deploy hook", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.GetStandard().DeployHooks = &agentreplv1.CreateWorkspaceDeployHooks{PreDeploy: []*repoconfigv1.Hook{{Hook: &repoconfigv1.Hook_Builtin{Builtin: &repoconfigv1.HookBuiltIn{}}}}}
			}))
		}, field: "standard.deploy_hooks.pre_deploy[0]"},
		{name: "create with a builtin post-deploy hook", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.GetStandard().DeployHooks = &agentreplv1.CreateWorkspaceDeployHooks{PostDeploy: []*repoconfigv1.Hook{{Hook: &repoconfigv1.Hook_Builtin{Builtin: &repoconfigv1.HookBuiltIn{}}}}}
			}))
		}, field: "standard.deploy_hooks.post_deploy[0]"},
		{name: "a resume naming its repository by nothing", check: func() *connect.Error {
			return validateUpdateMergeQueueRequest(&agentreplv1.UpdateMergeQueueRequest{Requester: userRequester(),
				Action: &agentreplv1.UpdateMergeQueueRequest_Resume{Resume: &agentreplv1.UpdateMergeQueueResume{Repository: &workspacev1.RepositoryRef{}}}})
		}, field: "resume.repository"},
		{name: "create with a slack origin that links no message", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.SlackOrigin = &agentreplv1.CreateWorkspaceSlackOrigin{ThreadUrl: "https://w.slack.com/archives/C1"}
			}))
		}, field: "slack_origin.thread_url"},
		{
			name: "set priority with no workspace",
			check: func() *connect.Error {
				return validateSetWorkspacePriorityRequest(&agentreplv1.SetWorkspacePriorityRequest{})
			},
			field: "workspace",
		},
		{
			name: "set priority with a priority that sets no level arm",
			check: func() *connect.Error {
				return validateSetWorkspacePriorityRequest(&agentreplv1.SetWorkspacePriorityRequest{
					Workspace: ref(),
					Priority:  &agentreplv1.WorkspacePriority{},
				})
			},
			field: "priority.level",
		},
		{
			name:  "open external with no workspace",
			check: func() *connect.Error { return validateOpenExternalRequest(&agentreplv1.OpenExternalRequest{}) },
			field: "workspace",
		},
		{
			name: "open external with no url",
			check: func() *connect.Error {
				return validateOpenExternalRequest(&agentreplv1.OpenExternalRequest{Workspace: ref()})
			},
			field: "url",
		},
		{
			name:  "open in editor with no workspace",
			check: func() *connect.Error { return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{}) },
			field: "workspace",
		},
		{
			name: "open in editor with no target",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref()})
			},
			field: "target",
		},
		{
			name: "open in editor with an empty workspace file",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_WorkspaceFile{WorkspaceFile: &agentreplv1.OpenInEditorWorkspaceFile{}}})
			},
			field: "workspace_file.path",
		},
		{
			name: "open in editor with an empty test log token",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_MergeTestLog{MergeTestLog: &frontendv1.FeedMergeTestLogToken{}}})
			},
			field: "merge_test_log.value",
		},
		{
			name: "open in editor of a commit log with no repository dir",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_CommitLog{CommitLog: &agentreplv1.OpenInEditorCommitLog{Branch: "master", Commit: "abc"}}})
			},
			field: "commit_log.repository_dir",
		},
		{
			name: "open in editor of a commit log with no branch",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_CommitLog{CommitLog: &agentreplv1.OpenInEditorCommitLog{RepositoryDir: "/repo", Commit: "abc"}}})
			},
			field: "commit_log.branch",
		},
		{
			name: "open in editor of a commit log with no commit",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_CommitLog{CommitLog: &agentreplv1.OpenInEditorCommitLog{RepositoryDir: "/repo", Branch: "master"}}})
			},
			field: "commit_log.commit",
		},
		{
			name: "open in editor of an empty terminal command",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_TerminalCommand{TerminalCommand: &agentreplv1.OpenInEditorTerminalCommand{}}})
			},
			field: "terminal_command.command",
		},
		{
			name: "open in editor of a whitespace-only terminal command",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_TerminalCommand{TerminalCommand: &agentreplv1.OpenInEditorTerminalCommand{Command: " \n\t"}}})
			},
			field: "terminal_command.command",
		},
		{
			name:  "finish with no workspace",
			check: func() *connect.Error { return validateFinishWorkspaceRequest(&agentreplv1.FinishWorkspaceRequest{}) },
			field: "workspace",
		},
		{name: "finish with no requester", check: func() *connect.Error {
			req := ownFinish()
			req.Requester = nil
			return validateFinishWorkspaceRequest(req)
		}, field: "requester"},
		{name: "finish with no outcome", check: func() *connect.Error {
			req := ownFinish()
			req.Outcome = nil
			return validateFinishWorkspaceRequest(req)
		}, field: "outcome"},
		{name: "a queued landing with no placement", check: func() *connect.Error {
			land := ownFinish().GetLand()
			land.Placement = nil
			return validateQueuedFinishPlacement(land)
		}, field: "land.placement"},
		{name: "a landing with a placement naming no arm", check: func() *connect.Error {
			req := ownFinish()
			req.GetLand().Placement = &agentreplv1.MergeQueuePlacement{}
			return validateFinishWorkspaceRequest(req)
		}, field: "land.placement"},
		{name: "a landing with a version increment naming no arm", check: func() *connect.Error {
			req := ownFinish()
			req.GetLand().VersionIncrement = &agentreplv1.MergeWorkspaceVersionIncrement{}
			return validateFinishWorkspaceRequest(req)
		}, field: "land.version_increment.increment"},
		{name: "submit prompt with no said", check: func() *connect.Error {
			req := submitRequest()
			req.Said = nil
			req.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_WEBAPP_USER_SENT
			return validateSubmitPromptRequest(req)
		}, field: "said"},
		{name: "submit prompt with an unspecified origin", check: func() *connect.Error {
			req := submitRequest()
			req.Origin = conversationv1.PromptOrigin_PROMPT_ORIGIN_UNSPECIFIED
			return validateSubmitPromptRequest(req)
		}, field: "origin"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			err := tc.check()

			// Assert.
			if err == nil {
				t.Fatal("the validator accepted a request missing a required field")
			}
			if connect.CodeOf(err) != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", connect.CodeOf(err))
			}
			if !strings.HasPrefix(err.Message(), tc.field+":") {
				t.Fatalf("message = %q, want it to name the field %q", err.Message(), tc.field)
			}
		})
	}
}

func TestEachRequestValidatorAcceptsAWellFormedRequestWithTargetsAndSources(t *testing.T) {
	tests := []struct {
		name  string
		check func() *connect.Error
	}{
		{
			name: "command support",
			check: func() *connect.Error {
				return validateRequestCommandSupportRequest(&agentreplv1.RequestCommandSupportRequest{
					Workspace: ref(), Command: "/merge",
				})
			},
		},
		{
			name: "register",
			check: func() *connect.Error {
				return validateRegisterWorkspaceRequest(&agentreplv1.RegisterWorkspaceRequest{Dir: testWorkspaceDir})
			},
		},
		{
			name: "set backlogged",
			check: func() *connect.Error {
				return validateSetWorkspaceBackloggedRequest(&agentreplv1.SetWorkspaceBackloggedRequest{
					Workspace:  ref(),
					Visibility: &agentreplv1.SetWorkspaceBackloggedRequest_Hide{Hide: &agentreplv1.SetWorkspaceBackloggedHide{}},
				})
			},
		},
		{
			name: "set parent to top-level",
			check: func() *connect.Error {
				return validateSetWorkspaceParentRequest(&agentreplv1.SetWorkspaceParentRequest{Workspace: ref(),
					Parent: &agentreplv1.SetWorkspaceParentRequest_TopLevel{TopLevel: &agentreplv1.SetWorkspaceParentTopLevel{}}})
			},
		},
		{
			name: "set parent as a child",
			check: func() *connect.Error {
				return validateSetWorkspaceParentRequest(&agentreplv1.SetWorkspaceParentRequest{Workspace: ref(),
					Parent: &agentreplv1.SetWorkspaceParentRequest_ChildOf{ChildOf: &agentreplv1.SetWorkspaceParentChild{Parent: ref()}}})
			},
		},
		{
			name: "move of one workspace onto another",
			check: func() *connect.Error {
				return validateMoveWorkspaceRequest(&agentreplv1.MoveWorkspaceRequest{
					Workspace: ref(), Target: &workspacev1.WorkspaceRef{Id: "ws-2"},
				})
			},
		},
		{
			name: "swap of one workspace with another",
			check: func() *connect.Error {
				return validateSwapWorkspacesRequest(&agentreplv1.SwapWorkspacesRequest{
					Workspace: ref(), Target: &workspacev1.WorkspaceRef{Id: "ws-2"},
				})
			},
		},
		{
			// An UNSET priority is the CLEAR spelling, which is legal.
			name: "set priority clearing the priority",
			check: func() *connect.Error {
				return validateSetWorkspacePriorityRequest(&agentreplv1.SetWorkspacePriorityRequest{Workspace: ref()})
			},
		},
		{
			name: "open external",
			check: func() *connect.Error {
				return validateOpenExternalRequest(&agentreplv1.OpenExternalRequest{
					Workspace: ref(), Url: "https://example.invalid",
				})
			},
		},
		{
			name: "open in editor of a workspace file",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_WorkspaceFile{WorkspaceFile: &agentreplv1.OpenInEditorWorkspaceFile{Path: "/tmp/a.go"}}})
			},
		},
		{
			name: "open in editor of a commit log",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_CommitLog{CommitLog: &agentreplv1.OpenInEditorCommitLog{RepositoryDir: "/repo", Branch: "master", Commit: "abc"}}})
			},
		},
		{
			name: "open in editor of a terminal command",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_TerminalCommand{TerminalCommand: &agentreplv1.OpenInEditorTerminalCommand{Command: "ls -la"}}})
			},
		},
		{
			name: "open in editor of a test log",
			check: func() *connect.Error {
				return validateOpenInEditorRequest(&agentreplv1.OpenInEditorRequest{Workspace: ref(),
					Target: &agentreplv1.OpenInEditorRequest_MergeTestLog{MergeTestLog: &frontendv1.FeedMergeTestLogToken{Value: "lease/1"}}})
			},
		},
		{name: "finish a workspace", check: func() *connect.Error { return validateFinishWorkspaceRequest(ownFinish()) }},
		{name: "finish a workspace as delivered", check: func() *connect.Error {
			return validateFinishWorkspaceRequest(deliveredFinish(userRequester(), false))
		}},
		{name: "finish a workspace as abandoned", check: func() *connect.Error {
			return validateFinishWorkspaceRequest(abandonedFinish(userRequester(), true))
		}},
		{name: "create a standard workspace", check: func() *connect.Error { return validateCreateWorkspaceRequest(validCreate(nil)) }},
		{name: "create a child that forks another workspace", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.Form = &agentreplv1.CreateWorkspaceRequest_Standard{Standard: &agentreplv1.CreateWorkspaceStandard{Relationship: childRelationship(ref())}}
				r.ContextOrigin = forkContext(&workspacev1.WorkspaceRef{Id: "ws-other"})
			}))
		}},
		{name: "create with a prompt post-deploy hook", check: func() *connect.Error {
			return validateCreateWorkspaceRequest(validCreate(func(r *agentreplv1.CreateWorkspaceRequest) {
				r.GetStandard().DeployHooks = &agentreplv1.CreateWorkspaceDeployHooks{PostDeploy: []*repoconfigv1.Hook{{Hook: &repoconfigv1.Hook_Prompt{Prompt: &repoconfigv1.HookPrompt{Text: "announce the deploy"}}}}}
			}))
		}},
		{name: "a resume scoped to one repository", check: func() *connect.Error {
			return validateUpdateMergeQueueRequest(&agentreplv1.UpdateMergeQueueRequest{Requester: userRequester(),
				Action: &agentreplv1.UpdateMergeQueueRequest_Resume{Resume: &agentreplv1.UpdateMergeQueueResume{Repository: &workspacev1.RepositoryRef{Id: "repo-1"}}}})
		}},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act.
			err := tc.check()

			// Assert.
			if err != nil {
				t.Fatalf("a well-formed request was refused: %v", err)
			}
		})
	}
}

func TestFoldHeldPromptRefusesAMalformedRequest(t *testing.T) {
	tests := []struct {
		name string
		req  func() *agentreplv1.FoldHeldPromptRequest
	}{
		{"no turn", func() *agentreplv1.FoldHeldPromptRequest {
			req := foldRequest()
			req.Turn = nil
			return req
		}},
		{"a blank turn", func() *agentreplv1.FoldHeldPromptRequest {
			req := foldRequest()
			req.Turn = &conversationv1.TurnId{}
			return req
		}},
		{"no entry ahead", func() *agentreplv1.FoldHeldPromptRequest {
			req := foldRequest()
			req.Above = nil
			return req
		}},
		{"a blank entry ahead", func() *agentreplv1.FoldHeldPromptRequest {
			req := foldRequest()
			req.Above = &conversationv1.TurnId{}
			return req
		}},
		{"the entry ahead is the folded entry", func() *agentreplv1.FoldHeldPromptRequest {
			req := foldRequest()
			req.Above = &conversationv1.TurnId{Value: req.GetTurn().GetValue()}
			return req
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange.
			h := newHarness(t)

			// Act.
			_, err := h.Client.FoldHeldPrompt(context.Background(), connect.NewRequest(tt.req()))

			// Assert.
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
			if len(h.Queue.folds) != 0 {
				t.Fatalf("folds = %v, want a malformed request never to reach the queue", h.Queue.folds)
			}
		})
	}
}

func TestUpdateClassifierPromptRefusesAMalformedRequest(t *testing.T) {
	// Arrange.
	tests := []struct {
		name string
		req  func() *agentreplv1.UpdateClassifierPromptRequest
	}{
		{"a blank instruction", func() *agentreplv1.UpdateClassifierPromptRequest {
			req := classifierPromptRequest()
			req.Instruction = "  \n"
			return req
		}},
		{"no example", func() *agentreplv1.UpdateClassifierPromptRequest {
			req := classifierPromptRequest()
			req.Example = nil
			return req
		}},
		{"an unspecified route", func() *agentreplv1.UpdateClassifierPromptRequest {
			req := classifierPromptRequest()
			req.Example.Route = agentreplv1.ClassifierRoute_CLASSIFIER_ROUTE_UNSPECIFIED
			return req
		}},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			h := newHarness(t)

			// Act.
			_, err := h.Client.UpdateClassifierPrompt(context.Background(), connect.NewRequest(tt.req()))

			// Assert.
			if code := connectCode(t, err); code != connect.CodeInvalidArgument {
				t.Fatalf("code = %v, want InvalidArgument", code)
			}
			if len(h.ClassifierPrompt.updates) != 0 {
				t.Fatalf("a malformed request reached the updater")
			}
		})
	}
}

func TestUpdateClassifierPromptAcceptsAnExampleWithNoText(t *testing.T) {
	// Arrange: a prompt that was only an image still had a verdict.
	h := newHarness(t)
	req := classifierPromptRequest()
	req.Example.Text = ""

	// Act.
	_, err := h.Client.UpdateClassifierPrompt(context.Background(), connect.NewRequest(req))

	// Assert.
	if err != nil {
		t.Fatalf("UpdateClassifierPrompt = %v, want it accepted", err)
	}
}

func TestClientLogWithNoSourceIsInvalidArgument(t *testing.T) {
	// Arrange.
	h := newHarness(t)

	// Act.
	_, err := h.Client.ClientLog(context.Background(),
		connect.NewRequest(&agentreplv1.ClientLogRequest{
			Record: &agentreplv1.ClientLogRecord{
				Site: "0123456789ab", Template: "a test record",
				Level:     &agentreplv1.ClientLogRecord_Info{Info: &agentreplv1.ClientLogLevelInfo{}},
				Operation: "webapp.x",
				Message:   "m",
			},
		}))

	// Assert.
	if code := connectCode(t, err); code != connect.CodeInvalidArgument {
		t.Fatalf("code = %v, want InvalidArgument", code)
	}
}

func TestValidateRowLabelRefusesAMoveNamingNoRowOrNoLabel(t *testing.T) {
	tests := []struct {
		name      string
		row       *frontendv1.FeedId
		label     string
		wantField string
	}{
		{name: "a row and a label", row: &frontendv1.FeedId{Value: "r1"}, label: "1.1"},
		{name: "no row", label: "1.1", wantField: "move.branch.row"},
		{name: "a row with no value", row: &frontendv1.FeedId{}, label: "1.1", wantField: "move.branch.row.value"},
		{name: "no label", row: &frontendv1.FeedId{Value: "r1"}, wantField: "move.branch.label"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := validateRowLabel("move.branch", tc.row, tc.label, "a branch names its node's label")

			// Assert
			if tc.wantField == "" {
				if err != nil {
					t.Fatalf("validateRowLabel = %v, want nil", err)
				}
				return
			}
			if err == nil || err.Code() != connect.CodeInvalidArgument || !strings.HasPrefix(err.Message(), tc.wantField+":") {
				t.Fatalf("validateRowLabel = %v, want InvalidArgument on %s", err, tc.wantField)
			}
		})
	}
}

func TestEveryRowAndLabelMoveIsValidatedThroughValidateRowLabel(t *testing.T) {
	tests := []struct {
		name      string
		move      *agentreplv1.SelectFeedRowRequest
		wantField string
	}{
		{name: "answer", move: &agentreplv1.SelectFeedRowRequest{Workspace: ref(), Move: &agentreplv1.SelectFeedRowRequest_Answer{
			Answer: &agentreplv1.SelectFeedRowAnswer{Row: &frontendv1.FeedId{Value: "r1"}}}}, wantField: "move.answer.label"},
		{name: "entry", move: &agentreplv1.SelectFeedRowRequest{Workspace: ref(), Move: &agentreplv1.SelectFeedRowRequest_Entry{
			Entry: &agentreplv1.SelectFeedRowEntry{Row: &frontendv1.FeedId{Value: "r1"}}}}, wantField: "move.entry.label"},
		{name: "branch", move: &agentreplv1.SelectFeedRowRequest{Workspace: ref(), Move: &agentreplv1.SelectFeedRowRequest_Branch{
			Branch: &agentreplv1.SelectFeedRowBranch{Label: "1.1"}}}, wantField: "move.branch.row"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := validateSelectFeedRowRequest(tc.move)

			// Assert
			if err == nil || !strings.HasPrefix(err.Message(), tc.wantField+":") {
				t.Fatalf("validateSelectFeedRowRequest = %v, want InvalidArgument on %s", err, tc.wantField)
			}
		})
	}
}

func TestValidateDistinctWorkspaceRefs(t *testing.T) {
	one := &workspacev1.WorkspaceRef{Id: "ws-1", Dir: "/w/1"}
	two := &workspacev1.WorkspaceRef{Id: "ws-2", Dir: "/w/2"}
	tests := []struct {
		name      string
		refs      []*workspacev1.WorkspaceRef
		wantField string
		wantSeen  []string
	}{
		{name: "distinct refs answer their ids", refs: []*workspacev1.WorkspaceRef{one, two}, wantSeen: []string{"ws-1", "ws-2"}},
		{name: "no ref", refs: nil, wantField: "list"},
		{name: "a malformed ref", refs: []*workspacev1.WorkspaceRef{one, {}}, wantField: "list[1]"},
		{name: "one workspace twice", refs: []*workspacev1.WorkspaceRef{one, two, one}, wantField: "list[2]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			seen, err := validateDistinctWorkspaceRefs("list", tt.refs)

			// Assert
			if tt.wantField != "" {
				if err == nil || err.Code() != connect.CodeInvalidArgument || !strings.Contains(err.Message(), tt.wantField) {
					t.Fatalf("err = %v, want invalid argument naming %s", err, tt.wantField)
				}
				return
			}
			if err != nil || len(seen) != len(tt.wantSeen) {
				t.Fatalf("seen = %v (%v), want %v", seen, err, tt.wantSeen)
			}
			for _, id := range tt.wantSeen {
				if !seen[id] {
					t.Fatalf("seen = %v, want %s", seen, id)
				}
			}
		})
	}
}

func TestValidateModelPick(t *testing.T) {
	cases := []struct {
		name  string
		req   *agentreplv1.SetModelRequest
		field string
	}{
		{name: "a well-formed pick", req: &agentreplv1.SetModelRequest{Workspace: ref(), Model: &conversationv1.AgentModel{Name: "opus"}}},
		{name: "no workspace", req: &agentreplv1.SetModelRequest{Model: &conversationv1.AgentModel{Name: "opus"}}, field: "workspace"},
		{name: "no model", req: &agentreplv1.SetModelRequest{Workspace: ref()}, field: "model"},
		{name: "a nameless model", req: &agentreplv1.SetModelRequest{Workspace: ref(), Model: &conversationv1.AgentModel{}}, field: "model.name"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			// Act
			err := validateModelPick(tc.req)

			// Assert
			if tc.field == "" {
				if err != nil {
					t.Fatalf("validateModelPick = %v, want nil", err)
				}
				return
			}
			if connect.CodeOf(err) != connect.CodeInvalidArgument || !strings.Contains(err.Error(), tc.field) {
				t.Fatalf("validateModelPick = %v, want InvalidArgument naming %s", err, tc.field)
			}
		})
	}
}

// TestEveryModelPickIsValidatedThroughValidateModelPick pins that SetModel and
// SetDefaultModel answer the same malformed echo identically, so a hand-rolled
// validator that drifted from the shared one fails here.
func TestEveryModelPickIsValidatedThroughValidateModelPick(t *testing.T) {
	malformed := []struct {
		name      string
		workspace *workspacev1.WorkspaceRef
		model     *conversationv1.AgentModel
	}{
		{name: "no workspace", model: &conversationv1.AgentModel{Name: "opus"}},
		{name: "no model", workspace: ref()},
		{name: "a nameless model", workspace: ref(), model: &conversationv1.AgentModel{}},
	}
	for _, tc := range malformed {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange
			want := validateModelPick(&agentreplv1.SetModelRequest{Workspace: tc.workspace, Model: tc.model})

			// Act
			setModel := validateSetModelRequest(&agentreplv1.SetModelRequest{Workspace: tc.workspace, Model: tc.model})
			setDefault := validateSetDefaultModelRequest(&agentreplv1.SetDefaultModelRequest{Workspace: tc.workspace, Model: tc.model})

			// Assert
			if setModel.Error() != want.Error() || setDefault.Error() != want.Error() {
				t.Fatalf("SetModel = %v, SetDefaultModel = %v, want both %v", setModel, setDefault, want)
			}
		})
	}
}

func boolPtr(b bool) *bool { return &b }

// saidBlocks is a composed prompt of exactly BLOCKS.
func saidBlocks(blocks ...*conversationv1.UserContentBlock) *conversationv1.UserSaid {
	return &conversationv1.UserSaid{Content: &conversationv1.UserContent{Blocks: blocks}}
}

func textBlock(text string) *conversationv1.UserContentBlock {
	return &conversationv1.UserContentBlock{Block: &conversationv1.UserContentBlock_Text{Text: &conversationv1.TextBlock{Text: text}}}
}

func imageBlock(path string) *conversationv1.UserContentBlock {
	return &conversationv1.UserContentBlock{Block: &conversationv1.UserContentBlock_Image{Image: &conversationv1.ImageBlock{
		MediaType: "image/png", Location: &conversationv1.ImageBlock_Path{Path: &conversationv1.ImageBlockPath{Path: path}},
	}}}
}

func TestValidateCreationPrompt(t *testing.T) {
	quote := &conversationv1.UserContentBlock{Block: &conversationv1.UserContentBlock_Quote{Quote: &conversationv1.UserQuoteBlock{}}}
	tests := []struct {
		name      string
		said      *conversationv1.UserSaid
		wantField string
	}{
		{name: "words alone pass", said: saidBlocks(textBlock("fix it"))},
		{name: "words and images pass", said: saidBlocks(textBlock("fix it"), imageBlock("/a.png"), imageBlock("/b.png"))},
		{name: "an image before the words passes", said: saidBlocks(imageBlock("/a.png"), textBlock("fix it"))},
		{name: "a prompt with no blocks is refused", said: saidBlocks(), wantField: "p.content.blocks"},
		{name: "images without words are refused", said: saidBlocks(imageBlock("/a.png")), wantField: "p.content.blocks"},
		{name: "images beside blank words are refused", said: saidBlocks(textBlock(" \n"), imageBlock("/a.png")), wantField: "p.content.blocks"},
		{name: "a quote block is refused", said: saidBlocks(textBlock("fix it"), quote), wantField: "p.content.blocks[1]"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Act
			err := validateCreationPrompt("p", tt.said)

			// Assert
			if tt.wantField == "" {
				if err != nil {
					t.Fatalf("validateCreationPrompt = %v, want nil", err)
				}
				return
			}
			if err == nil || err.Code() != connect.CodeInvalidArgument || !strings.HasPrefix(err.Message(), tt.wantField+":") {
				t.Fatalf("validateCreationPrompt = %v, want invalid argument on %s", err, tt.wantField)
			}
		})
	}
}

func TestValidateClientLogRecordRefusesARecordWithoutItsSite(t *testing.T) {
	tests := []struct {
		name      string
		site      string
		template  string
		wantField string
	}{
		{name: "a site and a template", site: "0123456789ab", template: "drew {rows} rows"},
		{name: "no site", site: "", template: "drew {rows} rows", wantField: "record.site"},
		{name: "a site too short", site: "0123456789a", template: "drew {rows} rows", wantField: "record.site"},
		{name: "a site too long", site: "0123456789abc", template: "drew {rows} rows", wantField: "record.site"},
		{name: "a site in upper case", site: "0123456789AB", template: "drew {rows} rows", wantField: "record.site"},
		{name: "a site that is not hex", site: "0123456789xy", template: "drew {rows} rows", wantField: "record.site"},
		{name: "a blank template", site: "0123456789ab", template: "", wantField: "record.template"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			// Arrange.
			record := &agentreplv1.ClientLogRecord{
				Level:     &agentreplv1.ClientLogRecord_Info{Info: &agentreplv1.ClientLogLevelInfo{}},
				Operation: "webapp.x", Message: "drew 3 rows", Site: tc.site, Template: tc.template,
			}

			// Act.
			err := validateClientLogRecord("record", record)

			// Assert.
			if tc.wantField == "" {
				if err != nil {
					t.Fatalf("validateClientLogRecord = %v, want nil", err)
				}
				return
			}
			if err == nil || err.Code() != connect.CodeInvalidArgument || !strings.HasPrefix(err.Message(), tc.wantField+":") {
				t.Fatalf("validateClientLogRecord = %v, want InvalidArgument on %s", err, tc.wantField)
			}
		})
	}
}

func TestValidateOwnRepairAction(t *testing.T) {
	other := &workspacev1.WorkspaceRef{Id: "ws-other", Dir: "/tmp/other"}
	tests := []struct {
		name      string
		requester *agentreplv1.WorkspaceRequester
		ws        *workspacev1.WorkspaceRef
		reason    string
		wantField string
	}{
		{name: "the merge's own agent with a reason is valid", requester: workspaceRequester(ref()), ws: ref(), reason: "why"},
		{name: "no workspace is invalid", requester: workspaceRequester(ref()), reason: "why", wantField: "arm.workspace"},
		{name: "a blank reason is invalid", requester: workspaceRequester(ref()), ws: ref(), reason: "  ", wantField: "arm.reason"},
		{name: "another workspace's agent is invalid", requester: workspaceRequester(other), ws: ref(), reason: "why", wantField: "requester"},
		{name: "the user is invalid", requester: userRequester(), ws: ref(), reason: "why", wantField: "requester"},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			// Arrange
			req := &agentreplv1.UpdateMergeQueueRequest{Requester: tt.requester}

			// Act
			err := validateOwnRepairAction(req, "arm", tt.ws, tt.reason, "no reason", "not own")

			// Assert
			if tt.wantField == "" {
				if err != nil {
					t.Fatalf("validateOwnRepairAction = %v, want valid", err)
				}
				return
			}
			if err == nil || connect.CodeOf(err) != connect.CodeInvalidArgument || !strings.Contains(err.Error(), tt.wantField) {
				t.Fatalf("validateOwnRepairAction = %v, want invalid naming %q", err, tt.wantField)
			}
		})
	}
}
