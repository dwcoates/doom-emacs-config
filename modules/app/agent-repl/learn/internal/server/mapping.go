package server

import (
	learnv1 "agentrepl/proto/learn/v1"
	"agentrepl/learn/internal/graph"
)

// THE ONE MAPPING between learn.v1 (the protocol) and package graph (the
// persistence model). mapping_test.go fails when a field is added on one side
// and not mapped.

// ParentFromProto translates a request's parent, answering the offending
// field's name when it is malformed: an unset parent or origin, an empty node
// id, a zero revision, or an empty quote.
func ParentFromProto(p *learnv1.NodeParent) (graph.Parent, string, bool) {
	switch origin := p.GetOrigin().(type) {
	case *learnv1.NodeParent_ThreadStart:
		return graph.Parent{}, "", true
	case *learnv1.NodeParent_Node:
		of := origin.Node
		if blank(of.GetNode().GetId()) {
			return graph.Parent{}, "parent.node.node", false
		}
		if of.GetRevision().GetNumber() == 0 {
			return graph.Parent{}, "parent.node.revision", false
		}
		asked := &graph.AskedOf{Node: graph.NodeID(of.GetNode().GetId()), Revision: of.GetRevision().GetNumber()}
		if of.Quote != nil {
			if blank(of.GetQuote().GetText()) {
				return graph.Parent{}, "parent.node.quote.text", false
			}
			asked.Quote = &graph.Quote{Text: of.GetQuote().GetText()}
			if of.GetQuote().QuestionContext != nil {
				context := of.GetQuote().GetQuestionContext().GetText()
				asked.Quote.Context = &context
			}
		}
		return graph.Parent{Of: asked}, "", true
	default:
		return graph.Parent{}, "parent", false
	}
}

// ParentToProto translates a stored parent.
func ParentToProto(p graph.Parent) *learnv1.NodeParent {
	if p.Of == nil {
		return &learnv1.NodeParent{Origin: &learnv1.NodeParent_ThreadStart{ThreadStart: &learnv1.NodeParentThreadStart{}}}
	}
	node := &learnv1.NodeParentNode{
		Node:     &learnv1.NodeId{Id: string(p.Of.Node)},
		Revision: &learnv1.RevisionNumber{Number: p.Of.Revision},
	}
	if p.Of.Quote != nil {
		node.Quote = &learnv1.NodeQuote{Text: p.Of.Quote.Text}
		if p.Of.Quote.Context != nil {
			node.Quote.QuestionContext = &learnv1.NodeQuoteContext{Text: *p.Of.Quote.Context}
		}
	}
	return &learnv1.NodeParent{Origin: &learnv1.NodeParent_Node{Node: node}}
}

// NodeToProto translates a stored node.
func NodeToProto(n graph.Node) *learnv1.Node {
	return &learnv1.Node{
		Id:       &learnv1.NodeId{Id: string(n.ID)},
		Thread:   &learnv1.ThreadId{Id: string(n.Thread)},
		Parent:   ParentToProto(n.Parent),
		Question: &learnv1.NodeQuestion{Text: n.Question, Abbreviation: n.Abbreviation},
		Answer: &learnv1.NodeRevision{
			Number:      &learnv1.RevisionNumber{Number: n.Answer.Number},
			Markdown:    n.Answer.Markdown,
			WrittenAtMs: n.Answer.WrittenAt.UnixMilli(),
		},
		CreatedAtMs: n.CreatedAt.UnixMilli(),
		Sightings:   &learnv1.NodeSightings{Count: n.Sightings},
		Turn:        &learnv1.ExchangeTurn{TurnId: n.Turn},
	}
}

// MatchToProto renders a search match.
func MatchToProto(m graph.Match) *learnv1.SearchThreadsMatch {
	snippet := &learnv1.Snippet{}
	for _, part := range m.Snippet {
		if part.Hit {
			snippet.Parts = append(snippet.Parts, &learnv1.SnippetPart{Part: &learnv1.SnippetPart_Hit{Hit: part.Text}})
		} else {
			snippet.Parts = append(snippet.Parts, &learnv1.SnippetPart{Part: &learnv1.SnippetPart_Plain{Plain: part.Text}})
		}
	}
	return &learnv1.SearchThreadsMatch{
		Thread:  &learnv1.ThreadId{Id: string(m.Thread)},
		Node:    &learnv1.NodeId{Id: string(m.Node)},
		Snippet: snippet,
	}
}
