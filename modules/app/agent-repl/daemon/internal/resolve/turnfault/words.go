// Package turnfault is THE ONE PLACE a failed turn is put into words.
//
// A turn that ends abnormally is told on three surfaces: the feed's turn-end
// row (its headline, and the outcome marker the client draws), the footer's
// activity cell (its cause), and the desktop banner. The words are composed
// once, from the same facts. The footer's is a fixed plain English sentence
// (owner ruling, 2026-12-22), so it leaves out the technical detail a few of
// the feed's headlines carry (Words.Plainly).
//
// The package composes words only. Which DOMAIN a failure belongs to (vendor,
// agent-repl, none) is resolve/ladder's (ClassifyFailure, ResolveTurnFault),
// and which feed arm draws it is resolve/feed's.
package turnfault

import (
	"fmt"
	"strings"
	"time"

	conversationv1 "agentrepl/proto/conversation/v1"

	"agent-repld/internal/wsm"
)

// Words is how one failed turn is told.
type Words struct {
	// Sentence is the per-cause headline sentence: the feed row's headline
	// (before any evidence the feed adds), and the footer's cause unless Plain
	// says it instead.
	Sentence string
	// Plain is the sentence the footer's cause says instead, where Sentence
	// carries a technical detail (a socket's code, a machine's own word);
	// empty where Sentence is already plain. Read it through Plainly.
	Plain string
	// Cause is the cause's own word, verbatim: the vendor's api error class
	// ("rate_limited", or an unmodeled class by the vendor's name), or the
	// run's stop word ("max_turns", "prompt_too_long", "lost:went_silent",
	// "closed:orphaned"). It is the feed's `turn_failed` stop reason and the
	// outcome marker's error type.
	Cause string
	// Detail is the outcome marker's short detail after its label: the cause
	// read aloud ("rate limited", "process died").
	Detail string
}

// Plainly is the failure in one fixed plain English sentence: what the footer
// says for it.
func (w Words) Plainly() string {
	if w.Plain != "" {
		return w.Plain
	}
	return w.Sentence
}

// readAloud turns a cause word into a marker detail: the schema's underscores
// become spaces, the same rule every status and substatus cell follows.
func readAloud(cause string) string {
	return strings.ReplaceAll(cause, "_", " ")
}

// words builds Words whose detail is the cause read aloud.
func words(sentence, cause string) Words {
	return Words{Sentence: sentence, Cause: cause, Detail: readAloud(cause)}
}

// OfAgentFailure words a turn-ending agent failure. REFUSED reports that the
// turn's own response frame witnessed a refusal: a model error and a refusal
// arrive as the same terminal (conversationv1.AgentModelError is empty), and
// the response frame is the refusal's only witness.
func OfAgentFailure(failure *conversationv1.AgentFailure, refused bool) Words {
	switch item := failure.GetFailure().(type) {
	case *conversationv1.AgentFailure_ApiRequestFailed:
		return OfApiFailure(item.ApiRequestFailed)
	case *conversationv1.AgentFailure_QueryDied:
		return OfQueryDeath(item.QueryDied)
	case *conversationv1.AgentFailure_Lost:
		return ofLost(item.Lost)
	case *conversationv1.AgentFailure_PromptTooLong:
		return words("the prompt was too long to send — the context must be cut first", "prompt_too_long")
	case *conversationv1.AgentFailure_BlockingLimit:
		return words("an account-level block stopped the run", "blocking_limit")
	case *conversationv1.AgentFailure_RapidRefillBreaker:
		return words("the account's refill-rate breaker tripped — this is a wait, not a fault", "rapid_refill_breaker")
	case *conversationv1.AgentFailure_ImageError:
		return words("an image in the request could not be processed", "image_error")
	case *conversationv1.AgentFailure_ModelError:
		if refused {
			return words("the model refused to continue — there is no answer", "refusal")
		}
		return words("the model errored in a way the API did not classify", "model_error")
	case *conversationv1.AgentFailure_MalformedToolUseExhausted:
		return words("the model's tool calls could not be parsed and the attempts ran out", "malformed_tool_use_exhausted")
	case *conversationv1.AgentFailure_StopHookPrevented:
		return Words{Sentence: "a Stop hook ended the run", Cause: "stop_hook_prevented", Detail: "Stop hook ended the run"}
	case *conversationv1.AgentFailure_HookStopped:
		return words("a hook ended the run", "hook_stopped")
	case *conversationv1.AgentFailure_ToolDeferred:
		return words("the run ended waiting on a deferred tool call", "tool_deferred")
	case *conversationv1.AgentFailure_ToolDeferredUnavailable:
		return words("the run ended on a tool call deferred to something unavailable", "tool_deferred_unavailable")
	case *conversationv1.AgentFailure_MaxTurns:
		return words("stopped at the turn limit", "max_turns")
	case *conversationv1.AgentFailure_BudgetExhausted:
		return words("stopped at the budget", "max_budget")
	case *conversationv1.AgentFailure_StructuredOutputRetryExhausted:
		w := words("the run ended: structured_output_retry_exhausted", "structured_output_retry_exhausted")
		w.Plain = "the model never produced the structured output the run required"
		return w
	case *conversationv1.AgentFailure_TurnSetupFailed:
		return words("the run could not be set up and never reached the model", "turn_setup_failed")
	case *conversationv1.AgentFailure_ExecutionError:
		return words("the run broke while executing", "execution_error")
	case *conversationv1.AgentFailure_ContinuationPrevented:
		return words("a producer notice ended the run", "continuation_prevented")
	}
	return words("the run ended on a failure with no stated cause", "unset")
}

// OfApiFailure words a turn that ended on a failed vendor api request, by the
// vendor's own error taxonomy.
func OfApiFailure(failed *conversationv1.ApiRequestFailed) Words {
	switch kind := failed.GetKind().(type) {
	case *conversationv1.ApiRequestFailed_RateLimited:
		return words("rate limited by the vendor", "rate_limited")
	case *conversationv1.ApiRequestFailed_Overloaded:
		return words("the vendor API is overloaded", "overloaded")
	case *conversationv1.ApiRequestFailed_AuthenticationFailed:
		return words("the credential was rejected — sign in again", "authentication_failed")
	case *conversationv1.ApiRequestFailed_PermissionDenied:
		return words("the credential lacks permission for this request", "permission_denied")
	case *conversationv1.ApiRequestFailed_InvalidRequest:
		return words("the vendor refused the request as malformed", "invalid_request")
	case *conversationv1.ApiRequestFailed_RequestTooLarge:
		return words("the request exceeded the vendor's size limit", "request_too_large")
	case *conversationv1.ApiRequestFailed_NotFound:
		return words("the model or resource does not exist", "not_found")
	case *conversationv1.ApiRequestFailed_Internal:
		return words("the vendor API hit its own internal error", "internal")
	case *conversationv1.ApiRequestFailed_BillingError:
		return words("the account could not be charged — check your billing", "billing_error")
	case *conversationv1.ApiRequestFailed_OauthOrgNotAllowed:
		return words("your organization does not allow this OAuth access", "oauth_org_not_allowed")
	case *conversationv1.ApiRequestFailed_MaxOutputTokens:
		return words("the request asked for more output than the model will produce", "max_output_tokens")
	case *conversationv1.ApiRequestFailed_Unreachable:
		// THE SOCKET'S OWN CODE says how the connection failed, when one was
		// named: ECONNRESET is a dropped connection, ENOTFOUND an unresolved
		// host.
		if code := kind.Unreachable.GetCode(); code != "" {
			w := words(fmt.Sprintf("the connection to the API failed (%s)", code), "unreachable")
			w.Plain = "the connection to the API failed"
			return w
		}
		return words("the API could not be reached", "unreachable")
	case *conversationv1.ApiRequestFailed_Unmodeled:
		// THE VENDOR'S OWN CLASS NAME is the cause, verbatim: it is the only
		// handle the reader has on what happened.
		return Words{
			Sentence: "the vendor reported an error class we do not model yet",
			Plain:    "the vendor reported an error agent-repl does not know yet",
			Cause:    kind.Unmodeled.GetType(),
			Detail:   kind.Unmodeled.GetType(),
		}
	}
	return words("the vendor reported a failure with no stated class", "unset")
}

// plainQueryDeath is a query's death to a reader, whatever killed it.
const plainQueryDeath = "Claude stopped unexpectedly in the middle of the turn"

// OfQueryDeath words a vendor query that died under its turn.
func OfQueryDeath(died *conversationv1.SessionQueryDied) Words {
	switch died.GetCause().(type) {
	case *conversationv1.SessionQueryDied_UnexpectedEof:
		return Words{Sentence: "the query died — the agent binary's stream ended without closing", Plain: plainQueryDeath, Cause: "query_died", Detail: "query died"}
	case *conversationv1.SessionQueryDied_IteratorFailure:
		return Words{Sentence: "the query died — the SDK's iterator threw", Plain: plainQueryDeath, Cause: "query_died", Detail: "query died"}
	}
	return Words{Sentence: "the query died out from under the turn", Plain: plainQueryDeath, Cause: "query_died", Detail: "query died"}
}

// QueryDeathThrown is what the SDK threw when the query died of an iterator
// failure, verbatim, and "" when it died any other way or threw nothing.
func QueryDeathThrown(died *conversationv1.SessionQueryDied) string {
	if iterator, ok := died.GetCause().(*conversationv1.SessionQueryDied_IteratorFailure); ok {
		return iterator.IteratorFailure.GetCause()
	}
	return ""
}

// ofLost words a run we stopped being able to see. WE STOPPED BEING ABLE TO SEE
// IT is the whole claim; nothing here says the work failed.
func ofLost(lost *conversationv1.DetachedLost) Words {
	switch lost.GetHow().(type) {
	case *conversationv1.DetachedLost_FileVanished:
		return words("we lost sight of this work — its transcript disappeared from disk", "lost:file_vanished")
	case *conversationv1.DetachedLost_WentSilent:
		return words("we lost sight of this work — it went silent past the reader's ruling", "lost:went_silent")
	case *conversationv1.DetachedLost_SweptUp:
		return words("we lost sight of this work — a boot sweep found it open with no living producer", "lost:swept_up")
	}
	// A LOST ARM THAT NAMES NO HOW is no lost cause at all: the run ended on
	// a failure it stated no cause for.
	return words("the run ended on a failure with no stated cause", "unset")
}

// OfClose words a turn whose durable close is all there is to tell it by: no
// terminal of its own explained it. It reports false for a close that is no
// failure (a completion, an interrupt, a folded or withdrawn prompt).
func OfClose(how wsm.TurnClose) (Words, bool) {
	switch how {
	case wsm.CloseAgentDied:
		return Words{
			Sentence: "the agent process died, and the turn it was running ended with it",
			Cause:    "agent_process_died",
			Detail:   "process died",
		}, true
	case wsm.CloseOrphaned:
		return words("the turn was dropped: nothing saw it end", "closed:orphaned"), true
	case wsm.CloseFailed:
		return words("the turn failed with an error, and no account of the failure was recorded", "closed:failed"), true
	case wsm.CloseCompleted, wsm.CloseKilled, wsm.CloseFolded, wsm.CloseWithdrawn:
		return Words{}, false
	}
	return Words{}, false
}

// RetryAfter is the wait the vendor asked for before trying again, for a turn
// that ended on a rate limit or an overload that stated one: the one cause
// whose account carries a countdown. It reports false for every other failure,
// and for a rate limit or an overload that stated no wait — which is not
// "retry now", and is never drawn as one.
func RetryAfter(failure *conversationv1.AgentFailure) (time.Duration, bool) {
	api, ok := failure.GetFailure().(*conversationv1.AgentFailure_ApiRequestFailed)
	if !ok {
		return 0, false
	}
	switch kind := api.ApiRequestFailed.GetKind().(type) {
	case *conversationv1.ApiRequestFailed_RateLimited:
		if kind.RateLimited.RetryAfterMs != nil {
			return time.Duration(kind.RateLimited.GetRetryAfterMs()) * time.Millisecond, true
		}
	case *conversationv1.ApiRequestFailed_Overloaded:
		if kind.Overloaded.RetryAfterMs != nil {
			return time.Duration(kind.Overloaded.GetRetryAfterMs()) * time.Millisecond, true
		}
	}
	return 0, false
}

// RefusedResponse reports whether a response frame ended on the vendor's
// refusal. It is THE REFUSAL'S ONLY WITNESS (conversationv1.AgentModelError is
// empty, so the turn's terminal cannot say it), and every resolver that words
// a failed turn reads it the same way, so the feed's headline and the footer's
// line say "refused" for the same turn.
func RefusedResponse(response *conversationv1.AgentResponse) bool {
	failure, ok := response.GetResult().(*conversationv1.AgentResponse_Failure)
	if !ok {
		return false
	}
	_, refused := failure.Failure.GetReason().GetReason().(*conversationv1.AgentResponseFailureReason_Refused)
	return refused
}
