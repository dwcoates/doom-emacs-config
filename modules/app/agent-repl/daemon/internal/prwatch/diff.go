package prwatch

import (
	"crypto/sha256"
	"encoding/hex"
	"encoding/json"
	"fmt"
	"sort"
	"strconv"
	"strings"
	"time"

	"google.golang.org/protobuf/types/known/timestamppb"

	watcherv1 "agentrepl/proto/watcher/v1"

	"agent-repld/internal/watcherstore"
)

// told is what one subscriber was told of a pull request: the snapshot a
// subscription's row holds (watcherstore.PullRequestSubscription.Told), encoded by
// encodeTold. Maps marshal with their keys sorted, so one state encodes one
// way and the store's compare-and-set compares states, not spellings.
type told struct {
	// State is "draft", "open", "merged" or "closed".
	State string `json:"state"`
	// Comments and ReviewComments map each item's id to when it was last
	// updated; an item whose time moves was edited, and one that is gone was
	// deleted.
	Comments       map[string]string `json:"comments"`
	ReviewComments map[string]string `json:"review_comments"`
	// Reviews maps each submitted review's id to its state and a digest of
	// its body.
	Reviews map[string]string `json:"reviews"`
	// Head is the commit ChecksOutcome was read for; a new head starts its
	// checks afresh.
	Head string `json:"head"`
	// ChecksOutcome is the head's whole CI run as last read: `passed`,
	// `failed`, or empty while it is undecided (runOutcome). An outcome is
	// told when it differs from this.
	ChecksOutcome string `json:"checks_outcome,omitempty"`
	// QueueEvents maps each merge-queue timeline event in the latest read's
	// window to its kind (`added`, `removed`): an id it does not hold is an
	// event not yet told. Empty, and left out of the encoding, for a
	// subscription whose pull request's queue was never read.
	QueueEvents map[string]string `json:"queue_events,omitempty"`
	// Queue is the pull request's place in the queue as last told
	// (`ahead/total/state`); empty while it is not in the queue.
	Queue string `json:"queue,omitempty"`
	// GroupHead is the merge group commit GroupChecksOutcome was read for; a
	// new group starts its checks afresh.
	GroupHead string `json:"group_head,omitempty"`
	// GroupChecksOutcome is ChecksOutcome's meaning, for the merge group
	// commit.
	GroupChecksOutcome string `json:"group_checks_outcome,omitempty"`
	// AnchorOnRead marks a subscription taken without a read
	// (Watcher.FollowFromFirstRead): its first successful read anchors it,
	// counting everything already on the pull request as told, as Anchor's
	// read would have. Left out of every anchored snapshot's encoding.
	AnchorOnRead bool `json:"anchor_on_read,omitempty"`
}

// decodeTold reads a row's snapshot. Empty is a subscription never anchored:
// nothing was told yet.
func decodeTold(raw string) (told, bool, error) {
	t := told{Comments: map[string]string{}, ReviewComments: map[string]string{}, Reviews: map[string]string{}}
	if raw == "" {
		return t, false, nil
	}
	if err := json.Unmarshal([]byte(raw), &t); err != nil {
		return t, false, fmt.Errorf("prwatch: the told snapshot is unreadable: %w", err)
	}
	for _, m := range []*map[string]string{&t.Comments, &t.ReviewComments, &t.Reviews, &t.QueueEvents} {
		if *m == nil {
			*m = map[string]string{}
		}
	}
	return t, true, nil
}

// encodeTold writes a snapshot. A snapshot is maps of strings, so it always
// encodes; a failure is a defect.
func encodeTold(t told) string {
	b, err := json.Marshal(t)
	if err != nil {
		panic(fmt.Sprintf("prwatch: encode a told snapshot: %v", err))
	}
	return string(b)
}

// stateOf is the pull request's state, as told spells it and the store
// records it (watcherstore.PullRequestState).
func stateOf(pr remotePR) watcherstore.PullRequestState {
	switch {
	case pr.Merged:
		return watcherstore.PullRequestStateMerged
	case !pr.Open:
		return watcherstore.PullRequestStateClosed
	case pr.Draft:
		return watcherstore.PullRequestStateDraft
	}
	return watcherstore.PullRequestStateOpen
}

// anchor is the snapshot a fresh subscription starts from: everything SNAP
// holds counts as already told.
func anchor(snap snapshot) told {
	t, _, _ := decodeTold("")
	next, _ := diff(snap, t, false)
	return next
}

// diff answers the activity SNAP holds that PREV did not tell, in the order
// GitHub recorded it, and the snapshot after it. ANCHORED is false for a
// subscription that never had a successful read, whose every item is told
// once and whose state is taken as it stands.
func diff(snap snapshot, prev told, anchored bool) (told, []*watcherv1.PullRequestActivity) {
	next, _, _ := decodeTold("")
	var items []timedActivity

	for _, c := range snap.Comments {
		id := strconv.FormatUint(c.ID, 10)
		stamp := c.Updated.Format(time.RFC3339Nano)
		next.Comments[id] = stamp
		switch was, known := prev.Comments[id]; {
		case !known:
			items = append(items, timedActivity{c.Created, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Comment{Comment: commentOf(c)}}})
		case was != stamp:
			items = append(items, timedActivity{c.Updated, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Edited{Edited: &watcherv1.PullRequestActivityEdited{
				Item: &watcherv1.PullRequestActivityEdited_Comment{Comment: commentOf(c)}, EditedAt: timestamppb.New(c.Updated)}}}})
		}
	}
	for _, c := range snap.ReviewComments {
		id := strconv.FormatUint(c.ID, 10)
		stamp := c.Updated.Format(time.RFC3339Nano)
		next.ReviewComments[id] = stamp
		switch was, known := prev.ReviewComments[id]; {
		case !known:
			items = append(items, timedActivity{c.Created, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_ReviewComment{ReviewComment: reviewCommentOf(c)}}})
		case was != stamp:
			items = append(items, timedActivity{c.Updated, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Edited{Edited: &watcherv1.PullRequestActivityEdited{
				Item: &watcherv1.PullRequestActivityEdited_ReviewComment{ReviewComment: reviewCommentOf(c)}, EditedAt: timestamppb.New(c.Updated)}}}})
		}
	}
	for _, r := range snap.Reviews {
		if r.State == "PENDING" {
			continue
		}
		id := strconv.FormatUint(r.ID, 10)
		value := r.State + ":" + digest(r.Body)
		next.Reviews[id] = value
		was, known := prev.Reviews[id]
		switch {
		case !known:
			items = append(items, timedActivity{r.Submitted, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Review{Review: reviewOf(r)}}})
		case was == value:
		case stateOfReview(was) != r.State:
			// The verdict moved (a dismissal): told as the review now stands.
			items = append(items, timedActivity{r.Submitted, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Review{Review: reviewOf(r)}}})
		default:
			items = append(items, timedActivity{r.Submitted, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Edited{Edited: &watcherv1.PullRequestActivityEdited{
				Item: &watcherv1.PullRequestActivityEdited_Review{Review: reviewOf(r)}, EditedAt: timestamppb.New(r.Submitted)}}}})
		}
	}

	// Deletions are learned by absence, so they have no time; they follow
	// the timed items.
	var deleted []*watcherv1.PullRequestActivity
	for _, id := range sortedIDs(prev.Comments) {
		if _, still := next.Comments[id]; !still {
			n, _ := strconv.ParseUint(id, 10, 64)
			deleted = append(deleted, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Deleted{Deleted: &watcherv1.PullRequestActivityDeleted{
				Item: &watcherv1.PullRequestActivityDeleted_Comment{Comment: &watcherv1.PullRequestActivityDeletedComment{CommentId: n}}}}})
		}
	}
	for _, id := range sortedIDs(prev.ReviewComments) {
		if _, still := next.ReviewComments[id]; !still {
			n, _ := strconv.ParseUint(id, 10, 64)
			deleted = append(deleted, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_Deleted{Deleted: &watcherv1.PullRequestActivityDeleted{
				Item: &watcherv1.PullRequestActivityDeleted_ReviewComment{ReviewComment: &watcherv1.PullRequestActivityDeletedReviewComment{CommentId: n}}}}})
		}
	}

	next.State = string(stateOf(snap.PR))
	var stateChanged []*watcherv1.PullRequestActivity
	if next.State != prev.State && (anchored || next.State == "merged" || next.State == "closed") {
		change := &watcherv1.PullRequestActivityStateChanged{State: stateProto(snap.PR)}
		if snap.PR.Merged && snap.PR.MergedBy != "" {
			change.Actor = &watcherv1.PullRequestActivityAuthor{Login: snap.PR.MergedBy}
		}
		stateChanged = append(stateChanged, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_StateChanged{StateChanged: change}})
	}

	var checks []*watcherv1.PullRequestActivity
	next.Head, next.ChecksOutcome = prev.Head, prev.ChecksOutcome
	if snap.ChecksRead {
		var concluded *watcherv1.PullRequestActivityChecksConcluded
		next.Head, next.ChecksOutcome, concluded = diffOutcome(prev.Head, prev.ChecksOutcome, snap.PR.Head, snap.Checks, snap.Gates)
		if concluded != nil {
			checks = append(checks, &watcherv1.PullRequestActivity{Activity: &watcherv1.PullRequestActivity_ChecksConcluded{ChecksConcluded: concluded}})
		}
	}

	var queued []*watcherv1.PullRequestActivity
	next.QueueEvents, next.Queue, next.GroupHead, next.GroupChecksOutcome = prev.QueueEvents, prev.Queue, prev.GroupHead, prev.GroupChecksOutcome
	if q := snap.Queue; q != nil {
		var timed []timedActivity
		next.QueueEvents, next.Queue, next.GroupHead, next.GroupChecksOutcome, timed, queued = diffQueue(*q, snap.PR.Merged, prev)
		items = append(items, timed...)
	}

	sort.SliceStable(items, func(i, j int) bool { return items[i].at.Before(items[j].at) })
	out := make([]*watcherv1.PullRequestActivity, 0, len(items)+len(deleted)+len(checks)+len(queued)+len(stateChanged))
	for _, item := range items {
		out = append(out, item.activity)
	}
	out = append(append(append(append(out, deleted...), checks...), queued...), stateChanged...)
	return next, out
}

// timedActivity is an item and when GitHub recorded it.
type timedActivity struct {
	at       time.Time
	activity *watcherv1.PullRequestActivity
}

// eventsOf is the events any one of which a subscription asks for to be
// told A: a merge is told to STATE and to MERGED alike.
func eventsOf(a *watcherv1.PullRequestActivity) watcherstore.PullRequestEvents {
	e := eventOf(a)
	if e == watcherstore.PullRequestEventState && a.GetStateChanged().GetState().GetMerged() != nil {
		return watcherstore.NewPullRequestEvents(e, watcherstore.PullRequestEventMerged)
	}
	return watcherstore.NewPullRequestEvents(e)
}

// eventOf is the activity kind a subscription asks for to be told A.
func eventOf(a *watcherv1.PullRequestActivity) watcherstore.PullRequestEvent {
	switch arm := a.GetActivity().(type) {
	case *watcherv1.PullRequestActivity_Comment:
		return watcherstore.PullRequestEventComment
	case *watcherv1.PullRequestActivity_Review:
		return watcherstore.PullRequestEventReview
	case *watcherv1.PullRequestActivity_ReviewComment:
		return watcherstore.PullRequestEventReviewComment
	case *watcherv1.PullRequestActivity_Edited:
		switch arm.Edited.GetItem().(type) {
		case *watcherv1.PullRequestActivityEdited_Comment:
			return watcherstore.PullRequestEventComment
		case *watcherv1.PullRequestActivityEdited_Review:
			return watcherstore.PullRequestEventReview
		case *watcherv1.PullRequestActivityEdited_ReviewComment:
			return watcherstore.PullRequestEventReviewComment
		}
	case *watcherv1.PullRequestActivity_Deleted:
		switch arm.Deleted.GetItem().(type) {
		case *watcherv1.PullRequestActivityDeleted_Comment:
			return watcherstore.PullRequestEventComment
		case *watcherv1.PullRequestActivityDeleted_ReviewComment:
			return watcherstore.PullRequestEventReviewComment
		}
	case *watcherv1.PullRequestActivity_StateChanged:
		return watcherstore.PullRequestEventState
	case *watcherv1.PullRequestActivity_ChecksConcluded:
		return watcherstore.PullRequestEventChecks
	case *watcherv1.PullRequestActivity_MergeQueueEntered,
		*watcherv1.PullRequestActivity_MergeQueueMoved,
		*watcherv1.PullRequestActivity_MergeQueueEntryStateChanged,
		*watcherv1.PullRequestActivity_MergeQueueRemoved,
		*watcherv1.PullRequestActivity_MergeGroupChecksConcluded:
		return watcherstore.PullRequestEventMergeQueue
	}
	panic(fmt.Sprintf("prwatch: activity %T has no event", a.GetActivity()))
}

func commentOf(c remoteComment) *watcherv1.PullRequestActivityComment {
	return &watcherv1.PullRequestActivityComment{CommentId: c.ID, Author: authorProto(c.Author), Text: &watcherv1.PullRequestActivityText{Markdown: c.Body},
		Url: c.URL, PostedAt: timestamppb.New(c.Created)}
}

func reviewCommentOf(c remoteReviewComment) *watcherv1.PullRequestActivityReviewComment {
	out := &watcherv1.PullRequestActivityReviewComment{CommentId: c.ID, Author: authorProto(c.Author), Text: &watcherv1.PullRequestActivityText{Markdown: c.Body},
		Location: &watcherv1.PullRequestActivityReviewCommentLocation{Path: c.Path, Line: c.Line}, InReplyToCommentId: c.InReplyTo, ReviewId: c.ReviewID,
		Url: c.URL, PostedAt: timestamppb.New(c.Created)}
	return out
}

func reviewOf(r remoteReview) *watcherv1.PullRequestActivityReview {
	out := &watcherv1.PullRequestActivityReview{ReviewId: r.ID, Author: authorProto(r.Author), Verdict: verdictProto(r.State), Url: r.URL, SubmittedAt: timestamppb.New(r.Submitted)}
	if r.Body != "" {
		out.Text = &watcherv1.PullRequestActivityText{Markdown: r.Body}
	}
	return out
}

func authorProto(a author) *watcherv1.PullRequestActivityAuthor {
	return &watcherv1.PullRequestActivityAuthor{Login: a.Login, Association: associationProto(a.Association)}
}

func associationProto(s string) watcherv1.PullRequestAuthorAssociation {
	switch s {
	case "OWNER":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_OWNER
	case "MEMBER":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_MEMBER
	case "COLLABORATOR":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_COLLABORATOR
	case "CONTRIBUTOR":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_CONTRIBUTOR
	case "FIRST_TIME_CONTRIBUTOR", "FIRST_TIMER":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_FIRST_TIME_CONTRIBUTOR
	case "NONE":
		return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_NONE
	}
	return watcherv1.PullRequestAuthorAssociation_PULL_REQUEST_AUTHOR_ASSOCIATION_UNSPECIFIED
}

// verdictProto is a review state as its verdict; a state this schema does
// not name leaves the oneof unassigned.
func verdictProto(state string) *watcherv1.PullRequestReviewVerdict {
	v := &watcherv1.PullRequestReviewVerdict{}
	switch state {
	case "APPROVED":
		v.Verdict = &watcherv1.PullRequestReviewVerdict_Approved{Approved: &watcherv1.PullRequestReviewVerdictApproved{}}
	case "CHANGES_REQUESTED":
		v.Verdict = &watcherv1.PullRequestReviewVerdict_ChangesRequested{ChangesRequested: &watcherv1.PullRequestReviewVerdictChangesRequested{}}
	case "COMMENTED":
		v.Verdict = &watcherv1.PullRequestReviewVerdict_Commented{Commented: &watcherv1.PullRequestReviewVerdictCommented{}}
	case "DISMISSED":
		v.Verdict = &watcherv1.PullRequestReviewVerdict_Dismissed{Dismissed: &watcherv1.PullRequestReviewVerdictDismissed{}}
	}
	return v
}

// conclusionProto is a check run's conclusion; one this schema does not name
// (`stale`) leaves the oneof unassigned.
func conclusionProto(conclusion string) *watcherv1.PullRequestCheckConclusion {
	c := &watcherv1.PullRequestCheckConclusion{}
	switch conclusion {
	case "success":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_Success{Success: &watcherv1.PullRequestCheckConclusionSuccess{}}
	case "failure":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_Failure{Failure: &watcherv1.PullRequestCheckConclusionFailure{}}
	case "cancelled":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_Cancelled{Cancelled: &watcherv1.PullRequestCheckConclusionCancelled{}}
	case "timed_out":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_TimedOut{TimedOut: &watcherv1.PullRequestCheckConclusionTimedOut{}}
	case "skipped":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_Skipped{Skipped: &watcherv1.PullRequestCheckConclusionSkipped{}}
	case "neutral":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_Neutral{Neutral: &watcherv1.PullRequestCheckConclusionNeutral{}}
	case "action_required":
		c.Conclusion = &watcherv1.PullRequestCheckConclusion_ActionRequired{ActionRequired: &watcherv1.PullRequestCheckConclusionActionRequired{}}
	}
	return c
}

// stateProto is the pull request's state.
func stateProto(pr remotePR) *watcherv1.PullRequestState {
	switch stateOf(pr) {
	case watcherstore.PullRequestStateMerged:
		return &watcherv1.PullRequestState{State: &watcherv1.PullRequestState_Merged{Merged: &watcherv1.PullRequestStateMerged{MergeCommitSha: pr.MergeSHA}}}
	case watcherstore.PullRequestStateClosed:
		return &watcherv1.PullRequestState{State: &watcherv1.PullRequestState_Closed{Closed: &watcherv1.PullRequestStateClosed{}}}
	case watcherstore.PullRequestStateDraft:
		return &watcherv1.PullRequestState{State: &watcherv1.PullRequestState_Draft{Draft: &watcherv1.PullRequestStateDraft{}}}
	}
	return &watcherv1.PullRequestState{State: &watcherv1.PullRequestState_Open{Open: &watcherv1.PullRequestStateOpen{}}}
}

// statusProto is the pull request as SNAP found it, its place in the merge
// queue included when the read looked at the queue and found it there.
func statusProto(snap snapshot) *watcherv1.PullRequestStatus {
	pr := snap.PR
	out := &watcherv1.PullRequestStatus{Title: pr.Title, Url: pr.URL, State: stateProto(pr), HeadSha: pr.Head}
	if q := snap.Queue; q != nil && q.Entry != nil && q.Position != nil {
		out.MergeQueue = &watcherv1.PullRequestStatusMergeQueue{Position: positionProto(*q.Position), State: entryStateProto(q.Entry.State)}
	}
	return out
}

// endOf is how the pull request ended; nil while it is open.
func endOf(pr remotePR) *watcherstore.PullRequestEnd {
	switch {
	case pr.Merged:
		return &watcherstore.PullRequestEnd{Merged: true, MergeSHA: pr.MergeSHA}
	case !pr.Open:
		return &watcherstore.PullRequestEnd{}
	}
	return nil
}

// stateOfReview is the review state a told review value carries.
func stateOfReview(value string) string {
	state, _, _ := strings.Cut(value, ":")
	return state
}

// digest is a short fingerprint of a body, so a snapshot carries no text.
func digest(body string) string {
	sum := sha256.Sum256([]byte(body))
	return hex.EncodeToString(sum[:8])
}

func sortedIDs(m map[string]string) []string {
	ids := make([]string, 0, len(m))
	for id := range m {
		ids = append(ids, id)
	}
	sort.Slice(ids, func(i, j int) bool {
		a, _ := strconv.ParseUint(ids[i], 10, 64)
		b, _ := strconv.ParseUint(ids[j], 10, 64)
		return a < b
	})
	return ids
}

func sortedNames(m map[string]remoteCheck) []string {
	names := make([]string, 0, len(m))
	for name := range m {
		names = append(names, name)
	}
	sort.Strings(names)
	return names
}
