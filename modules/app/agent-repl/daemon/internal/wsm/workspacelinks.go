package wsm

import (
	"context"
	"database/sql"
	"errors"
	"fmt"

	"agent-repld/internal/dlog"
	"agent-repld/internal/gnsurl"
	"agent-repld/internal/slacklink"
	"agent-repld/internal/sqlrows"
)

// workspaceLinksDDL is the layout-85 addition: every link an agent stored for
// a workspace's task (agentrepl.v1.ChangeWorkspaceLinks), each with its label,
// and whether the topbar summary's menu shows it. set_seq orders a
// workspace's links by when each was last set, so "most recently set first"
// is an ORDER BY rather than a timestamp tie broken by luck. A close leaves
// the links standing: a reopened workspace has the same task. IT IS ADDITIVE:
// a new table the previous build never names.
const workspaceLinksDDL = `
CREATE TABLE workspace_links (
  workspace_id TEXT NOT NULL REFERENCES workspaces(id) ON DELETE CASCADE,
  url          TEXT NOT NULL,
  label        TEXT NOT NULL,
  set_seq      INTEGER NOT NULL,
  shown        INTEGER NOT NULL,
  PRIMARY KEY (workspace_id, url)
);
`

// linkOwnershipDDL is the layout-92 addition: whether the workspace's work
// made what each link points at (agentrepl.v1.WorkspaceLinkOwnership). IT IS
// ADDITIVE: the previous build's INSERT names no such column, so a link it
// stores takes 0, a reference, which is what every link set before links
// carried ownership reads as.
const linkOwnershipDDL = `
ALTER TABLE workspace_links ADD COLUMN owned INTEGER NOT NULL DEFAULT 0;
`

// ShownLinkLimit is how many of a workspace's links the topbar summary's menu
// shows at most.
const ShownLinkLimit = 5

// WorkspaceLink is one stored link.
type WorkspaceLink struct {
	// URL is the link, verbatim as it was set; the key a relabel, a removal
	// or a show names it by.
	URL string
	// Label is what the menu draws for it.
	Label string
	// Shown is true while the menu shows the link.
	Shown bool
	// Owned is true when the workspace's work made what the link points at,
	// false when it only references it (agentrepl.v1.WorkspaceLinkOwnership).
	Owned bool
	// PullRequest is the GitHub pull request the url names; nil for any
	// other url.
	PullRequest *PullRequestKey
	// Follow is the workspace's follow of PullRequest in the Watcher, ended
	// or not, read through the attach (watcherservice.go); nil when it holds
	// none.
	Follow *LinkFollow
	// State is how PullRequest stands, as the watcher last read it
	// (pullrequeststates.go); empty for any other url, and for a pull request
	// not yet read.
	State PullRequestState
	// Title is the title GitHub gives PullRequest, as the watcher last read
	// it; empty for any other url, and for a pull request not yet read.
	Title string
	// Announces is the url of the stored link this owned link announces
	// (agentrepl.v1.WorkspaceLinkOwned.announces), empty when it announces
	// nothing.
	Announces string
	// SlackSubscribed is true when the url names a Slack thread the
	// workspace subscribes to (slackthreads.go): the subscription was taken
	// by the link itself or by any other link to the same thread.
	SlackSubscribed bool
}

// Subscribed reports whether the workspace is told about the link's updates
// through agent-repl: a pull request it follows and has not stopped
// following, or a Slack thread it subscribes to. The ONE rule the summary's
// menu draws its "subscribed" badge by (frontend.v1.TopbarTitleLinkMenuItem.subscribed).
func (l WorkspaceLink) Subscribed() bool {
	return (l.Follow != nil && l.Follow.Ended == nil) || l.SlackSubscribed
}

// LinkSet is one store or relabel of a link (SetWorkspaceLink).
type LinkSet struct {
	URL   string
	Label string
	// Owned is the link's ownership.
	Owned bool
	// Announces is the url of the link this owned link announces, which
	// must be a link the workspace already holds (an
	// *UnknownAnnouncedLinkError otherwise); empty for none.
	Announces string
	// PullRequest is the GitHub pull request the url names; nil for any
	// other url. An owned one makes the workspace its owner, which the
	// Watcher follows for every event (watcherservice.go).
	PullRequest *PullRequestKey
}

// UnknownLinkError is a removal or a show naming a url the workspace does not
// hold. It is the store answering what was asked, never a failure.
type UnknownLinkError struct {
	// URL is the url as the caller named it.
	URL string
}

func (e *UnknownLinkError) Error() string {
	return fmt.Sprintf("wsm: the workspace holds no link %q", e.URL)
}

// SubpageOfOwnedLinkError is an owned set naming a GNS subpage of a GNS page
// the workspace already owns as a link (gnsurl.Page.Contains): the owned page
// stands for its subpages, so nothing is stored. It is the store answering
// what was asked, never a failure.
type SubpageOfOwnedLinkError struct {
	// URL is the url as the caller named it.
	URL string
	// OwnedPageURL is the stored owned link whose page contains it.
	OwnedPageURL string
}

func (e *SubpageOfOwnedLinkError) Error() string {
	return fmt.Sprintf("wsm: %q is a GNS subpage of the owned link %q", e.URL, e.OwnedPageURL)
}

// OwnedLinkUnshownError is a show that would leave an owned link unshown
// while it shows a reference, when the owned links alone fit the menu. It is
// the store answering what was asked, never a failure.
type OwnedLinkUnshownError struct {
	// OwnedURL is the owned link the show leaves out.
	OwnedURL string
	// ReferenceURL is a reference the show names in its place.
	ReferenceURL string
}

func (e *OwnedLinkUnshownError) Error() string {
	return fmt.Sprintf("wsm: a show leaves the owned link %q unshown while it shows the reference %q", e.OwnedURL, e.ReferenceURL)
}

// DuplicateLabelError is a write giving a link the label another link of the
// workspace carries, compared without regard to case. Every row of the menu
// must say which link it is, so nothing is written. It is the store answering
// what was asked, never a failure.
type DuplicateLabelError struct {
	// URL is the link the write labeled.
	URL string
	// Label is the label it was given.
	Label string
	// OtherURL is the link already carrying that label.
	OtherURL string
}

func (e *DuplicateLabelError) Error() string {
	return fmt.Sprintf("wsm: the label %q of %q is already the label of %q", e.Label, e.URL, e.OtherURL)
}

// isLinkRefusal reports whether ERR is a links write refusing what was asked
// (the verb turns each into the rpc's arm), never the store failing.
func isLinkRefusal(err error) bool {
	var unknown *UnknownLinkError
	var unannounced *UnknownAnnouncedLinkError
	var ownedElsewhere *PullRequestOwnedElsewhereError
	var subpage *SubpageOfOwnedLinkError
	var ownedUnshown *OwnedLinkUnshownError
	var duplicate *DuplicateLabelError
	return errors.As(err, &unknown) || errors.As(err, &unannounced) || errors.As(err, &ownedElsewhere) ||
		errors.As(err, &subpage) || errors.As(err, &ownedUnshown) || errors.As(err, &duplicate)
}

// errTooManyShown is a show naming more links than ShownLinkLimit. The verb
// refuses that before it reaches the store, so here it is a caller's defect.
var errTooManyShown = errors.New("wsm: a show names at most ShownLinkLimit links")

// WorkspaceLinks answers every link workspace ID holds, most recently set
// first.
func (s *store) WorkspaceLinks(ctx context.Context, id WorkspaceID) ([]WorkspaceLink, error) {
	var out []WorkspaceLink
	err := s.read(ctx, "daemon.wsm.workspace_links", dlog.Context{"workspace": string(id)}, func(ctx context.Context) error {
		var err error
		out, err = linksOf(ctx, s.q(ctx), id)
		return err
	})
	return out, err
}

// SetWorkspaceLink stores SET's url under its label and ownership, or
// relabels it when ID already holds it, making it the most recently set
// either way. A label another link of ID carries is a *DuplicateLabelError,
// and nothing changes. An owned GNS page that is a subpage of another GNS page ID
// owns is a *SubpageOfOwnedLinkError, and nothing changes. OWNED LINKS COME
// FIRST in the menu: a new link is shown while fewer than ShownLinkLimit
// are, and once the menu is full an owned set the menu leaves out (a new
// link, or a relabel of an unshown one) is shown in place of the oldest
// shown reference, if any is shown. A shown link, and a reference relabeled,
// keep their placement. In the same transaction an owned pull
// request makes ID its owner, refusing one another open workspace owns, a
// link no longer owned ends the ownership, and every workspace following ID
// is given a reference link to an owned pull request (followedpullrequests.go);
// the Watcher derives the follows from these records. It answers every link
// ID now holds, read in the same transaction.
func (s *store) SetWorkspaceLink(ctx context.Context, id WorkspaceID, set LinkSet) ([]WorkspaceLink, error) {
	const op = "daemon.wsm.set_workspace_link"
	url, label := set.URL, set.Label
	fields := dlog.Context{"workspace": string(id), "url": url, "label": label, "owned": set.Owned, "announces": set.Announces}
	if set.Announces != "" && (!set.Owned || set.Announces == url) {
		err := fmt.Errorf("wsm: link of %s: only an owned link announces, and never itself", id)
		s.log.Error(op, "refused a link its caller should never have made: it announces while unowned, or announces itself", withError(fields, err))
		return nil, err
	}
	if url == "" || label == "" {
		err := fmt.Errorf("wsm: link of %s: a link names its url and its label", id)
		s.log.Error(op, "refused a link its caller should never have made: it names no url or no label", withError(fields, err))
		return nil, err
	}
	var (
		out         []WorkspaceLink
		followedPRs []FollowedPullRequest
	)
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		if set.Owned {
			if err := refuseSubpageOfOwnedInTx(ctx, tx, id, url); err != nil {
				return err
			}
		}
		var next int64
		if err := tx.QueryRowContext(ctx,
			`SELECT COALESCE(MAX(set_seq), 0) + 1 FROM workspace_links WHERE workspace_id = ?`, id).Scan(&next); err != nil {
			return err
		}
		shown, err := placeLinkInTx(ctx, tx, id, set)
		if err != nil {
			return err
		}
		var announces any
		if set.Announces != "" {
			var held int
			if err := tx.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspace_links WHERE workspace_id = ? AND url = ?`, id, set.Announces).Scan(&held); err != nil {
				return err
			}
			if held == 0 {
				return &UnknownAnnouncedLinkError{URL: set.Announces}
			}
			announces = set.Announces
		}
		var owner, repo, number any
		if pr := set.PullRequest; pr != nil {
			owner, repo, number = pr.Owner, pr.Repo, pr.Number
		}
		if _, err := tx.ExecContext(ctx,
			`INSERT INTO workspace_links (workspace_id, url, label, set_seq, shown, owned, pr_owner, pr_repo, pr_number, announces) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
			 ON CONFLICT(workspace_id, url) DO UPDATE SET label = excluded.label, set_seq = excluded.set_seq, shown = excluded.shown, owned = excluded.owned, announces = excluded.announces`,
			id, url, label, next, shown, set.Owned, owner, repo, number, announces); err != nil {
			return err
		}
		if err := refuseDuplicateLabelsInTx(ctx, tx, id, []string{url}); err != nil {
			return err
		}
		if err := s.followLinkInTx(ctx, tx, id, set); err != nil {
			return err
		}
		if set.Owned && set.PullRequest != nil {
			if followedPRs, err = followOwnedPullRequestByFollowersInTx(ctx, tx, id, *set.PullRequest); err != nil {
				return err
			}
		}
		out, err = linksOf(ctx, tx, id)
		return err
	})
	if err == nil {
		s.logFollowedPullRequests(op, followedPRs)
	}
	return out, err
}

// LinkLabel is one link's new label (RelabelWorkspaceLinks).
type LinkLabel struct {
	// URL is the stored link, exactly as it was set.
	URL string
	// Label is what the menu draws for it from now on.
	Label string
}

// LinkAdd is one reference link the daemon stores from a response, under the
// label the link titling call gave it (TitleWorkspaceLinks).
type LinkAdd struct {
	URL   string
	Label string
	// PullRequest is the GitHub pull request the url names; nil for any
	// other url.
	PullRequest *PullRequestKey
}

// LinkRetitle is one held link the link titling call relabeled, applied only
// while the link still carries the label the call read (TitleWorkspaceLinks).
type LinkRetitle struct {
	URL   string
	Label string
	// From is the label the call read the link under.
	From string
}

// Titled is what TitleWorkspaceLinks wrote.
type Titled struct {
	// Added is the urls stored, in the order asked.
	Added []string
	// Retitled is the urls relabeled, in the order asked.
	Retitled []string
	// Kept is the urls asked to be retitled that were left as they were:
	// removed, or relabeled by someone else, since the call read them.
	Kept []string
}

// RelabelWorkspaceLinks gives each of LABELS' links its new label, all in one
// transaction, keeping every link's ownership, placement and recency, and
// answers every link ID then holds. A url ID does not hold is an
// *UnknownLinkError, and a new label another link of ID also carries is a
// *DuplicateLabelError; either way nothing changes.
func (s *store) RelabelWorkspaceLinks(ctx context.Context, id WorkspaceID, labels []LinkLabel) ([]WorkspaceLink, error) {
	const op = "daemon.wsm.relabel_workspace_links"
	fields := dlog.Context{"workspace": string(id), "labels": labels}
	urls := make([]string, len(labels))
	for i, l := range labels {
		urls[i] = l.URL
	}
	if len(labels) == 0 || hasRepeat(urls) || hasBlankLabel(labels) {
		err := fmt.Errorf("wsm: relabel of %s naming %d links: a relabel names at least one link, each once, each with its label", id, len(labels))
		s.log.Error(op, "refused a relabel its caller should never have made", withError(fields, err))
		return nil, err
	}
	var out []WorkspaceLink
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		for _, l := range labels {
			touched, err := relabelInTx(ctx, tx, id, l.URL, l.Label, "")
			if err != nil {
				return err
			}
			if !touched {
				return &UnknownLinkError{URL: l.URL}
			}
		}
		if err := refuseDuplicateLabelsInTx(ctx, tx, id, urls); err != nil {
			return err
		}
		var err error
		out, err = linksOf(ctx, tx, id)
		return err
	})
	return out, err
}

// TitleWorkspaceLinks writes one link titling call's answer in one
// transaction: each of ADDS is stored as a reference link on ID unless ID
// already holds it, whatever its label or ownership, placed as any new
// reference is (placeLinkInTx), and each of RETITLES is relabeled only while
// the link still carries the label the call read (LinkRetitle.From), so a
// label the agent set while the call ran is never overwritten. A label it
// writes that another link of ID also carries is a *DuplicateLabelError, and
// nothing is written.
func (s *store) TitleWorkspaceLinks(ctx context.Context, id WorkspaceID, adds []LinkAdd, retitles []LinkRetitle) (Titled, error) {
	const op = "daemon.wsm.title_workspace_links"
	fields := dlog.Context{"workspace": string(id), "adds": adds, "retitles": retitles}
	for _, a := range adds {
		if a.URL == "" || a.Label == "" {
			err := fmt.Errorf("wsm: link of %s: a link names its url and its label", id)
			s.log.Error(op, "refused a link its caller should never have made: it names no url or no label", withError(fields, err))
			return Titled{}, err
		}
	}
	for _, r := range retitles {
		if r.URL == "" || r.Label == "" || r.From == "" {
			err := fmt.Errorf("wsm: retitle of %s: a retitle names its url, its label and the label it replaces", id)
			s.log.Error(op, "refused a retitle its caller should never have made", withError(fields, err))
			return Titled{}, err
		}
	}
	var out Titled
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		out = Titled{}
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		for _, a := range adds {
			added, err := addReferenceLinkIfAbsentInTx(ctx, tx, id, a.URL, a.Label, a.PullRequest)
			if err != nil {
				return err
			}
			if added {
				out.Added = append(out.Added, a.URL)
			}
		}
		for _, r := range retitles {
			touched, err := relabelInTx(ctx, tx, id, r.URL, r.Label, r.From)
			if err != nil {
				return err
			}
			if touched {
				out.Retitled = append(out.Retitled, r.URL)
			} else {
				out.Kept = append(out.Kept, r.URL)
			}
		}
		return refuseDuplicateLabelsInTx(ctx, tx, id, append(append([]string(nil), out.Added...), out.Retitled...))
	})
	if err != nil {
		return Titled{}, err
	}
	return out, nil
}

// relabelInTx gives ID's link URL the label LABEL, only while it carries FROM
// when FROM is not empty, and answers whether it changed a row: false is a
// url ID does not hold, or one whose label is no longer FROM. The one label
// write RelabelWorkspaceLinks and TitleWorkspaceLinks share.
func relabelInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, url, label, from string) (bool, error) {
	query, args := `UPDATE workspace_links SET label = ? WHERE workspace_id = ? AND url = ?`, []any{label, id, url}
	if from != "" {
		query, args = query+` AND label = ?`, append(args, from)
	}
	res, err := tx.ExecContext(ctx, query, args...)
	if err != nil {
		return false, err
	}
	return sqlrows.TouchedRow(res)
}

// refuseDuplicateLabelsInTx answers a *DuplicateLabelError when any of URLS'
// links carries the label of another link of ID, compared without regard to
// case: two rows of the menu reading alike tell the reader nothing about
// which is which. Only the labels just written are checked, so two links an
// older build labeled alike block nothing until one is written.
func refuseDuplicateLabelsInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, urls []string) error {
	for _, url := range urls {
		var label, other string
		err := tx.QueryRowContext(ctx,
			`SELECT a.label, b.url FROM workspace_links a JOIN workspace_links b
			   ON b.workspace_id = a.workspace_id AND b.url <> a.url AND lower(b.label) = lower(a.label)
			 WHERE a.workspace_id = ? AND a.url = ? ORDER BY b.set_seq DESC LIMIT 1`, id, url).Scan(&label, &other)
		if errors.Is(err, sql.ErrNoRows) {
			continue
		}
		if err != nil {
			return err
		}
		return &DuplicateLabelError{URL: url, Label: label, OtherURL: other}
	}
	return nil
}

// hasBlankLabel reports whether any of LABELS names no url or no label.
func hasBlankLabel(labels []LinkLabel) bool {
	for _, l := range labels {
		if l.URL == "" || l.Label == "" {
			return true
		}
	}
	return false
}

// addReferenceLinkIfAbsentInTx stores URL under LABEL as a reference link on
// ID when ID holds no link to it, placed as any new reference is
// (placeLinkInTx), and answers whether it stored the link. A link ID already
// holds is left as it is, whatever its label or ownership. PULLREQUEST is the
// pull request the url names, nil for any other url.
func addReferenceLinkIfAbsentInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, url, label string, pullRequest *PullRequestKey) (bool, error) {
	var held int
	if err := tx.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspace_links WHERE workspace_id = ? AND url = ?`, id, url).Scan(&held); err != nil {
		return false, err
	}
	if held > 0 {
		return false, nil
	}
	shown, err := placeLinkInTx(ctx, tx, id, LinkSet{URL: url, Label: label})
	if err != nil {
		return false, err
	}
	var owner, repo, number any
	if pullRequest != nil {
		owner, repo, number = pullRequest.Owner, pullRequest.Repo, pullRequest.Number
	}
	if _, err := tx.ExecContext(ctx,
		`INSERT INTO workspace_links (workspace_id, url, label, set_seq, shown, owned, pr_owner, pr_repo, pr_number, announces)
		 VALUES (?, ?, ?, (SELECT COALESCE(MAX(set_seq), 0) + 1 FROM workspace_links WHERE workspace_id = ?), ?, 0, ?, ?, ?, NULL)`,
		id, url, label, id, shown, owner, repo, number); err != nil {
		return false, err
	}
	return true, nil
}

// RemoveWorkspaceLink removes URL from ID's links, ending the subscription
// its ownership took, and answers the links ID still holds. A url ID does not
// hold is an *UnknownLinkError.
func (s *store) RemoveWorkspaceLink(ctx context.Context, id WorkspaceID, url string) ([]WorkspaceLink, error) {
	const op = "daemon.wsm.remove_workspace_link"
	var out []WorkspaceLink
	err := s.write(ctx, op, dlog.Context{"workspace": string(id), "url": url}, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		if err := endOwnedFollowsInTx(ctx, tx, id, `AND url = ?`, url); err != nil {
			return err
		}
		res, err := tx.ExecContext(ctx, `DELETE FROM workspace_links WHERE workspace_id = ? AND url = ?`, id, url)
		if err != nil {
			return err
		}
		removed, err := sqlrows.TouchedRow(res)
		if err != nil {
			return err
		}
		if !removed {
			return &UnknownLinkError{URL: url}
		}
		out, err = linksOf(ctx, tx, id)
		return err
	})
	return out, err
}

// ShowWorkspaceLinks makes URLS exactly the links ID's menu shows, every
// other one unshown, answering every link ID holds. Every url must be one ID
// holds (an *UnknownLinkError names the first that is not, and nothing
// changes), and there are one to ShownLinkLimit of them, without repeats. A
// show that leaves an owned link unshown while it shows a reference is an
// *OwnedLinkUnshownError, and nothing changes, unless ID's owned links alone
// are more than ShownLinkLimit.
func (s *store) ShowWorkspaceLinks(ctx context.Context, id WorkspaceID, urls []string) ([]WorkspaceLink, error) {
	const op = "daemon.wsm.show_workspace_links"
	fields := dlog.Context{"workspace": string(id), "urls": urls}
	if len(urls) == 0 || len(urls) > ShownLinkLimit || hasRepeat(urls) {
		err := fmt.Errorf("wsm: show of %s naming %d urls: %w", id, len(urls), errTooManyShown)
		s.log.Error(op, "refused a show its caller should never have made", withError(fields, err))
		return nil, err
	}
	var out []WorkspaceLink
	err := s.write(ctx, op, fields, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		if _, err := tx.ExecContext(ctx, `UPDATE workspace_links SET shown = 0 WHERE workspace_id = ?`, id); err != nil {
			return err
		}
		for _, url := range urls {
			res, err := tx.ExecContext(ctx, `UPDATE workspace_links SET shown = 1 WHERE workspace_id = ? AND url = ?`, id, url)
			if err != nil {
				return err
			}
			shown, err := sqlrows.TouchedRow(res)
			if err != nil {
				return err
			}
			if !shown {
				return &UnknownLinkError{URL: url}
			}
		}
		if err := refuseOwnedLinkUnshownInTx(ctx, tx, id, urls); err != nil {
			return err
		}
		var err error
		out, err = linksOf(ctx, tx, id)
		return err
	})
	return out, err
}

// ClearWorkspaceLinks removes every link ID holds. Clearing a workspace with
// none is no change.
func (s *store) ClearWorkspaceLinks(ctx context.Context, id WorkspaceID) error {
	return s.write(ctx, "daemon.wsm.clear_workspace_links", dlog.Context{"workspace": string(id)}, func(ctx context.Context, tx *sql.Tx) error {
		if err := requireWorkspaceRow(ctx, tx, id); err != nil {
			return err
		}
		if err := endOwnedFollowsInTx(ctx, tx, id, ``); err != nil {
			return err
		}
		_, err := tx.ExecContext(ctx, `DELETE FROM workspace_links WHERE workspace_id = ?`, id)
		return err
	})
}

// placeLinkInTx answers whether SET's link is shown once stored, unshowing
// the reference it takes the place of: a shown link stays shown; a new link,
// or an owned one the menu leaves out, is shown while the menu has room; once
// it is full, an owned one is shown in place of the oldest shown reference,
// and is otherwise left out; a reference relabeled keeps its placement.
func placeLinkInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, set LinkSet) (bool, error) {
	var held sql.NullBool
	if err := tx.QueryRowContext(ctx, `SELECT shown FROM workspace_links WHERE workspace_id = ? AND url = ?`, id, set.URL).Scan(&held); err != nil && !errors.Is(err, sql.ErrNoRows) {
		return false, err
	}
	if held.Valid && (held.Bool || !set.Owned) {
		return held.Bool, nil
	}
	var shown int
	if err := tx.QueryRowContext(ctx, `SELECT COUNT(*) FROM workspace_links WHERE workspace_id = ? AND shown = 1`, id).Scan(&shown); err != nil {
		return false, err
	}
	if shown < ShownLinkLimit {
		return true, nil
	}
	if !set.Owned {
		return false, nil
	}
	res, err := tx.ExecContext(ctx, `UPDATE workspace_links SET shown = 0 WHERE workspace_id = ? AND url = (
		SELECT url FROM workspace_links WHERE workspace_id = ? AND shown = 1 AND owned = 0 ORDER BY set_seq LIMIT 1)`, id, id)
	if err != nil {
		return false, err
	}
	return sqlrows.TouchedRow(res)
}

// refuseOwnedLinkUnshownInTx answers an *OwnedLinkUnshownError when the show
// of URLS just written leaves an owned link of ID's unshown while it shows a
// reference, unless ID's owned links alone are more than ShownLinkLimit, in
// which case any choice among them stands. It names the most recently set
// owned link left out and the first reference URLS names.
func refuseOwnedLinkUnshownInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, urls []string) error {
	links, err := linksOf(ctx, tx, id)
	if err != nil {
		return err
	}
	owned, unshownOwned := 0, ""
	references := make(map[string]bool)
	for _, link := range links {
		switch {
		case link.Owned:
			owned++
			if !link.Shown && unshownOwned == "" {
				unshownOwned = link.URL
			}
		case link.Shown:
			references[link.URL] = true
		}
	}
	if owned > ShownLinkLimit || unshownOwned == "" {
		return nil
	}
	for _, url := range urls {
		if references[url] {
			return &OwnedLinkUnshownError{OwnedURL: unshownOwned, ReferenceURL: url}
		}
	}
	return nil
}

// refuseSubpageOfOwnedInTx answers a *SubpageOfOwnedLinkError when URL is a
// GNS page some other owned link of ID's contains, read in the set's own
// transaction so no concurrent set can slip a subpage past an owned page
// stored meanwhile. Nil for every url that is no GNS page.
func refuseSubpageOfOwnedInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, url string) error {
	page, ok := gnsurl.ParsePage(url)
	if !ok {
		return nil
	}
	owned, err := sqlrows.ListRows(ctx, tx, `SELECT url FROM workspace_links WHERE workspace_id = ? AND owned = 1 AND url != ? ORDER BY set_seq`,
		func(row interface{ Scan(...any) error }) (string, error) {
			var held string
			return held, row.Scan(&held)
		}, id, url)
	if err != nil {
		return err
	}
	for _, held := range owned {
		if heldPage, isPage := gnsurl.ParsePage(held); isPage && heldPage.Contains(page) {
			return &SubpageOfOwnedLinkError{URL: url, OwnedPageURL: held}
		}
	}
	return nil
}

// requireWorkspaceRow answers ErrNotFound when ID is not registered, so a
// change to an unregistered workspace's links is refused rather than written
// against no workspace.
func requireWorkspaceRow(ctx context.Context, tx *sql.Tx, id WorkspaceID) error {
	var registered WorkspaceID
	return scanWorkspaceRow(ctx, tx, id, "id", &registered)
}

// followLinkInTx keeps SET's pull request's ownership in step with the link:
// taken when owned, refusing a pull request another open workspace owns, and
// ended when no longer owned. The Watcher derives the owner's follow from it.
func (s *store) followLinkInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, set LinkSet) error {
	if set.PullRequest == nil {
		return nil
	}
	if !set.Owned {
		return disownPullRequestInTx(ctx, tx, id, *set.PullRequest)
	}
	// ONE OWNER PER PULL REQUEST (watcherservice.go).
	return ownPullRequestInTx(ctx, tx, id, *set.PullRequest)
}

// endOwnedFollowsInTx ends the ownership of ID's owned pull request links
// that WHERE (an `AND ...` clause over workspace_links, with ARGS) selects.
func endOwnedFollowsInTx(ctx context.Context, tx *sql.Tx, id WorkspaceID, where string, args ...any) error {
	_, err := tx.ExecContext(ctx, `DELETE FROM pull_request_owners WHERE workspace_id = ? AND (owner, repo, number) IN (
		SELECT pr_owner, pr_repo, pr_number FROM workspace_links WHERE workspace_id = ? AND owned = 1 AND pr_number IS NOT NULL `+where+`)`,
		append([]any{id, id}, args...)...)
	return err
}

// linksOf reads ID's links, most recently set first, each pull request with
// its recorded state and the workspace's subscription to it.
func linksOf(ctx context.Context, q sqlrows.Querier, id WorkspaceID) ([]WorkspaceLink, error) {
	links, err := sqlrows.ListRows(ctx, q, `SELECT l.url, l.label, l.shown, l.owned, l.pr_owner, l.pr_repo, l.pr_number, l.announces, p.state, p.title
		FROM workspace_links AS l
		LEFT JOIN watcher_pull_request_states AS p ON p.owner = l.pr_owner AND p.repo = l.pr_repo AND p.number = l.pr_number
		WHERE l.workspace_id = ? ORDER BY l.set_seq DESC`,
		func(row interface{ Scan(...any) error }) (WorkspaceLink, error) {
			var (
				link                                 WorkspaceLink
				owner, repo, announces, state, title sql.NullString
				number                               sql.NullInt64
			)
			err := row.Scan(&link.URL, &link.Label, &link.Shown, &link.Owned, &owner, &repo, &number, &announces, &state, &title)
			link.Announces = announces.String
			link.State = PullRequestState(state.String)
			link.Title = title.String
			if number.Valid {
				link.PullRequest = &PullRequestKey{Owner: owner.String, Repo: repo.String, Number: uint32(number.Int64)}
			}
			return link, err
		}, id)
	if err != nil {
		return nil, err
	}
	slackThreads, err := slackThreadLinksOf(ctx, q, id)
	if err != nil {
		return nil, err
	}
	follows, err := followsOf(ctx, q, id)
	if err != nil {
		return nil, err
	}
	for i := range links {
		links[i].SlackSubscribed = slackThreadSubscribed(slackThreads, links[i].URL)
		pr := links[i].PullRequest
		if pr == nil {
			continue
		}
		if follow, held := follows[*pr]; held {
			links[i].Follow = &follow
		}
	}
	return links, nil
}

// slackThreadSubscribed reports whether SUBS hold a subscription to the
// Slack thread URL names (FindSlackThreadSubscription). A url that is no
// Slack message link names no thread, so it is never subscribed.
func slackThreadSubscribed(subs []SlackThreadSubscription, url string) bool {
	thread, err := slacklink.ParseThread(url)
	if err != nil {
		// Not a Slack message link: most links are not, and none of them
		// names a thread to subscribe to.
		return false
	}
	_, found := FindSlackThreadSubscription(subs, thread)
	return found
}

// hasRepeat reports whether any url appears twice.
func hasRepeat(urls []string) bool {
	seen := make(map[string]bool, len(urls))
	for _, url := range urls {
		if seen[url] {
			return true
		}
		seen[url] = true
	}
	return false
}

// OwnedPullRequestsMerged reports whether LINKS hold at least one canonical
// owned pull request (an owned link naming a GitHub pull request) and every
// such pull request has merged, by its subscription's recorded end. A pull
// request still open, closed unmerged, or no longer followed (its merge
// cannot be known) is not merged. The ONE rule both closes answer by: a
// workspace whose owned pull requests have all merged is closed, and one
// whose owned pull requests have not is never closed by its finish
// (owner ruling, 2026-11-10).
func OwnedPullRequestsMerged(links []WorkspaceLink) (owns, merged bool) {
	merged = true
	for _, link := range OwnedPullRequestLinks(links) {
		owns = true
		if link.Follow == nil || link.Follow.Ended == nil || !link.Follow.Ended.Merged {
			merged = false
		}
	}
	return owns, owns && merged
}

// OwnedPullRequestOpen reports whether LINKS hold a canonical owned pull
// request that is still open: one the workspace follows whose subscription has
// recorded no end (frontend.v1.RosterRowOpenOwnedPullRequest). A pull request
// that merged or closed, or one no longer followed (its state cannot be
// known), is not open.
func OwnedPullRequestOpen(links []WorkspaceLink) bool {
	for _, link := range OwnedPullRequestLinks(links) {
		if link.Follow != nil && link.Follow.Ended == nil {
			return true
		}
	}
	return false
}

// OwnedPullRequestLinks is LINKS' canonical owned pull requests: the owned
// links naming a GitHub pull request, in LINKS' order. Every rule that reads a
// workspace's own pull requests reads them through it.
func OwnedPullRequestLinks(links []WorkspaceLink) []WorkspaceLink {
	var out []WorkspaceLink
	for _, link := range links {
		if link.Owned && link.PullRequest != nil {
			out = append(out, link)
		}
	}
	return out
}

// DeployablePullRequests is the urls of LINKS' owned pull requests that a
// deploy may still carry: every one but those whose subscription recorded a
// close without a merge. One still open, one merged, and one no longer
// followed are each counted, so a merge's head keeps naming its pull request
// once it merges.
func DeployablePullRequests(links []WorkspaceLink) []string {
	var out []string
	for _, link := range OwnedPullRequestLinks(links) {
		if link.Follow != nil && link.Follow.Ended != nil && !link.Follow.Ended.Merged {
			continue
		}
		out = append(out, link.URL)
	}
	return out
}
