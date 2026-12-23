package workspace

import (
	"context"
	"fmt"
	"regexp"
	"strconv"
	"strings"

	"zettel/daemon/internal/dlog"
	"zettel/daemon/internal/ghrefs"
	"zettel/daemon/internal/headless"
	"zettel/daemon/internal/ids"
	"zettel/daemon/internal/wsm"
)

// A WEB LINK A RESPONSE NAMES IS TITLED BY THE MODEL (owner ruling,
// 2026-11-30). A label naming only the host ("Response link
// chess.slack.com") tells the reader nothing about what the link is of, so
// each new link is titled from the response that named it, briefly but
// specifically ("Discussing determinism of Game Review"). The workspace's
// links are titled TOGETHER: the call sees every link the workspace holds and
// may retitle any of them, so a new link that reads like an older one gets a
// title telling the two apart, and the older one is retitled with it. There
// is no host-name fallback: a call that produces no valid answer stores
// nothing, and the feed hands the links again on its next draw.
const (
	// BriefLinkTitles is the titling question's brief, read from the prompts
	// directory at use time.
	BriefLinkTitles = "workspace-link-titles"
	// LinkTitlesSite is the vendor-guard site the titling call asks under.
	LinkTitlesSite = "link_titles"
	// LinkTitlesAttempts is how many times the call is made: the first, plus
	// one retry on an invalid or failed answer.
	LinkTitlesAttempts = 2
	// LinkTitlesTimeout bounds one attempt: a few short lines from a small
	// model, bounded like every short answer by the CLI's start-up and round
	// trip (headless.ShortAnswerTimeout).
	LinkTitlesTimeout = headless.ShortAnswerTimeout
	// opLinkTitles is the titling call's log operation.
	opLinkTitles = "daemon.workspace.link_titles"
)

// titleLine is one line of the titling call's answer: a link's number in the
// question, a colon, and its title.
var titleLine = regexp.MustCompile(`^\s*(\d+)\s*:\s*(.+?)\s*$`)

// titlingLink is one link the titling question lists.
type titlingLink struct {
	url string
	// label is the link's held label, empty for a new link.
	label string
}

// linkTitling is one titling question: the workspace's held links, then the
// new ones, numbered from 1 in that order.
type linkTitling struct {
	links []titlingLink
	// fresh is how many of links, at the end, are new.
	fresh int
}

// newLinkTitling lists HELD and then FRESH for the question.
func newLinkTitling(held []wsm.WorkspaceLink, fresh []string) linkTitling {
	t := linkTitling{fresh: len(fresh)}
	for _, l := range held {
		t.links = append(t.links, titlingLink{url: l.URL, label: l.Label})
	}
	for _, u := range fresh {
		t.links = append(t.links, titlingLink{url: u})
	}
	return t
}

// isNew reports whether the I'th link (from 0) is a new one.
func (t linkTitling) isNew(i int) bool { return i >= len(t.links)-t.fresh }

// listing is the links as the brief's {{links}} lists them: one line each,
// `LINK <n> NEW <url>` or `LINK <n> HELD <url> LABEL <label>`.
func (t linkTitling) listing() string {
	var b strings.Builder
	for i, l := range t.links {
		if t.isNew(i) {
			b.WriteString(fmt.Sprintf("LINK %d NEW %s\n", i+1, l.url))
		} else {
			b.WriteString(fmt.Sprintf("LINK %d HELD %s LABEL %s\n", i+1, l.url, l.label))
		}
	}
	return strings.TrimSuffix(b.String(), "\n")
}

// parse reads ANSWER into each titled link's new title, by its index from 0,
// or says why it is not a valid answer: every line `<n>: <title>` naming a
// listed link once, every new link titled, every title a label the menu draws
// (validLinkLabel), and no two links, titled or left as they are, reading
// alike once the titles are applied.
func (t linkTitling) parse(answer string) (map[int]string, error) {
	titles := map[int]string{}
	for _, line := range strings.Split(strings.TrimSpace(answer), "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		m := titleLine.FindStringSubmatch(line)
		if m == nil {
			return nil, fmt.Errorf("the line %q is not `<number>: <title>`", line)
		}
		n, err := strconv.Atoi(m[1])
		if err != nil || n < 1 || n > len(t.links) {
			return nil, fmt.Errorf("the line %q names no listed link: the links are numbered 1 to %d", line, len(t.links))
		}
		if _, repeated := titles[n-1]; repeated {
			return nil, fmt.Errorf("link %d is titled more than once", n)
		}
		title := strings.TrimSuffix(strings.Trim(m[2], "\"'`“”‘’"), ".")
		if err := validLinkLabel(title); err != nil {
			return nil, fmt.Errorf("the title %q of link %d is not one the menu draws: %w", title, n, err)
		}
		titles[n-1] = title
	}
	for i := range t.links {
		if _, titled := titles[i]; t.isNew(i) && !titled {
			return nil, fmt.Errorf("the new link %d is not titled", i+1)
		}
	}
	seen := map[string]int{}
	for i, l := range t.links {
		label, titled := titles[i]
		if !titled {
			label = l.label
		}
		key := strings.ToLower(label)
		if j, dup := seen[key]; dup && (titled || titlesHas(titles, j)) {
			return nil, fmt.Errorf("links %d and %d would both read %q", j+1, i+1, label)
		}
		seen[key] = i
	}
	return titles, nil
}

// titlesHas reports whether TITLES titles the I'th link.
func titlesHas(titles map[int]string, i int) bool {
	_, ok := titles[i]
	return ok
}

// writes turns TITLES into the store's write: each new link added under its
// title, and each held link whose title differs from its label retitled from
// it.
func (t linkTitling) writes(titles map[int]string) ([]wsm.LinkAdd, []wsm.LinkRetitle) {
	var adds []wsm.LinkAdd
	var retitles []wsm.LinkRetitle
	for i, l := range t.links {
		title, titled := titles[i]
		switch {
		case !titled:
		case t.isNew(i):
			add := wsm.LinkAdd{URL: l.url, Label: title}
			if key, ok := ghrefs.ParseURL(l.url); ok {
				add.PullRequest = &key
			}
			adds = append(adds, add)
		case title != l.label:
			retitles = append(retitles, wsm.LinkRetitle{URL: l.url, Label: title, From: l.label})
		}
	}
	return adds, retitles
}

// titleLinks asks the model to title FRESH, the new links RESPONSE named,
// beside the workspace's HELD links, and answers the store's write. RECORD is
// the workspace, whose account the call bills. Every failure is recorded here,
// once, at ERROR.
func (v *verbs) titleLinks(ctx context.Context, log dlog.Logger, record wsm.Workspace, response string, held []wsm.WorkspaceLink, fresh []string) ([]wsm.LinkAdd, []wsm.LinkRetitle, error) {
	fields := dlog.Context{"urls": fresh, "held": len(held)}
	if v.deps.Headless == nil {
		log.Error(opLinkTitles, "this daemon has no headless vendor runner, so the links a response named cannot be titled", fields)
		return nil, nil, fmt.Errorf("title the response links of %q: no headless vendor runner", record.ID)
	}
	titling := newLinkTitling(held, fresh)
	brief, err := v.load(v.deps.PromptsDir, BriefLinkTitles)
	if err != nil {
		log.Error(opLinkTitles, "the link titling brief could not be read", dlog.WithCause(fields, err))
		return nil, nil, fmt.Errorf("read the %s brief: %w", BriefLinkTitles, err)
	}
	question, err := v.splice(brief, map[string]string{"response": response, "links": titling.listing()})
	if err != nil {
		log.Error(opLinkTitles, "the link titling brief would not splice", dlog.WithCause(fields, err))
		return nil, nil, fmt.Errorf("splice the %s brief: %w", BriefLinkTitles, err)
	}
	var titles map[int]string
	_, failure := headless.AskValidated(ctx, v.deps.Headless, headless.Ask{
		Request: headless.Request{
			Kind: headless.KindInference, Site: LinkTitlesSite, Model: headless.ModelHaiku,
			ConfigDir: v.deps.Accounts.ConfigDirFor(record.Dir), Prompt: question, Timeout: LinkTitlesTimeout,
		},
		Attempts: LinkTitlesAttempts,
		Validate: func(answer string) (string, error) {
			parsed, err := titling.parse(answer)
			if err != nil {
				return "", err
			}
			titles = parsed
			return strings.TrimSpace(answer), nil
		},
	}, log, opLinkTitles)
	if failure != nil {
		log.Error(opLinkTitles, "the link titling call failed, so the links the response named are not stored", dlog.Merge(fields, dlog.Context{
			"cause": failure.Cause, "detail": failure.Detail, "attempts": failure.Attempts, "answer": failure.Answer,
		}))
		return nil, nil, fmt.Errorf("title the response links of %q: %w", record.ID, failure)
	}
	adds, retitles := titling.writes(titles)
	return adds, retitles, nil
}

// AddResponseLinks stores each of URLS that WS does not already hold as a
// reference link of WS, under the title the link titling call gives it from
// RESPONSE, the settled response that named them (titleLinks), and retitles
// in the same write any held link the call retitled to keep the workspace's
// labels telling its links apart. A link WS already holds is never stored
// again. The links are republished when any changed.
func (v *verbs) AddResponseLinks(ctx context.Context, ws ids.WorkspaceID, urls []string, response string) error {
	record, log, err := v.record(ctx, rpcChangeWorkspaceLinks, ws)
	if err != nil {
		return err
	}
	held, err := v.deps.DB.WorkspaceLinks(ctx, ws)
	if err != nil {
		log.Error(opAddResponseLinks, "could not read the workspace's links to title the ones a response named", dlog.Context{"urls": urls, "cause": err.Error()})
		return fmt.Errorf("read the links of %q: %w", ws, err)
	}
	holds := make(map[string]bool, len(held))
	for _, l := range held {
		holds[l.URL] = true
	}
	var fresh []string
	for _, u := range urls {
		if !holds[u] {
			fresh = append(fresh, u)
			holds[u] = true
		}
	}
	if len(fresh) == 0 {
		return nil
	}
	adds, retitles, err := v.titleLinks(ctx, log, record, response, held, fresh)
	if err != nil {
		return err
	}
	titled, err := v.deps.DB.TitleWorkspaceLinks(ctx, ws, adds, retitles)
	if err != nil {
		log.Error(opAddResponseLinks, "could not store the titled links a response named", dlog.Context{"adds": adds, "retitles": retitles, "cause": err.Error()})
		return fmt.Errorf("store the response links of %q: %w", ws, err)
	}
	fields := dlog.Context{"urls": urls, "added": titled.Added, "retitled": titled.Retitled, "kept": titled.Kept, "adds": adds, "retitles": retitles}
	if len(titled.Added) == 0 && len(titled.Retitled) == 0 {
		log.Info(opAddResponseLinks, "stored none of the links a response named: the workspace set them itself while the titling call ran", fields)
		return nil
	}
	if err := v.RepublishLinks(ctx, ws); err != nil {
		return err
	}
	log.Info(opAddResponseLinks, "stored the web links a response named as the workspace's reference links, titled by the model", fields)
	return nil
}
