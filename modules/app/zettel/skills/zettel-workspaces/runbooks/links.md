# Storing links

- **LINKS.** The workspace name beneath the topbar's summary opens this workspace's links (underlined while any link shows): a click on
  it always drops a menu of the shown links' labels, however many links
  it shows, owned links first. A pull request's row reads the pull
  request's own GitHub title.
  - The metaprompt says when to store one ("Workspace links").
  - `workspace link here -url URL -label TEXT (-owned [-announces URL] |
    -reference)` stores a
    link, or relabels one already stored. The label is two to eight words
    in one sentence; any other is refused `invalid_label` with the reason.
  - `workspace link here -relabel URL -to TEXT [-relabel URL -to TEXT]...`
    relabels several stored links in ONE write, each `-relabel` url
    followed by its `-to` label. Each link keeps its ownership, its place
    in the menu and its recency (unlike a set, which makes the link the
    most recently set and names its ownership anew).
    - A url the workspace does not hold is refused `unknown_link`, a label
      that is not two to eight words in one sentence `invalid_label`, and
      nothing is relabeled on any refusal.
    - Use it when a new link would read like one already stored: label the
      new one and relabel the older ones together so each says what sets
      it apart. Relabel the older links first, then set the new one, so the
      new label is never refused `duplicate_label`.
  - A set or a relabel giving a link the label another of the workspace's
    links already carries (compared without regard to case) is refused
    `duplicate_label`, naming `url`, `label` and `other_url`, and nothing
    is written.
  - What makes a good label (brief but specific, never generic,
    distinguishable) is the metaprompt's ("Workspace links").
  - Exactly one of `-owned` and `-reference` is named on every set, and a
    relabel names it anew.
    - `-owned`: this workspace's work made what the link points at (a pull
      request it opened, a doc or a ticket it wrote).
    - `-reference`: it exists apart from the work, which only points at it
      (the thread or ticket the task came from, a doc it read, a pull
      request it did not open, even one its work amends).
    - `-announces URL2` (only with `-owned`) names the stored link this one
      announces, such as a Slack post announcing a pull request. URL2 must
      already be one of this workspace's links, else it is refused
      `unknown_announced_link`. A relabel sets the announcement anew.
      `workspace status here` shows it as `ownership.owned.announces.url`.
    - The daemon posts nothing to Slack about a workspace's lifecycle; that
      is the repository's lifecycle hooks'. The only posts the daemon makes
      are a subscribed workspace's own (`workspace slack-post`) and the
      subscription's announcements (attach, mode change, detach, post limit).
      The emoji-ack finish default stores the
      announcing link, and the emoji-ack post-deploy default reacts on it.
    - The daemon follows an owned github.com pull request: every comment,
      review, line comment, edit, deletion, state change and finished check
      arrives as a notice (a deferred prompt the feed draws no row for). It
      ends the subscription itself when the pull request merges or closes,
      when the link is removed, or when it is set again as `-reference`.
    - A pull request has ONE owning workspace. Storing it `-owned` while
      another open workspace owns it is refused `pull_request_owned_elsewhere`,
      naming the owner; store it `-reference` instead.
    - A GNS page (`https://<gns host>/key/<key>`, `/keys/<key>` or
      `/app/<key>`) whose dotted key extends the key of a GNS page this
      workspace already holds `-owned` (`teams.x.notes` under `teams.x`) is
      a subpage of it. Storing such a subpage `-owned` is refused
      `subpage_of_owned_link`, naming the owned page as `owned_page_url`,
      and nothing is stored.
  - The daemon stores each web link a settled response names as a
    reference link, titled by a Haiku call from the response
    (`prompts/workspace-link-titles.md`). That call may retitle the
    workspace's other links in the same write, but never a label the agent
    changed while it ran.
