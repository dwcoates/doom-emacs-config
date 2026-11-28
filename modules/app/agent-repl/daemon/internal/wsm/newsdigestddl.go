package wsm

// THE NEWS DIGEST'S TABLES ARE THE DAEMON'S NO LONGER. The digest's durable
// state lives in the news digest service's own SQLite file
// (internal/newsdigeststore), which imports these tables once, read-only, the
// first time the service starts. They stay in this schema, which is add-only
// (AGENTS.md, "The wsm schema version goes up only for a breaking table
// change"), and nothing of the daemon reads or writes them; the editor_instance
// table beside them is the daemon's own (NoteEditorInstance).
//
// newsDigestDDL is the layout-19 addition: the daily news digest's durable
// state, kept apart from the rest of the schema for the
// reason forkLineageDDL is: a fresh file gets it as part of schemaDDL, a
// layout-18 file from the 18 -> 19 migration, so one text keeps the two shapes
// from drifting.
//
// news_digest is a SINGLETON (the CHECK (id = 1) makes "one digest state"
// structural): when the last run ended (the cadence is measured from it), the
// end of the last run whose reading was recorded (the next digest's
// baseline), the id of the newest digest ever minted, and that digest's
// encoded frontend.v1.NewsDigestOverlay while it stands (NULL once dismissed).
//
// news_digest_sources holds each watched source's snapshot as of the last
// recorded reading: what the next run diffs against. Its meaning is the
// newsdigest package's (seen entry ids for a feed, extracted text for a page).
const newsDigestDDL = `
CREATE TABLE news_digest (
  id               INTEGER PRIMARY KEY CHECK (id = 1),
  last_run_end     INTEGER NOT NULL,
  baseline         INTEGER,
  latest_digest_id TEXT,
  standing         BLOB
);

CREATE TABLE news_digest_sources (
  source_key TEXT PRIMARY KEY,
  snapshot   TEXT NOT NULL
);
`

// newsDigestRedisplayDDL is the layout-20 addition (docs/protobuf-design/
// startup-and-fault-domains.md, Addendum): the newest digest's overlay and the
// instant it was minted, KEPT after a dismiss so a full Emacs restart can stand
// the day's digest again, and the last Emacs process identity a WatchDaemon
// carried, durable so a daemon restart under a live Emacs reads its reconnect
// as the same Emacs. Like the other column-add steps it is ALTERs, applied
// after newsDigestDDL on a fresh file and as its own step on a migrated one.
const newsDigestRedisplayDDL = `
ALTER TABLE news_digest ADD COLUMN latest_overlay BLOB;
ALTER TABLE news_digest ADD COLUMN latest_made_at INTEGER;

CREATE TABLE editor_instance (
  id      INTEGER PRIMARY KEY CHECK (id = 1),
  value   TEXT NOT NULL,
  seen_at INTEGER NOT NULL
);
`

// newsDigestHistoryDDL is the layout-22 addition (docs/protobuf-design/
// news-digest.md, Addendum "Since last week"): every item of every digest a
// run made, kept with its run's end and its regression-risk mark, so each run
// can recompute the week's risks. news_digest_items holds the encoded
// frontend.v1.NewsDigestItem at its position in the run, and risk is the
// one-line reason it could regress agent-repl (NULL when unmarked). Rows are
// pruned by the run that keeps newer ones. history_since is the start of the
// span the FIRST kept run covered: the record's own start, so the weekly
// section never claims a week it did not see. Applied after
// newsDigestRedisplayDDL on a fresh file and as its own step on a migrated one.
const newsDigestHistoryDDL = `
CREATE TABLE news_digest_items (
  run_end  INTEGER NOT NULL,
  position INTEGER NOT NULL,
  item     BLOB NOT NULL,
  risk     TEXT,
  PRIMARY KEY (run_end, position)
);

ALTER TABLE news_digest ADD COLUMN history_since INTEGER;
`
