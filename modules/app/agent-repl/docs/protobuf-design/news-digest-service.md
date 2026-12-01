# The news digest service (newsdigest.v1)

Extracts the daily news digest from the agent-repl daemon into its own auxiliary service, `daemon/cmd/agent-repl-newsdigest`, following `/agent-repl-extract-service` and plan section 5.5 (`docs/investigations/2026-11-26-daemon-refactor-plan.md`). The design was made autonomously; every assumption below is the agent's own reading of the code.

## Core design principles

- The service's package holds the whole of what the service and the daemon say to each other, imports no core package, and the daemon is a passthrough that translates one to one (`proto/AGENTS.md`, "An auxiliary service's protos are its own, and import no core package").
  - Consequence: `newsdigest.v1.DigestOverlay` and its parts are a deliberate respelling of `frontend.v1.NewsDigestOverlay`; they are never a consolidation candidate.
  - Does not claim: that frontends may call the service. They connect only to the daemon.

## Landed changes

### The package and its service

- Added `newsdigest.v1` with one service, `NewsDigest`: `WatchDigest` (server stream of the standing digest), `DismissDigest`, `RedisplayDigest`, `RefreshDigest`.
  - Files: `digest.proto` (the digest), `service.proto`, one `endpoint_<rpc>.proto` per rpc.
- The service is the only side that is called. It needs no host service: nothing it does reaches the daemon (see "Assumptions" for the three facts the daemon used to supply and how each is replaced).

### The digest messages

- Every `frontend.v1.NewsDigest*` message is respelled as `newsdigest.v1.Digest*` with the SAME field numbers, so a digest the daemon stored as an encoded `frontend.v1.NewsDigestOverlay` decodes as a `newsdigest.v1.DigestOverlay`. The service's one-time import of the daemon's stored state relies on this.
- `DigestHeader` drops the SDK version (field 3 is `reserved`). The Agent SDK version is the shim's report to the daemon, which only the daemon holds, so the daemon states it when it translates the digest into the frontend's message.
  - Accepted cost: the version drawn is the one known when the digest is served, not the one known when it was made. Before, a digest stood with the version of the run that made it.
- `WatchDigestResponse` is a `oneof standing { shown, none }` as `persistentwifi.v1.WatchStandingResponse` is a bare standing: the stream carries a value, not an outcome, so it has no failure arm.

### The three verbs and their outcomes

- Each unary response is `oneof result { success; error }`, and each error carries a `failed` cause (`reason`) for a failure of the service's own state, so the daemon passes it on as the failure it was before extraction (a Connect error through `server.fail`), never as an answer.
- `DismissDigest` keeps `unknown_digest`; `RefreshDigest` keeps `already_running`, `model_failed` and `no_source_read`.

## Assumptions

- The model calls need no daemon: the service runs the vendor CLI itself through `internal/headless`, made proto-free in its own commit (`internal/vendorcall`). The vendor guard is `envc` (an environment check), the brief directory a flag, the account a flag.
- Serving gate: the daemon's `rolloutController.ServesIntake` and the cross-process run lock existed because two daemons (an incumbent and its handover successor) could both run a digest. The service is one process the service manager keeps singular, so the schedule runs without the gate, and the run lock remains an in-process guard.
- Vendor spend of the digest's model calls: the daemon files each headless run's calls as spend entries. The service has no host service to report them through, so they are recorded in the service's log and not in the daemon's spend series.
  - Open: whether the daemon should serve a host listener for services (a first), through which the service reports spend. That is the user's design call; recorded in the response.

### The deploy's component list

- `agentrepl.v1.DeployComponent` gained `DEPLOY_COMPONENT_NEWS_DIGEST = 14`, so a deploy reports the service as its own component. The Emacs wire vocabulary (`lisp/wire-verbs.el`) maps it to `:news-digest`.
  - A core proto change, made in the daemon's own surface: the service's package carries nothing of it.
- `frontend.v1.FooterStatusActivityUpdateComponent` gains `news_digest` (13, `FooterStatusActivityUpdateComponentNewsDigest {}`), so the footer's update line names the service among what a deploy restarts. The webapp draws a component by its arm's name, so it needs nothing more.
  - The arm was missed when the service landed: the daemon sent a component with no arm set, which the webapp refused as undecodable during the service's first rollout. The footer's arm test (`TestEveryComponentDrawsAnArm`) now walks `deployprogress.All()`, the whole vocabulary, rather than a hand-picked list, so the next service's missing arm fails a test.

## Implementation consequences recorded for implementers

- The daemon translates by wire form: `newsdigest.v1.Digest*` and `frontend.v1.NewsDigest*` share field numbers, so `newsdigestfront.digestToFrontend` marshals one and unmarshals the other, then states the SDK version.
  - `newsdigestfront.TestDigestMirrorsFrontend` walks both packages' descriptors and fails when a message, field, kind, cardinality or oneof is added on one side only. That test is what replaces the compiler between two spellings, and a frontend digest field added later is a failing test until the service's package mirrors it.
- The service's own SQLite file is `<state root>/news-digest.db`. Its first start with an empty file copies the daemon's `news_digest`, `news_digest_sources` and `news_digest_items` rows through a read-only connection (`newsdigeststore.ImportFromDaemon`), so the cadence, the baseline, the snapshots and the week's items survive the move. The daemon's rows stay (its schema is add-only) and are unused.
- The account the model calls bill: the daemon passed `--default-config-dir` from Emacs's customization. A service started by the service manager has no such value, so its entry passes `CLAUDE_CONFIG_DIR` through from the environment the service manager was given, and `--config-dir` states one explicitly.
  - Accepted cost: a user who customized the default account in Emacs without setting `CLAUDE_CONFIG_DIR` has the digest billed to the vendor CLI's own default account.
- A daemon that cannot reach the service draws no digest (`newsdigestfront.Client` publishes `none` and records the absence at ERROR), never a stale one.
- The service's schedule no longer waits on the daemon's serving gate (`rollout.Controller.ServesIntake`): there is one service process, so no incumbent and successor race to start a run.
- Daemon unit tests of the former in-process wiring (`cmd/agent-repld/newsdigest_test.go`) and of the wsm digest store (`internal/wsm/newsdigest_test.go`) moved with their code: the digest's tests live in `internal/newsdigest`, its store's in `internal/newsdigeststore`; the tests of the editor instance table stayed in `internal/wsm/editorinstance_test.go`.
