# proto/

The agent-shim protocol definitions. The `.proto` files ARE the contract,
including behavioral semantics as normative comments.

## The surfaces

Every message belongs to exactly one, and **the package boundary IS the surface
boundary** — nothing straddles, so which surface a message is on is a fact the
compiler checks rather than a convention a reviewer holds. They are ROOT
namespaces with no umbrella prefix. The design record is
`../docs/protobuf-design/figma-to-idl-redesign.md`; the earlier record it
supersedes is kept as `DESIGN-protobuf-surfaces.superseded.md`, and every
decision there stands unless the new record reopens it by name.

| package | directory | holds | importable by |
|---|---|---|---|
| `conversation.v1` | `conversation/v1/` | the message model — `MessageEntry`, `MessagePayload`, the content model, `TokenUsage`. Imports nothing; the leaf everything shares | everyone |
| `frontend.v1` | `frontend/v1/` | the UI components the webapp renders — `feed`, `topbar`, `sidebar`, `footer` | daemon, webapp |
| `agentrepl.v1` | `agentrepl/v1/` | the agent-repl API surface — `service AgentRepl` (the endpoints clients call), the frame envelope a subscriber receives, the connect snapshot, and the acks | daemon, webapp; the launcher (`launcher/`, Swift) its DESKTOP BANNERS section and that section's imports |
| `shim.v1` | `shim/v1/` | what traverses the daemon↔shim boundary and only that boundary: handshakes, commands, receipts, health, replay and page requests, `BookkeepingEntry`, and the `ExternalEntry`/`EntryDelivery`/`MessagePage` read half | shim, daemon |
| `store.v1` | `store/v1/` | the producer-side internal half: which plane observed a record, the store's write identity, anything a producer could not convert | shim, sidecar, store ONLY |
| `state.v1` | `state/v1/` | daemon-internal only, including the schema the daemon marshals into its own SQLite store | daemon |
| `zettel.v1` | `zettel/v1/` | the zettel service's API: the knowledge graph's threads, nodes, exchanges and sightings (`service Zettel`). The daemon is its only caller; `frontend.v1` imports its identities (`NodeId`, `NodeQuote`) as join keys the webapp echoes back | daemon, zettel service; identities: frontend.v1, agentrepl.v1, webapp |
| `launcher.v1` | `launcher/v1/` | what a daemon says to the launcher (Zettel.app): each desktop banner to post and what macOS did with it, one length-delimited exchange per connection on the launcher's own socket, since the launcher serves no Connect | daemon, launcher |
| `testservice.v1` | `testservice/v1/` | the test service's API: test gate runs started, watched by line and stopped (`service Tests`). The daemon is its only caller, so a daemon deploy never cuts a gate the service runs | daemon, test service |
| `persistentwifi.v1` | `persistentwifi/v1/` | the persistent-wifi service's API: the mode change and the standing watch (`service PersistentWifi`). The daemon is its only caller | daemon, persistent-wifi service |
| `login.v1` | `login/v1/` | the Login service's own API: `service Login` (open, send input, close and the terminal watch, all called by the daemon) and its flow watch (`WatchFlows`, which tells the daemon when an account root's login opens and ends). Imports no core package | daemon, login service |
| `chessboard.v1` | `chessboard/v1/` | the chess board service's API: a feed board's state and its changes, a square click, and the widget bundle's files (`service ChessBoard`). The daemon is its only caller | daemon, chess board service |
| `resourcemanager.v1` | `resourcemanager/v1/` | the Resource Manager service's API, both directions and importing no other package: the process snapshot, the storage prune, the worktree reap and the restart windows (`service ResourceManager`, the daemon its only caller), and the daemon's one host verb for it (`service ResourceManagerHost`, the service its only caller) | daemon, Resource Manager service |
| `workspace.v1` | `workspace/v1/` | a workspace as the daemon identifies it | imported by `agentrepl.v1` and `frontend.v1`; daemon, webapp |
| `repoconfig.v1` | `repoconfig/v1/` | a repository's lifecycle, the whole of `.agent-repl/lifecycle.yaml` | imported by `agentrepl.v1`; daemon |
| `testrun.v1` | `testrun/v1/` | what one test run is asked to run and what it reports | imported by `agentrepl.v1`; daemon, test runner |
| `storeread.v1` | `storeread/v1/` | the daemon's read-only view of the store (invariant I8) | daemon, store |

**What decides membership is who produces a message and where it is routed** —
never what it is about. Subject is a judgment call, which is how a message whose
subject was ambiguous ended up with no home at all.

`conversation.v1` **imports nothing**, which is what makes it shareable: it is
the leaf every other surface depends on. So a shared type lives in the most
upstream package that needs it, and there is no vocabulary package.

`BookkeepingEntry` is `shim`, not `conversation`, and that is the routing
test doing real work: it is produced by the shim, consumed by the daemon, and
STOPS there — a client sees it only after the daemon resolves it into a view.
`ExternalEntry` is `shim` for the same reason, and it does NOT collapse now
that bookkeeping is beside it, because the store persists bookkeeping too.

## `store.v1` import discipline — the daemon gets the external half only

A stored record has two halves. `shim.v1`'s `ExternalEntry` may cross the
shim→daemon wire; `store.v1`'s internal half — which observation plane
produced the record, the store's dedup key, and anything the producer could not
convert — may not.

The internal half is its own PROTO PACKAGE, not merely its own file. That
distinction is the whole enforcement: every file in one proto package generates
into ONE Go package, so an `entry.proto` sitting beside `external.proto` would
put `Plane` and `dedup_key` in the same namespace as everything the daemon
legitimately imports — free for the taking. A separate package is a separate Go
import path and a separate TS module.

**No daemon or webapp source may import `store.v1`.** The producers and the
store import it freely; it is theirs. `make conversation-isolation` (invariant
I7) refuses the import at codegen time, in .go, .ts and .proto form, with prose
deliberately exempt.

The store's `seq` is in neither half. A position is the store's addressing, so it
rides `shim/v1/entry-delivery.proto`, whose `stored`/`live` oneof also
replaces the old `retention` field: a live record has no field to put a position
in, so nothing can advance a resume cursor past a position the store never
assigned.

The gate hangs off `codegen-gate`, which `make go`, `make ts` and `make lint`
all require, so no Makefile route can emit bindings for a tree that has drifted.
It has a self-test (`scripts/test-check-conversation-isolation.sh`, run by the
`proto` suite) that drives the
real script against fixtures in both directions — a gate nobody has watched fail
is not a gate.

## The schema is TREATED as vendor-agnostic

No consumer may special-case a vendor, and new code is written against the
schema as if any vendor's shim could produce it. `conversation.v1` makes that
structural rather than aspirational.

**Remediation strategy for adding a new vendor (e.g. codex):** when a new
vendor's reality does not fit the schema, RESOLVE the incongruity by revising
the API — a breaking schema change is the expected and acceptable remedy (no
downstream customers exist), and it raises the package version (see "A package
version goes up only for a breaking change"). Do not bolt vendor-specific side-channels onto
the protocol. Breaking changes require explicit user approval first (see the
repo-root AGENTS.md wire-protocol rule).

## A package version goes up only for a breaking change

Owner ruling, 2026-10-01. A package's version (the `v1` in `frontend.v1`) goes
up for EVERY breaking change and ONLY for one:

- Breaking: a field's type or meaning changed, a tag reused, a message or arm
  removed without `reserved`, anything an older peer would misread.
- Not breaking, so the version stays: a new message, field or oneof arm, and a
  field retired with `reserved`. These are frequent and are hot reloaded.
- A version change is never hot reloaded: a deploy that finds one is blocked,
  and the footer asks for a full Emacs restart.
- The daemon database follows the same rule with its `wsm schema version`
  (`AGENTS.md`).

## Which package does a new message go in?

Ask **who produces it, and where is it routed** — the routing test from the
surface table above. It has one answer per message and is decidable by
inspection, which "what is it about" is not.

Worked example, spelled out in full in `agent-shim/AGENTS.md`: the daemon-held
prompt queue is entirely `frontend.v1`. `QueueView` describes a prompt the
daemon is holding back, which no vendor ever saw; the queue commands are a
user-facing representation of an interject, whose MECHANISM (`Interrupt` then
`SubmitPrompt`) is what actually crosses the shim wire, and those are
`shim.v1`.

Second worked example: `QueryLifecycle` is ABOUT the SDK query object rather
than about the conversation, which left it homeless under a subject test. It is
produced by the shim and routed to the daemon, so it is `shim.v1`, and there
is nothing further to decide.

## An auxiliary service's protos are its own, and import no core package

Owner ruling, 2026-11-27. An auxiliary service (one the platform's service
manager runs beside the daemon, such as the persistent-wifi service or the
test service) has ONE proto package of its own, and that package is the whole
of what the service and the daemon say to each other:

- It holds BOTH directions: the service's own `service`, which the daemon
  calls, and, when the service must call the daemon (to prompt, create or
  close a workspace), a host `service` in the same package that the daemon
  serves to that service alone. A service never calls the agent API in
  `agentrepl.v1`.
- It imports no core package (`conversation.v1`, `frontend.v1`,
  `agentrepl.v1`, `shim.v1`, `state.v1`, `workspace.v1`, `repoconfig.v1`,
  `testrun.v1`) and no other service's package. A field a service needs that
  a core message already has is spelled again in the service's own message.
- The daemon is a PASSTHROUGH for a feature a service owns: it holds no
  business logic for it, exposes the feature's public API in the core
  protos, translates each request and answer one to one into the service's
  own messages, and forwards it. Each translation has a unit test in the
  daemon.
- The mirrored messages are deliberate. They stop a change to a core proto
  at the daemon, so the service does not rebuild, retest or redeploy for it,
  and they are never a consolidation candidate.
- A request a service makes to the daemon that changes state carries an id
  the service made, which the daemon stores in the same transaction as the
  change, so a request repeated after a daemon restart acts once.

Why frontends never import a service's package is the repository
`AGENTS.md`'s "Frontends connect only to the daemon; auxiliary services sit
behind it". The persistent-wifi package does not keep this contract yet: it
carries `agentrepl.v1`'s messages whole.

## Codegen

`make` generates Go (`gen/go`, consumed by `daemon/`,
`agent-shim/shim-store/`, `agent-shim/claude/shim-sidecar/`) and TS
(`gen/ts`, consumed by `agent-shim/claude/shim/`, `webapp/`). `make lint`
syntax-checks without emitting. The structural invariants protoc cannot see
(below) are enforced by `codegen-gate`, a prerequisite of `go`, `ts`, and
`lint` alike.

Dependencies: protoc, protoc-gen-go, protoc-gen-connect-go,
@bufbuild/protoc-gen-es.

### Hand-written Go helpers (`helpers/go`)

`gen/go` is generated output only (`make clean` deletes it), so Go helpers
over the generated types that more than one module needs live in their own
module, `helpers/go` (`agentrepl/protohelpers`), which every consumer requires
and replaces by path exactly as it does `agentrepl/proto`.

- `rosterwalk` is THE ONE WALK over a `frontend.v1.WorkspaceRoster`'s rows:
  `FlattenRows` (a rows region, children depth-first) and `AllRows` (every
  grouping). The daemon and the sidecar both read the roster through it, and
  its test fails if any Go file in agent-repl walks `RosterRow.children` by
  hand, which is how the merge-queue verb once missed every child workspace.
- It sits under `proto/`, so the deploy staleness pathspec that already covers
  the proto tree covers it too; `bin/build-frontend.sh` checks it is present.

### Generator version pins

Every generator that touches the committed `gen/` tree is pinned to an exact
version (`package.json` for `protoc-gen-es`; `proto/Makefile` for
`PROTOC_GEN_GO_VERSION` and
`PROTOC_GEN_CONNECT_GO_VERSION`), because an unpinned fetch (`npx` without a
version, or whatever happens to be on `PATH`) regenerates the whole tree the
moment a new release ships, unrelated to the change actually being made. That
is exactly what happened the first time this was left unpinned: an unpinned
`npx @bufbuild/protoc-gen-es` picked up a new release mid-task and rewrote 107
files' generated-by headers with no schema change behind it.

`@bufbuild/protoc-gen-es` is a proto-local dev dependency installed by
`npm ci`, and the Makefile invokes `./node_modules/.bin/protoc-gen-es`
directly. `protoc-gen-go` and
`protoc-gen-connect-go` are plain Go binaries resolved off `PATH` instead, so
there is no per-invocation pin site for them. Install the exact pinned
versions with:

```
go install google.golang.org/protobuf/cmd/protoc-gen-go@v<PROTOC_GEN_GO_VERSION>
go install connectrpc.com/connect/cmd/protoc-gen-connect-go@v<PROTOC_GEN_CONNECT_GO_VERSION>
```

(substituting the versions currently pinned in `proto/Makefile`).

`make lint` runs `check-gen-version`, which fails with a clear message when
the `@generated by protoc-gen-es vX.Y.Z` headers under `gen/ts` or the
`protoc-gen-go vX.Y.Z` headers under `gen/go` disagree with the pinned
versions. `protoc-gen-connect-go` emits no version header, so it cannot be
gated the same way. `check-generated`'s byte-for-byte diff of a fresh regen
against the committed tree is what catches drift from that generator instead.

**Upgrade procedure**, for any of the three generators: update its exact pin;
for `protoc-gen-es`, update the dev dependency and lockfile; install the Go generator when applicable;
run `make all` to regenerate; and commit the version bump together with the
regenerated `gen/` tree in a single commit. Never let the pin and generated
bytes land separately.

## Enforced structural invariants

**I7 — shim-side isolation.** `store.v1` is the half of a stored record that
never crosses the shim wire. `check-conversation-isolation.sh` enforces it as a
`codegen-gate` target, which `make go`, `make ts`, and `make lint` all require —
so every Makefile route to bindings refuses a drifted tree instead of emitting
for the coupling and leaving the refusal to review. Prose is unconstrained:
comments are stripped before matching, because naming the forbidden package in
the comments of the code that must not use it is how the invariant is taught, and
a gate that punished the documentation would be deleted in a week.
`test-check-conversation-isolation.sh` (run by `make validate`) drives the real
script against fixture trees in both directions — a gate nobody has watched fail
is not a gate.

The same gate also refuses a daemon or webapp import of
`proto/helpers/go/storewrite`, the store's write validation, which imports
`store.v1` and so would reach the write batch without naming it.

**I8 — the daemon's view of the store is read-only.** `storeread.v1` is the
one package the daemon reads the store through (owner ruling, 2026-10-27: the
daemon's relationship with the store is, and remains, read-only). Its files
may import `conversation/v1` and `storeread/v1`, nothing else, so no storage
type and no write request can reach the daemon through it, and it declares no
write verb. `check-conversation-isolation.sh` enforces it in the same
`codegen-gate` pass, with self-test rows for a `store.v1` import, any other
import, and the package going missing. The store serves the package on a
socket of its own from a handler that can only read (agent-shim/shim-store
AGENTS.md).

New structural gates hang off `codegen-gate`, so they inherit that coverage
without each having to be wired into every emitting target.

## Validation and coverage

For every `.proto` or `gen/` change, run the `proto` suite through the daemon
(`agent-repld test run -suite proto`), plus the tests of every consumer the
change touches. The suite runs `scripts/test-validate.sh`, which runs `make
validate`: it lints, regenerates, and rejects stale committed or untracked
stubs. It must pass. Generated `gen/go` and `gen/ts` files are contract artifacts,
never coverage subjects or threshold inputs; coverage applies only to
handwritten downstream Go and TypeScript source.

## Performance lessons (living document)

THIS SECTION IS A LIVING DOCUMENT. Whenever an important performance lesson
about the protos and their generated code is found -- at runtime or in its tests -- add or update an entry
here: what was slow or heavy, the evidence with numbers and the date, the fix
and its commit (or the open item). Test-performance lessons also go into the
`/agent-repl-tests` skill; runtime profiling and the perf-sensitive list live in
`/agent-repl-profile`.

- protobuf-es re-walks every booted dependency's closure for each file it boots; the build-time registry guard (proto/ts/registry-guard.mjs, 2ab3f843f) cut the shim's start from ~108ms to ~70ms and the webapp's 153-file boot from 0.20s to 0.13s of CPU.
