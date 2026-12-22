# agent-shim/vendor-holder/

`vendor-holder` HOLDS one vendor child (the `claude` process a shim drives
through the agent SDK) so the shim can be replaced by a new build without
ending the child, its running turn, or its detached work (background
subagents, shells, monitors).

## It is extremely lightweight on purpose

THIS IS THE COMPONENT'S WHOLE DESIGN, AND EVERY CHANGE IS HELD TO IT.

The holder is the one process whose own replacement still ends live work: the
vendor child is its child, so a holder that must be replaced takes its session
down with it. A shim can be swapped under live work only because the holder
underneath it never needs to be. So the holder must almost never change, and
the way to make something almost never change is to make it do almost
nothing:

- It speaks NO protocol of its own and parses no byte it carries. The bytes
  between the child and the shim are the SDK's own stream-json, unchanged.
- It knows nothing about the SDK, the shim, the session, or the daemon.
- It has no abstractions: one `main.go`, one event loop.
- Anything that CAN live in the shim lives in the shim, because the shim can
  be replaced under live work and this cannot.

A proposed change that adds a feature here is the wrong change: put it in the
shim. A change here is a bug fix, and it ships knowing every session running
on the old holder keeps the old holder until its vendor child ends.

## What it does, all of it

`vendor-holder --socket PATH --exit-file PATH --stderr PATH --detach-bound DURATION [--log PATH] -- COMMAND [ARGS...]`

| channel | meaning |
| --- | --- |
| argv | the socket to listen on, the files below, the detach bound, then the child's command |
| cwd, env | inherited, and passed to the child as they are |
| stdout | the one line `ready <child pid>` once the socket listens and the child runs; nothing else, ever |
| the socket | ONE client at a time; the child's stdin and stdout, byte for byte |
| `--stderr` | the child's stderr, appended (the child writes the file itself; the holder copies nothing) |
| `--exit-file` | `{"code":N}` or `{"signal":N}`, written atomically when the child has exited, BEFORE the client's connection closes |
| `--log` | the holder's own records (`recordlog`, runtime `vendor-holder`) |
| SIGUSR1 | DETACH the client |
| SIGTERM, SIGINT, SIGHUP, SIGQUIT | forwarded to the child |
| exit 0 | the child ended and its exit is written; 1 anything failed; 2 the arguments were wrong |

The rules, each one load-bearing:

- **One client at a time.** A second connection while one is attached is
  closed at once (ERROR): one writer on the child's stdin. The one exception is
  the next client of a detach: it may connect before the holder has read the
  last client's close, so it waits for that close and is then attached.
- **No client, no reading.** With no client attached the holder stops reading
  the child's stdout, so the pipe fills and the child STALLS on its next
  write. Nothing is buffered beyond one 64KB chunk in hand, and nothing is
  lost. Grounded 2026-11-30 against claude 2.1.311 (and 60s without a client
  again 2026-12-21 against 2.1.354, nothing lost): a child detached for 60s
  mid-turn held its memory flat (294MB to 309MB) and resumed the turn the
  moment the next client read.
- **The client closing its end ends the child's stdin.** That is exactly how
  the child ended before the holder existed, so a shim that exits, crashes or
  closes its query ends its session as it always did.
- **SIGUSR1 detaches instead.** The holder stops sending the child's stdout to
  the client and ends that direction of the connection, so the client reads
  to EOF and holds every byte the holder ever gave it. The holder keeps
  copying what the client still writes until the client closes, so a reply the
  client owes the child still arrives, and then leaves the child's stdin OPEN
  for the next client. The ORDER is structural: the holder ends the client's
  stdout only after it took the detach, and a client closes only after that
  EOF, so a close is never read as a session's end mid-detach.
- **Never without a client for longer than `--detach-bound`.** From the start
  until the first client attaches, and from every detach until the next
  attach, the bound runs; when it fires (ERROR) the child's stdin is closed and
  its output discarded, so an abandoned child ends rather than stalls forever.
- **A bound-free exit path.** When the child's stdout ends, the holder waits
  for the child, writes the exit file, closes the client and exits.

The shim puts the holder in a process group of its own, with the child in it,
so a signal to the shim's group never reaches the child, and a SIGKILL to the
holder's group ends both.

## Why the vendor accepts a second client

Grounded 2026-11-30 against claude 2.1.311 (SDK 0.3.311) and again 2026-12-21
against claude 2.1.354 (SDK 0.3.354), driving one child from two SDK queries in
turn:

- A second `initialize` is answered `success`, and the conversation continues.
- Hooks and in-process MCP servers re-register: each hook fires once, and calls
  reach the new client.
- A client attached mid-turn receives the rest of the turn, the background
  task's notification included.
- The `initialize` answer carries `pending_permission_requests`,
  `pending_user_dialog_requests` and `session_state`, so an ask the old client
  read and never answered is put to the new one. The SDK declares this a
  feature: "a client joining an already-initialized session learns about
  in-flight prompts" (`sdk.d.ts`).

## Where the binary lives

`bin/build-frontend.sh vendor-holder` builds it to `~/.cache/agent-repl/bin/vendor-holder`.

## Tests

Tests run through the daemon, naming only the tests the change added or changed (`agent-repld test run -go agent-shim/vendor-holder`); the `agent-repl-tests` skill says how, and the full suite is the merge queue's gate.

The suite re-executes its own test binary as the child (`TestMain` honors
`VENDOR_HOLDER_TEST_CHILD`), so it drives a REAL child over a REAL socket and
pipes, with signals handed to `run` on a channel. It synchronizes on the ready
line, on EOF and on the holder's own records, never on a clock.
