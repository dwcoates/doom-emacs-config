;;; config.el --- claude repl for doom emacs -*- lexical-binding: t; -*-

;; Version: 0.1.0

;;; Commentary:
;; Main loader for the agent-repl module. Sub-files are loaded in
;; dependency order; Elisp's call-time function resolution means
;; forward references between defuns are safe.

;;; Code:

;;;; ---- Bootstrap-phase emission ----
;;
;; config.el is the one file that cannot lean on core.el's log-severity
;; ladder (`agent-repl--info' / `agent-repl--warn'): it runs BEFORE core.el
;; is loaded, and it is also the code that REPORTS core.el failing to load.
;; So it carries its own bootstrap-phase stand-ins:
;;
;;   `--boot-info'  quiet notice  -> *Messages* only, never the echo area
;;   `--boot-warn'  warning       -> loud ONLY when core.el is absent (below)
;;
;; Once core.el has loaded, both helpers delegate to the real ladder, so
;; lines emitted after that point still reach the log FILE.  Post-core,
;; `agent-repl--warn' is the QUIET sink — the modeline is reserved for
;; genuine fatal `error's alone — so a delegated boot-warning does NOT flash
;; in the modeline.  Before core.el exists, though, the ladder is undefined
;; and `--boot-warn' degrades to a bare `message' that DOES reach the echo
;; area, on purpose: a failure to load core.el breaks the whole logging
;; system, which is exactly the genuine fatal condition the user must see.

(defvar agent-repl--global-log-scope)

;; Every log call is a log-site macro (lisp/log-site.el), and every form
;; below this one is expanded as it loads, so log-site.el is loaded HERE,
;; by hand, before the first of them.  It is pure definitions (no state, no
;; logging), and it loads again as the first module below so the elisp build
;; records it like every other source.
(eval-and-compile
  ;; The source by its full name, with no suffix search (NOSUFFIX): a
  ;; stray log-site.elc beside it is never loaded in its place, as for
  ;; every module below (`agent-repl--load-module').
  (load (expand-file-name "lisp/log-site.el"
                          (file-name-directory
                           (or load-file-name buffer-file-name
                               (bound-and-true-p byte-compile-current-file))))
        nil 'nomessage t))

(defun agent-repl--boot-emit (warn message)
  "Emit log MESSAGE, (SITE . VALUES), as a bootstrap notice or, with WARN, warning.
Delegates to the ladder's emitters once core.el has defined the record
builder.  Before then, a notice falls back to a `message' quieted with
`inhibit-message', so the line still lands in *Messages* but never flashes
in the echo area, and a warning to a bare `message' that DOES reach it:
core.el is the one module whose load failure leaves the ladder undefined,
and a broken logging system is a genuine fatal condition the user must see
immediately."
  (if (fboundp 'agent-repl--emit-log-record)
      (apply (if warn #'agent-repl--emit-warn #'agent-repl--emit-info)
             agent-repl--global-log-scope message)
    (let ((text (agent-repl-log-site-render (car message) (cdr message))))
      (if warn
          (message "[agent-repl] WARNING: %s" text)
        (let ((inhibit-message t))
          (message "[agent-repl] %s" text))))))

(defmacro agent-repl--boot-info (template &rest named)
  "Emit a bootstrap-phase notice of TEMPLATE and NAMED to the QUIET sink.
A log-site macro like `agent-repl--info' (TEMPLATE a literal with {name}
placeholders, NAMED their :name VALUE pairs; logging-contract.md \"Log
sites\"), delivered through `agent-repl--boot-emit'."
  `(agent-repl--boot-emit nil (agent-repl--log-msg ,template ,@named)))

(defmacro agent-repl--boot-warn (template &rest named)
  "Emit a bootstrap-phase WARNING of TEMPLATE and NAMED.
A log-site macro like `agent-repl--warn', delivered through
`agent-repl--boot-emit': quiet once core.el is loaded, loud before."
  `(agent-repl--boot-emit t (agent-repl--log-msg ,template ,@named)))

(agent-repl--boot-info "Loading Agent-Repl package...")

(defvar agent-repl--config-file
  (or load-file-name buffer-file-name)
  "Absolute path to this config.el, captured at load time for reloading.")

(defvar agent-repl--load-errors nil
  "List of (FILE . ERROR) pairs for sub-files that failed to load.")

;; Reset the accumulator on every load — `defvar' only initializes once,
;; so without this `M-x doom/reload' would re-report stale errors from a
;; prior failed load even after the next load succeeded, masking actual
;; status.
(setq agent-repl--load-errors nil)

;; ---- The elisp build this Emacs loaded ----
;;
;; Every process reports its build when it connects, and Emacs's is the
;; content hash of the elisp it LOADED (WatchDaemonEmacs.elisp_build).  The
;; loader records, in load order, each module's name and the SHA-256 of the
;; `lisp/<module>.el' bytes it loaded; `lisp/elisp-build.el' turns that list
;; into the build by the proto's algorithm.  The list is RESET on every load
;; of this file, exactly like `agent-repl--load-errors', so a reload reports
;; what the reload loaded rather than an accumulation of every load since
;; startup.

(defvar agent-repl--elisp-module-builds nil
  "The elisp this Emacs loaded, as ((MODULE . SHA256) ...) in load order.
MODULE is the name `agent-repl--load-module' was given (\"core\"), and
SHA256 the lowercase hex SHA-256 of the bytes of `lisp/MODULE.el' as they
were when it was loaded.  A module whose file is absent records nothing.")

(setq agent-repl--elisp-module-builds nil)

(defun agent-repl--elisp-module-file (root module)
  "Return the absolute path of MODULE's source, `lisp/MODULE.el' under ROOT.
Always the `.el' source, even where a `.elc' exists: the build is the
content hash of the source, which is what the daemon hashes too."
  (expand-file-name (concat "lisp/" module ".el") root))

(defun agent-repl--elisp-file-sha256 (file)
  "Return the lowercase hex SHA-256 of FILE's bytes, or nil when FILE is absent.
The file is read LITERALLY into a unibyte buffer, so the digest is of the
bytes on disk — no decoding, no end-of-line conversion — which is what the
daemon's Go side hashes from the checkout."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun agent-repl--elisp-record-module-build (root module)
  "Record MODULE's source under ROOT in `agent-repl--elisp-module-builds'.
Appends (MODULE . SHA256) so the list stays in load order.  An absent file
records nothing: it contributes no line to the build, and its load fails
and is reported on the loader's own path."
  (let ((sha (agent-repl--elisp-file-sha256 (agent-repl--elisp-module-file root module))))
    (if sha
        (setq agent-repl--elisp-module-builds
              (append agent-repl--elisp-module-builds (list (cons module sha))))
      (agent-repl--boot-info "elisp-build: {module}.el is absent under {root}; it records nothing"
                             :module module :root root))))

(defmacro agent-repl--load-module (file)
  "Load FILE with `load', recording any error for collective reporting.
Before loading, FILE's source bytes are recorded in
`agent-repl--elisp-module-builds' (the build this Emacs reports).
FILE names a module source WITHOUT its `lisp/' prefix and `.el' suffix:
every source lives in `lisp/' beside this file, while config.el itself
stays at the module root because that is the path Doom's module loader
resolves.
THE SOURCE IS LOADED BY ITS FULL NAME, with no suffix search: `load' given
a name without a suffix prefers a `.elc' beside the `.el', so a stray
compiled file (one a byte-compile left in `lisp/') would be loaded in the
source's place, its log sites expanded at compile time rather than at
load, and the running Emacs would not be the source it reports (the ert
log-site scan caught exactly that, 2026-12-05).  Loading `lisp/FILE.el'
with NOSUFFIX makes that shadowing impossible.
The per-file success line is background chatter and goes to the quiet sink
via `agent-repl--boot-info'; a load FAILURE is loud, via
`agent-repl--boot-warn'.  Both use the bootstrap helpers rather than the
core.el ladder directly because the very first expansion of this macro is
what loads core.el.
`load' rather than Doom's `load!': `doom-load' re-signals a load error
only when the file's truename lies under one of Doom's directories and
otherwise returns nil, so a module mounted through a symlink from
elsewhere (the e2e sandbox's) would fail its load silently, logged as
loaded."
  `(condition-case err
       (let ((root (file-name-directory (or load-file-name buffer-file-name))))
         (agent-repl--elisp-record-module-build root ,file)
         (load (agent-repl--elisp-module-file root ,file) nil 'nomessage t)
         (agent-repl--module-loaded ,file))
     (error
      (push (cons ,file err) agent-repl--load-errors)
      (agent-repl--module-load-failed ,file err))))

(defun agent-repl--module-loaded (module)
  "Record that MODULE loaded.  One site for every module's load line."
  (agent-repl--boot-info "{module}.el loaded." :module module))

(defun agent-repl--module-load-failed (module err)
  "Record that MODULE failed to load with ERR.  One site for every module."
  (agent-repl--boot-warn "FAILED to load {module}.el: {error}"
                         :module module :error (prin1-to-string err)))

(defun agent-repl--early-git-string (&rest args)
  "Run `git ARGS' synchronously and return its trimmed stdout.
Returns the empty string on non-zero exit — the early callers need a
tolerant probe, not a hard fail, mirroring the
`agent-repl--git-string-quiet' contract.

This IS the external-boundary wrapper for the pre-`core.el' code path.
Defined locally because it runs at module-loader top level — BEFORE
`core.el' loads and the regular `agent-repl--git-*' family becomes
available.  Same role, separately defined.  Registered in
`agent-repl--external-boundary-functions' (core.el) so the
test-time runtime guards see it and tests cannot accidentally shell
out to real `git'."
  (with-temp-buffer
    (agent-repl--boot-info "early-git-string: invoking args={args}" :args (prin1-to-string args))
    (let* ((exit-code (apply #'call-process "git" nil t nil args)) ;; ALLOW-EXTERNAL-BOUNDARY
           (stdout (string-trim (buffer-string)))
           (success-p (zerop exit-code)))
      (agent-repl--boot-info
       "early-git-string: args={args} exit={exit} success={success} stdout={stdout}"
       :args (prin1-to-string args) :exit exit-code :success success-p :stdout (prin1-to-string stdout))
      (if success-p stdout ""))))

;; ---- Loaded-version SHA ----
;;
;; `agent-repl--version' caches the git SHA of the doom config that this
;; module was loaded from.  It is INVALIDATED via `setq' (NOT `defvar') on
;; every load below, so `M-x doom/reload' recomputes it from the freshly
;; checked-out worktree instead of keeping the value captured at first
;; startup, and it is COMPUTED lazily on first use so no startup pays a
;; synchronous `git rev-parse' before the frame appears.
;; `agent-repl-version' surfaces it interactively.

(defvar agent-repl--version nil
  "Git SHA of the doom config this agent-repl module was last loaded from.
Invalidated on every load (including `M-x doom/reload') by the `setq'
below, so it always reflects the version actually running rather than a
stale first-startup value.  nil when the SHA has not been computed yet,
or could not be determined.")

(defvar agent-repl--version-computed nil
  "Non-nil once this load has tried to compute `agent-repl--version'.
Distinguishes \"not asked yet\" from \"asked, and git had no answer\", so a
repo that cannot resolve a SHA is not re-probed on every call.")

(defun agent-repl--compute-version ()
  "Return the git SHA of the doom repo this module was loaded from, or nil.
Resolves the repo from `agent-repl--config-file's directory so a linked
worktree reports its own checked-out SHA rather than the primary
worktree's.  Returns nil when the config-file path is unknown or git
cannot resolve a SHA (for example outside a repository).

Uses the early-boundary `agent-repl--early-git-string' wrapper so this
helper has no dependency on `core.el' having loaded — it runs at the
config-loader top level, before `core.el' has loaded."
  (when agent-repl--config-file
    (let ((sha (agent-repl--early-git-string
                "-C" (file-name-directory agent-repl--config-file)
                "rev-parse" "HEAD")))
      (and (not (string-empty-p sha)) sha))))

;; INVALIDATE on every load so a reload picks up the new SHA — but do NOT
;; compute it here.  This runs at module-load time, which on startup is
;; before the first frame is painted, and `git rev-parse' is a synchronous
;; subprocess: the SHA is wanted by an interactive command and nothing
;; else, so it is computed on first use instead.
(setq agent-repl--version nil
      agent-repl--version-computed nil)

(defun agent-repl--version-string ()
  "Return the loaded config's git SHA, computing it once per load.
LAZY BY DESIGN: the git probe is a synchronous subprocess, and paying it
at load time cost every startup a `git rev-parse' before the frame
appeared."
  (unless agent-repl--version-computed
    (setq agent-repl--version-computed t
          agent-repl--version (agent-repl--compute-version))
    (agent-repl--boot-info "version: computed config-file={config_file} sha={sha}"
                           :config_file (prin1-to-string agent-repl--config-file) :sha (prin1-to-string agent-repl--version)))
  agent-repl--version)

(defun agent-repl-version ()
  "Display the git SHA of the loaded doom config in the echo area.
Computes the SHA on first use (and caches it for the rest of this load),
returning the SHA string (or the sentinel \"unknown\" when undetermined)."
  (interactive)
  (let ((version (or (agent-repl--version-string) "unknown")))
    (agent-repl--log '(:agent-repl-central "the loaded module version is process-wide")
                     "version command: cached-sha={cached_sha} display={display}"
                     :cached_sha (prin1-to-string agent-repl--version) :display (prin1-to-string version))
    (message "agent-repl version: %s" version)
    version))

(agent-repl--load-module "log-site")
(agent-repl--load-module "core")
;; WHY: stall-culprit.el times every timer, command and daemon connection
;; handler the command loop runs, so stall.el can name what held the loop.
;; It needs only core.el's clock, and loads before connect.el, whose
;; connection handlers it wraps.
(agent-repl--load-module "stall-culprit")
;; WHY: the wire-*.el codec is the protojson layer every agentrepl.v1 caller
;; sits on, so it loads directly after core.el — its only dependency is
;; core.el's logging ladder — and before anything that speaks to the daemon.
;; Order within the group is the dependency order: wire-common.el carries the
;; error, the shared primitives and the leaf vocabularies the other three
;; build on; wire-verbs.el is the workspace and daemon-admin verbs.
(agent-repl--load-module "wire-common")
(agent-repl--load-module "wire-host")
(agent-repl--load-module "wire-roster")
(agent-repl--load-module "wire-verbs")
(agent-repl--load-module "wire-chat")
;; WHY: connect.el is the Connect-over-HTTP/1.1 transport every daemon
;; exchange rides.  It loads right after the codec, whose error it never
;; needs but whose consumers all sit above it, and before any consumer of
;; the daemon.
(agent-repl--load-module "connect")
;; WHY: rpc.el is the one function per `agentrepl.v1' rpc Emacs calls, and
;; every daemon-facing module calls it rather than the transport directly.
;; It sits above both the codec it encodes through and the transport it
;; sends over.
(agent-repl--load-module "rpc")
;; WHY: popup.el is the ONE shared popup subroutine (it takes the view's
;; window, and `q' closes it and puts the view back); notes.el, commands.el, daemon.el,
;; verbs.el and the host stream's `open_in_editor' arm all call it, so it
;; loads above all of them.  It depends on core.el's logging ladder and
;; nothing else.
(agent-repl--load-module "popup")
;; WHY: daemon-link.el owns the daemon connection's whole life — discovery,
;; the one WatchDaemon stream, the reconnect loop and the blue-green
;; handover — and publishes the hooks every daemon-facing module hangs off.
;; It needs core.el, connect.el and rpc.el and nothing else, so it loads
;; immediately after the transport and before its first consumer.
(agent-repl--load-module "daemon-link")
;; latency-report.el is the one path Emacs's measurements take to the
;; daemon's metrics; startup.el, stall.el and elisp-build.el queue into it.
(agent-repl--load-module "latency-report")
;; stale-sink.el asks the daemon whether a registered workspace whose
;; directory is gone is still open, and warns only then.
(agent-repl--load-module "stale-sink")
;; heap-census.el measures what holds the editor's heap on an idle timer; it
;; needs only core.el's logging ladder.
(agent-repl--load-module "heap-census")
;; WHY: mutation-progress.el is the correlation seat the daemon-link's push
;; dispatch hands workspace-mutation progress to, and the create verb registers
;; its callbacks with; it needs only core.el, so it loads beside daemon-link.
(agent-repl--load-module "mutation-progress")
;; WHY: elisp-build.el answers the elisp build every WatchDaemon reports and
;; carries out a deploy's pushed `reload_elisp'.  daemon-link.el dispatches
;; that push to it and rpc.el asks it for the build, both at call time; its
;; own needs are core.el's logging ladder and heartbeat assertion.
(agent-repl--load-module "elisp-build")
(agent-repl--load-module "bytecode")
;; WHY: workspace.el owns `agent-repl--workspaces' and the hash
;; accessors that nearly every other module uses.  Must load right
;; after core.el (which provides the logging primitives workspace.el
;; calls) and before everything else.
(agent-repl--load-module "workspace")
;; WHY: host.el is the agentrepl.v1 HOST section (register / select /
;; WatchHostWorkspace / adopt).  It registers on daemon-link.el's up/down
;; hooks AND on workspace.el's perspective-activation boundary at load
;; time, so it loads after BOTH.  The W2-B surfaces it calls (the tab
;; blink, the webview reload, the editor popup) resolve at call time, long
;; after every module is loaded.
;; WHY: evaluate.el is the editor's one evaluation handler, which host.el's
;; `evaluate' push arm calls at push time.  It needs nothing but Emacs itself.
(agent-repl--load-module "evaluate")
(agent-repl--load-module "host")
;; WHY: verbs.el is the workspace and daemon-admin verbs as thin wrappers.
;; It sits directly on rpc.el, host.el (for the ref and the per-workspace
;; connection) and daemon-link.el (for the primary connection), all loaded
;; above.  The roster it reads for its open/create pickers and the tab
;; teardown it calls on a close resolve at call time, long after every
;; module is loaded.
(agent-repl--load-module "verbs")
;; WHY: persistent-wifi.el is the machine's persistent wifi mode: the
;; standing daemon-link.el hands it from WatchDaemon, and the toggle verb.
;; It sends through verbs.el's dispatcher, so it loads right after it.
(agent-repl--load-module "persistent-wifi")
;; WHY: roster.el is the WatchWorkspaceRoster consumer — the one source of
;; Emacs's tabs, their order and their paint.  It sits above rpc.el (it
;; subscribes through it) and calls workspace.el and status.el at runtime
;; only, so it may load before either.
;; It loads after host.el so the host accessors and hooks it reacts through
;; are defined before its own hook registrations run.
(agent-repl--load-module "roster")
;; WHY: open-tabs.el asks the daemon to open every workspace roster.el
;; reconciles, and holds each tab until it is answered open.  roster.el calls
;; it at runtime only.  startup.el is Doom's one-time setup its first open
;; arms.
(agent-repl--load-module "startup")
(agent-repl--load-module "open-tabs")
;; Chat threads: the new-thread prompt, and opening a thread (roster.el opens
;; each thread's workspace off the tab bar).
(agent-repl--load-module "threads")
;; WHY: frontends.el defines the presentation-frontend registry that
;; frontend.el (gui) registers into at load time.
(agent-repl--load-module "frontends")
(agent-repl--load-module "notifications")
(agent-repl--load-module "history")
(agent-repl--load-module "status")
;; WHY: frame-border.el is the one owner of a frame's internal border, which
;; titlebar.el and dividers.el, both loaded below, each record their state
;; with.  It logs through core.el, and syncs every frame at load.
(agent-repl--load-module "frame-border")
;; WHY: titlebar.el colors the title bar while Emacs is unfocused.  Its
;; orange is status.el's render-colors value, read at load, and it rides
;; notifications.el's focus hook, both loaded above.
(agent-repl--load-module "titlebar")
(agent-repl--load-module "autosave")
(agent-repl--load-module "stall")
;; WHY: input-help.el is the composer's header line of help buttons, which
;; `agent-repl-input-mode' (input.el, next) installs.  Each button's popup
;; reads its keys from the composer's keymaps only when clicked, and shows
;; them through popup.el, loaded above.
(agent-repl--load-module "input-help")
(agent-repl--load-module "input")
;; The composer's spellcheck (flyspell + hunspell); panels.el turns it on
;; for every composer it creates.
(agent-repl--load-module "spell")
;; WHY: completion-match.el is the one test both composer completions
;; (command-completion.el and workspace-completion.el, below) answer by: a
;; completion offers itself only when its own table's styles match.
(agent-repl--load-module "completion-match")
;; WHY: sigil-word.el is the one shape of a composer word that opens with a
;; sigil -- its bounds and the table completing the text after the sigil --
;; shared by command-completion.el (`/') and slack-channel-completion.el
;; (`#'), below.  It builds its table through completion-match.el, above.
(agent-repl--load-module "sigil-word")
;; WHY: completion-order.el is the one order both composer completions offer
;; their candidates in: taken before, then mentioned by the composer's own
;; workspace (host.el's record), then the rest.
(agent-repl--load-module "completion-order")
;; WHY: composer-mark.el owns the composer's one purple face for a known word
;; and the shape every kind of mark takes; command-completion.el and
;; workspace-completion.el, below, both mark through it.
(agent-repl--load-module "composer-mark")
;; WHY: command-completion.el is the composer's slash-command completion
;; (`agent-repl-input-mode' installs its capf).  It asks the daemon through
;; rpc.el and resolves the workspace's ref and connection through host.el,
;; both loaded above.
(agent-repl--load-module "command-completion")
;; WHY: slack-channel-completion.el is the composer's `#' Slack-channel
;; completion (`agent-repl-input-mode' installs its capf).  It asks the
;; daemon through rpc.el and finds its word through sigil-word.el, both
;; loaded above.
(agent-repl--load-module "slack-channel-completion")
;; WHY: prompt-entries.el marks a prompt's entries in the composer
;; (panels.el enables it on every composer); it reads the module root from
;; core.el and logs through it, both loaded above.
(agent-repl--load-module "prompt-entries")
;; WHY: workspace-completion.el is the composer's workspace-name completion
;; (`agent-repl-input-mode' installs its capf).  It reads the open workspaces
;; out of roster.el, loaded above.
(agent-repl--load-module "workspace-completion")
;; WHY: clipboard-image.el binds `agent-repl-attach-clipboard-image' into
;; `agent-repl-input-mode-map' (input.el) and writes captured images under
;; the workspace dir via `agent-repl--ws-dir' (status.el) -- both already
;; loaded above.  Named `clipboard-image', NOT `image', so its `provide'
;; never shadows Emacs's built-in `image' feature.
(agent-repl--load-module "clipboard-image")
;; WHY: kill-ring-picker.el reads clipboard-image.el's image marker, loaded
;; above.
(agent-repl--load-module "kill-ring-picker")
;; WHY: held-edit.el turns the composer's send into a held-prompt edit's
;; commit and its discard into the edit's cancel; it reads input.el's
;; composer and clipboard-image.el's marker, both loaded above, and hooks
;; the host view's update (host.el, above).
(agent-repl--load-module "held-edit")
(agent-repl--load-module "commands")
;; The recency walk's reach, which the sidebar draws as its rows' gutters:
;; it counts presses with commands.el's ring walk.
(agent-repl--load-module "recency-reach")
(agent-repl--load-module "session")
(agent-repl--load-module "daemon")
;; The deferred-prompt queue: a prompt the user asked to deliver as its own
;; turn once the running one finishes.  It needs only core.el and workspace.el
;; at load time; its release calls back into the transport from the roster's
;; finish edge, long after every module is loaded.
(agent-repl--load-module "prompt-queue")
;; WHY: held-ingress.el writes a prompt the daemon did not take into the
;; daemon-owned durable ingress and draws the composer's waiting line from
;; it.  It hooks host.el's update (above); input.el and panels.el call it at
;; run time only.
(agent-repl--load-module "held-ingress")
;; WHY: services.el owns the coordinated runtime restart (rebuild, then
;; replace the daemon, whose boot restarts the services).  It needs the
;; daemon/client plus the pushed state stores loaded, because it observes
;; the daemon's identity before changing any process.
(agent-repl--load-module "services")
(agent-repl--load-module "frontend")
;; WHY: webhost.el is the one web view every workspace's page lives in; it
;; creates the host through frontend.el's webview boundary and talks to it
;; through frontend.el's execute-script chokepoint, so it loads after it.
(agent-repl--load-module "webhost")
;; WHY: window-sizes.el stores the sizes the user gave the sidebar and the
;; composer; sidebar-view.el and window.el read them, so it loads before both.
;; WHY: sidebar-view.el is the sidebar's own web view, in a full-height side
;; window; it is made through webhost.el's shared web view shapes, and the
;; host's lifecycle calls it, so it loads right after.
(agent-repl--load-module "window-sizes")
(agent-repl--load-module "sidebar-view")
;; WHY: webview-recovery.el makes every workspace's slot and page ahead of
;; the look through frontend.el's mount and webhost.el's host, so it loads
;; after both.
(agent-repl--load-module "webview-recovery")
;; WHY: page-report.el tells the daemon which pages the web view holds; its
;; reports are sent through host.el's subject verbs, and page-unload.el,
;; frontend.el and host.el call it, so it loads before page-unload.el.
(agent-repl--load-module "page-report")
;; WHY: page-unload.el holds each page by its workspace's status, through
;; frontend.el's detach and webhost.el's host, and decides which pages
;; webview-recovery.el's slots are made with; it loads after both.
(agent-repl--load-module "page-unload")
;; WHY: notes.el owns the per-workspace org notes file, all that survives
;; of tasks.el.  It reads core.el's state-dir resolver, workspace.el's
;; `--ws-current-name' and autosave.el's save-on-kill helper — all loaded
;; above.
(agent-repl--load-module "notes")
;; WHY: profiling.el is Emacs's corner of the runtime profiling session
;; (proto/vocab/profile-session.json); bin/profile-agent-repl.sh calls its
;; reconcile through emacsclient.  It reads only core.el's log ladder.
(agent-repl--load-module "profiling")
(agent-repl--load-module "prompt-summary")
(agent-repl--load-module "window")
;; WHY: dividers.el paints the lines between a frame's windows the panels'
;; color while the frame shows agent-repl.  It asks core.el's panel-buffer
;; and sidebar-view.el's window predicates, and reads input.el's
;; background, all loaded above, and its hook syncs every frame at load.
(agent-repl--load-module "dividers")
;; WHY: minibuffer-ground.el paints the minibuffer and the echo area the
;; composer's color.  It reads input.el's background and calls core.el's
;; buffer-background helper, both loaded above, and paints at load.
(agent-repl--load-module "minibuffer-ground")
;; WHY: vterm-ground.el paints every vterm the webapp feed's color.  It
;; calls core.el's ground helpers, loaded above, and paints at load.
(agent-repl--load-module "vterm-ground")
(agent-repl--load-module "sibling-popup")
(agent-repl--load-module "panels")
;; WHY: open-progress.el shows its placeholder in the SAME main-area window
;; the webview mount claims, so it needs frontend.el's host resolution.  It
;; subscribes to the pushed-state hook at load time; `add-hook' auto-vivifies
;; that variable, so the producer's position above is not load-critical.
(agent-repl--load-module "open-progress")
(agent-repl--load-module "worktree")
;; merge-handlers.el and workspace-create-client.el are DELETED.  Both were
;; written against the removed frontend-state/frontend-uds transport, and
;; both did work that is now the daemon's outright: verbs.el replaces them
;; with thin wrappers over MergeWorkspace and CreateWorkspace.
;; WHY: conversations.el is the `SPC j c' binding over
;; ListWorkspaceTranscripts and BindWorkspaceSession.  It sits on rpc.el,
;; verbs.el (the ref, the connection and the one send dispatcher) and
;; mutation-progress.el (the bind's stages), all loaded above, and it must
;; load before keybindings.el names its command.
(agent-repl--load-module "conversations")
(agent-repl--load-module "keybindings")
(agent-repl--load-module "magit")
;; WHY: terminal.el answers the `run_in_terminal' host push arm (a shell code
;; block's run control) through Doom's vterm popup.  host.el resolves its
;; entry point at call time, so it only has to load before a push arrives.
(agent-repl--load-module "terminal")
(agent-repl--load-module "emoji")
(agent-repl--load-module "prevent-select")
(agent-repl--load-module "close-panels-on-open")
;; WHY: find-file-workspace.el advises the DISPLAY primitives so a visited
;; file lands in the workspace owning its git root.  It reads window.el's
;; side-window predicate, worktree.el's dir→workspace reverse lookup,
;; verbs.el's open verb and commands.el's register verb, and it hangs its
;; pending-placement handler on roster.el's post-reconcile hook, so it loads
;; after
;; all of them.  Loading it AFTER close-panels-on-open.el also makes its
;; :around advice the OUTER one on the two shared primitives, so a routed
;; file never triggers that module's panel close: the panels belong to the
;; workspace the file is being routed INTO.
(agent-repl--load-module "find-file-workspace")
;; WHY: settings.el lays the user's key binding edits over every binding
;; the modules above made, so it loads after all of them; its sections are
;; input-help.el's topics.
(agent-repl--load-module "settings")
;; WHY: splash.el dresses Doom's dashboard as ZETTEL.  Its shortcuts name
;; commands from keybindings.el, worktree.el and input-help.el, and its mode
;; line reads the release out of roster.el's view, all loaded above.
(agent-repl--load-module "splash")
;; WHY: interaction-record.el depends on core.el alone (the logging
;; ladder and the state-dir resolver) and is loaded LAST so its
;; startup env check (`AGENT_REPL_RECORD_INTERACTIONS') arms
;; `pre-command-hook' only once every other module's own hooks and
;; advice are installed — a recording that started mid-load would
;; capture the tail of the module load rather than the user's session.
(agent-repl--load-module "interaction-record")

;; ---- What runs once every module had its turn, whichever failed ----
;;
;; A MODULE THAT FAILED TO LOAD COSTS ITSELF, NEVER THE LIFECYCLE.  The
;; daemon ensure, the shutdown composer save and the log retention sweep are
;; registered BEFORE the failed modules are reported, and each one whose own
;; module is missing is reported instead of registered.  Regression,
;; 2026-10-25: the load-error report signalled before any of them was
;; registered, so a cosmetic module failing its load (the splash's banner
;; check) left a fresh Emacs with no daemon and no tabs at all.

(defun agent-repl--register-lifecycle-hook (hook fn depth what)
  "Add FN to HOOK at DEPTH, or report loudly that its module failed to load.
WHAT names the registration for the records.  FN undefined means the
module that defines it failed its load, already recorded in
`agent-repl--load-errors'; the registration it cannot make is reported
through `agent-repl--boot-warn' rather than added as a hook that would
signal `void-function' when it runs."
  (if (fboundp fn)
      (progn
        (add-hook hook fn depth)
        (agent-repl--boot-info "lifecycle: registered {what} on {hook}" :what what :hook hook))
    (agent-repl--boot-warn "lifecycle: {what} NOT registered on {hook}: `{fn}' is undefined, its module failed to load"
                           :what what :hook hook :fn fn)))

(defun agent-repl--register-lifecycle-hooks (batch)
  "Register agent-repl's lifecycle hooks, whatever modules failed to load.
BATCH non-nil (a batch run, `noninteractive') registers nothing: a batch
run must never build or spawn a daemon, save composers or sweep logs.

COLD START.  Emacs owns bringing a daemon up and nothing after that:
`agent-repl-daemon-ensure' adopts any daemon that answers, and only
builds and starts one when `daemon.addr' names nobody.  What is registered
on `emacs-startup-hook' is `agent-repl-daemon-schedule-ensure', which only
ARMS an idle timer: `emacs-startup-hook' runs before Doom\='s UI init and
before the first redisplay, so an ensure run directly from it would hold
the frame back until the whole stack build finishes.  Gated on
`agent-repl-frontend-auto-start'.

UNSENT INPUT SURVIVES A RESTART.  Every workspace\='s non-empty composer
is saved to its history at shutdown, the same way
`agent-repl-discard-input' saves it, and put back when the composer is
born again.  Depth -50 runs it ahead of hooks that may tear buffers down.

LOG RETENTION.  Every log file Emacs writes is deleted once its last write
is `agent-repl-log-retention-seconds' (three days) old.  The first sweep
is armed on an IDLE timer, never run from the startup hook: unlinking
files before the first redisplay would hold the frame off screen to tidy
a directory.  Then it repeats hourly.

THE HEAP CENSUS.  What holds the editor\='s heap is measured once Emacs is
idle, at most every half hour (heap-census.el), armed from the startup
hook like the retention sweep, so nothing runs before the first
redisplay."
  (if batch
      (agent-repl--boot-info "lifecycle: nothing registered batch={batch}" :batch batch)
    (if (and (boundp 'agent-repl-frontend-auto-start)
             (not (symbol-value 'agent-repl-frontend-auto-start)))
        (agent-repl--boot-info "lifecycle: daemon ensure NOT registered auto-start=nil")
      (agent-repl--register-lifecycle-hook
       'emacs-startup-hook #'agent-repl-daemon-schedule-ensure nil "daemon ensure"))
    (agent-repl--register-lifecycle-hook
     'kill-emacs-hook #'agent-repl-input-save-all-on-shutdown -50 "composer save")
    (agent-repl--register-lifecycle-hook
     'emacs-startup-hook #'agent-repl-schedule-log-retention-sweep nil "log retention sweep")
    (agent-repl--register-lifecycle-hook
     'emacs-startup-hook #'agent-repl-heap-census-schedule nil "heap census")))

(defun agent-repl--report-load-errors (errors)
  "Report ERRORS, the modules that failed to load, loudly, then signal.
ERRORS is `agent-repl--load-errors', newest first.  Each failed module is
reported through `agent-repl--boot-warn', not `agent-repl--warn': core.el
is a module, so the real ladder may not exist to report its own absence.
The `error' that follows is the FATAL report a failed load always made;
it is signalled only after the lifecycle hooks are registered
\(`agent-repl--register-lifecycle-hooks'), so it costs the rest of the
load, never the daemon."
  (agent-repl--boot-warn "Loaded with {count} ERROR(S):" :count (length errors))
  (dolist (pair (reverse errors))
    (agent-repl--boot-warn "  {module}.el: {cause}" :module (car pair) :cause (prin1-to-string (cdr pair))))
  (error "[agent-repl] FATAL: %d module(s) failed to load — see messages above"
         (length errors)))

(agent-repl--register-lifecycle-hooks noninteractive)

;; NO SNAPSHOT RESTORE.  The durable Emacs workspace-roster snapshot is
;; gone: THE DAEMON is the source of which workspaces exist, and on connect
;; Emacs opens tabs from the roster stream (roster.el's reconciliation).  A
;; second, Emacs-authored roster on disk could only ever disagree with the
;; pushed one, and reconciling two sources of truth was the machinery this
;; overhaul removed rather than repaired.

(if agent-repl--load-errors
    (agent-repl--report-load-errors agent-repl--load-errors)
  (agent-repl--info '(:agent-repl-central "module loading is process-wide")
                    "Loaded Agent-Repl package.")
  ;; EVERY MODULE WAS LOADED FROM SOURCE, so its functions run interpreted
  ;; until bytecode.el compiles them in place, a slice at a time and never
  ;; ahead of a keystroke.  GATED ON `noninteractive': a batch run's suites
  ;; stub functions by redefining them, and a compile landing mid-suite
  ;; would race those stubs.
  (if noninteractive
      (agent-repl--boot-info "bytecode: compile NOT scheduled batch={batch}" :batch noninteractive)
    (agent-repl-bytecode-schedule
     (file-name-directory (or load-file-name buffer-file-name))
     (mapcar #'car agent-repl--elisp-module-builds))))

(provide 'agent-repl)
;;; config.el ends here
