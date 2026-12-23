;;; config.el --- claude repl for doom emacs -*- lexical-binding: t; -*-

;; Version: 0.1.0

;;; Commentary:
;; Main loader for the Zettel module. Sub-files are loaded in
;; dependency order; Elisp's call-time function resolution means
;; forward references between defuns are safe.

;;; Code:

;;;; ---- Bootstrap-phase emission ----
;;
;; config.el is the one file that cannot lean on core.el's log-severity
;; ladder (`zettel-workspace--info' / `zettel-workspace--warn'): it runs BEFORE core.el
;; is loaded, and it is also the code that REPORTS core.el failing to load.
;; So it carries its own bootstrap-phase stand-ins:
;;
;;   `--boot-info'  quiet notice  -> *Messages* only, never the echo area
;;   `--boot-warn'  warning       -> loud ONLY when core.el is absent (below)
;;
;; Once core.el has loaded, both helpers delegate to the real ladder, so
;; lines emitted after that point still reach the log FILE.  Post-core,
;; `zettel-workspace--warn' is the QUIET sink — the modeline is reserved for
;; genuine fatal `error's alone — so a delegated boot-warning does NOT flash
;; in the modeline.  Before core.el exists, though, the ladder is undefined
;; and `--boot-warn' degrades to a bare `message' that DOES reach the echo
;; area, on purpose: a failure to load core.el breaks the whole logging
;; system, which is exactly the genuine fatal condition the user must see.

(defvar zettel-workspace--global-log-scope)

;; Every log call is a log-site macro (lisp/log-site.el), and every form
;; below this one is expanded as it loads, so log-site.el is loaded HERE,
;; by hand, before the first of them.  It is pure definitions (no state, no
;; logging), and it loads again as the first module below so the elisp build
;; records it like every other source.
(eval-and-compile
  ;; The source by its full name, with no suffix search (NOSUFFIX): a
  ;; stray log-site.elc beside it is never loaded in its place, as for
  ;; every module below (`zettel-workspace--load-module').
  (load (expand-file-name "lisp/log-site.el"
                          (file-name-directory
                           (or load-file-name buffer-file-name
                               (bound-and-true-p byte-compile-current-file))))
        nil 'nomessage t))

(defun zettel-workspace--boot-emit (warn message)
  "Emit log MESSAGE, (SITE . VALUES), as a bootstrap notice or, with WARN, warning.
Delegates to the ladder's emitters once core.el has defined the record
builder.  Before then, a notice falls back to a `message' quieted with
`inhibit-message', so the line still lands in *Messages* but never flashes
in the echo area, and a warning to a bare `message' that DOES reach it:
core.el is the one module whose load failure leaves the ladder undefined,
and a broken logging system is a genuine fatal condition the user must see
immediately."
  (if (fboundp 'zettel-workspace--emit-log-record)
      (apply (if warn #'zettel-workspace--emit-warn #'zettel-workspace--emit-info)
             zettel-workspace--global-log-scope message)
    (let ((text (zettel-workspace-log-site-render (car message) (cdr message))))
      (if warn
          (message "[zettel] WARNING: %s" text)
        (let ((inhibit-message t))
          (message "[zettel] %s" text))))))

(defmacro zettel-workspace--boot-info (template &rest named)
  "Emit a bootstrap-phase notice of TEMPLATE and NAMED to the QUIET sink.
A log-site macro like `zettel-workspace--info' (TEMPLATE a literal with {name}
placeholders, NAMED their :name VALUE pairs; logging-contract.md \"Log
sites\"), delivered through `zettel-workspace--boot-emit'."
  `(zettel-workspace--boot-emit nil (zettel-workspace--log-msg ,template ,@named)))

(defmacro zettel-workspace--boot-warn (template &rest named)
  "Emit a bootstrap-phase WARNING of TEMPLATE and NAMED.
A log-site macro like `zettel-workspace--warn', delivered through
`zettel-workspace--boot-emit': quiet once core.el is loaded, loud before."
  `(zettel-workspace--boot-emit t (zettel-workspace--log-msg ,template ,@named)))

(zettel-workspace--boot-info "Loading Zettel package...")

(defvar zettel-workspace--config-file
  (or load-file-name buffer-file-name)
  "Absolute path to this config.el, captured at load time for reloading.")

(defvar zettel-workspace--load-errors nil
  "List of (FILE . ERROR) pairs for sub-files that failed to load.")

;; Reset the accumulator on every load — `defvar' only initializes once,
;; so without this `M-x doom/reload' would re-report stale errors from a
;; prior failed load even after the next load succeeded, masking actual
;; status.
(setq zettel-workspace--load-errors nil)

;; ---- The elisp build this Emacs loaded ----
;;
;; Every process reports its build when it connects, and Emacs's is the
;; content hash of the elisp it LOADED (WatchDaemonEmacs.elisp_build).  The
;; loader records, in load order, each module's name and the SHA-256 of the
;; `lisp/<module>.el' bytes it loaded; `lisp/elisp-build.el' turns that list
;; into the build by the proto's algorithm.  The list is RESET on every load
;; of this file, exactly like `zettel-workspace--load-errors', so a reload reports
;; what the reload loaded rather than an accumulation of every load since
;; startup.

(defvar zettel-workspace--elisp-module-builds nil
  "The elisp this Emacs loaded, as ((MODULE . SHA256) ...) in load order.
MODULE is the name `zettel-workspace--load-module' was given (\"core\"), and
SHA256 the lowercase hex SHA-256 of the bytes of `lisp/MODULE.el' as they
were when it was loaded.  A module whose file is absent records nothing.")

(setq zettel-workspace--elisp-module-builds nil)

(defun zettel-workspace--elisp-module-file (root module)
  "Return the absolute path of MODULE's source, `lisp/MODULE.el' under ROOT.
Always the `.el' source, even where a `.elc' exists: the build is the
content hash of the source, which is what the daemon hashes too."
  (expand-file-name (concat "lisp/" module ".el") root))

(defun zettel-workspace--elisp-file-sha256 (file)
  "Return the lowercase hex SHA-256 of FILE's bytes, or nil when FILE is absent.
The file is read LITERALLY into a unibyte buffer, so the digest is of the
bytes on disk — no decoding, no end-of-line conversion — which is what the
daemon's Go side hashes from the checkout."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun zettel-workspace--elisp-record-module-build (root module)
  "Record MODULE's source under ROOT in `zettel-workspace--elisp-module-builds'.
Appends (MODULE . SHA256) so the list stays in load order.  An absent file
records nothing: it contributes no line to the build, and its load fails
and is reported on the loader's own path."
  (let ((sha (zettel-workspace--elisp-file-sha256 (zettel-workspace--elisp-module-file root module))))
    (if sha
        (setq zettel-workspace--elisp-module-builds
              (append zettel-workspace--elisp-module-builds (list (cons module sha))))
      (zettel-workspace--boot-info "elisp-build: {module}.el is absent under {root}; it records nothing"
                             :module module :root root))))

(defmacro zettel-workspace--load-module (file)
  "Load FILE with `load', recording any error for collective reporting.
Before loading, FILE's source bytes are recorded in
`zettel-workspace--elisp-module-builds' (the build this Emacs reports).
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
via `zettel-workspace--boot-info'; a load FAILURE is loud, via
`zettel-workspace--boot-warn'.  Both use the bootstrap helpers rather than the
core.el ladder directly because the very first expansion of this macro is
what loads core.el.
`load' rather than Doom's `load!': `doom-load' re-signals a load error
only when the file's truename lies under one of Doom's directories and
otherwise returns nil, so a module mounted through a symlink from
elsewhere (the e2e sandbox's) would fail its load silently, logged as
loaded."
  `(condition-case err
       (let ((root (file-name-directory (or load-file-name buffer-file-name))))
         (zettel-workspace--elisp-record-module-build root ,file)
         (load (zettel-workspace--elisp-module-file root ,file) nil 'nomessage t)
         (zettel-workspace--module-loaded ,file))
     (error
      (push (cons ,file err) zettel-workspace--load-errors)
      (zettel-workspace--module-load-failed ,file err))))

(defun zettel-workspace--module-loaded (module)
  "Record that MODULE loaded.  One site for every module's load line."
  (zettel-workspace--boot-info "{module}.el loaded." :module module))

(defun zettel-workspace--module-load-failed (module err)
  "Record that MODULE failed to load with ERR.  One site for every module."
  (zettel-workspace--boot-warn "FAILED to load {module}.el: {error}"
                         :module module :error (prin1-to-string err)))

(defun zettel-workspace--early-git-string (&rest args)
  "Run `git ARGS' synchronously and return its trimmed stdout.
Returns the empty string on non-zero exit — the early callers need a
tolerant probe, not a hard fail, mirroring the
`zettel-workspace--git-string-quiet' contract.

This IS the external-boundary wrapper for the pre-`core.el' code path.
Defined locally because it runs at module-loader top level — BEFORE
`core.el' loads and the regular `zettel-workspace--git-*' family becomes
available.  Same role, separately defined.  Registered in
`zettel-workspace--external-boundary-functions' (core.el) so the
test-time runtime guards see it and tests cannot accidentally shell
out to real `git'."
  (with-temp-buffer
    (zettel-workspace--boot-info "early-git-string: invoking args={args}" :args (prin1-to-string args))
    (let* ((exit-code (apply #'call-process "git" nil t nil args)) ;; ALLOW-EXTERNAL-BOUNDARY
           (stdout (string-trim (buffer-string)))
           (success-p (zerop exit-code)))
      (zettel-workspace--boot-info
       "early-git-string: args={args} exit={exit} success={success} stdout={stdout}"
       :args (prin1-to-string args) :exit exit-code :success success-p :stdout (prin1-to-string stdout))
      (if success-p stdout ""))))

;; ---- Loaded-version SHA ----
;;
;; `zettel-workspace--version' caches the git SHA of the doom config that this
;; module was loaded from.  It is INVALIDATED via `setq' (NOT `defvar') on
;; every load below, so `M-x doom/reload' recomputes it from the freshly
;; checked-out worktree instead of keeping the value captured at first
;; startup, and it is COMPUTED lazily on first use so no startup pays a
;; synchronous `git rev-parse' before the frame appears.
;; `zettel-workspace-version' surfaces it interactively.

(defvar zettel-workspace--version nil
  "Git SHA of the doom config this Zettel module was last loaded from.
Invalidated on every load (including `M-x doom/reload') by the `setq'
below, so it always reflects the version actually running rather than a
stale first-startup value.  nil when the SHA has not been computed yet,
or could not be determined.")

(defvar zettel-workspace--version-computed nil
  "Non-nil once this load has tried to compute `zettel-workspace--version'.
Distinguishes \"not asked yet\" from \"asked, and git had no answer\", so a
repo that cannot resolve a SHA is not re-probed on every call.")

(defun zettel-workspace--compute-version ()
  "Return the git SHA of the doom repo this module was loaded from, or nil.
Resolves the repo from `zettel-workspace--config-file's directory so a linked
worktree reports its own checked-out SHA rather than the primary
worktree's.  Returns nil when the config-file path is unknown or git
cannot resolve a SHA (for example outside a repository).

Uses the early-boundary `zettel-workspace--early-git-string' wrapper so this
helper has no dependency on `core.el' having loaded — it runs at the
config-loader top level, before `core.el' has loaded."
  (when zettel-workspace--config-file
    (let ((sha (zettel-workspace--early-git-string
                "-C" (file-name-directory zettel-workspace--config-file)
                "rev-parse" "HEAD")))
      (and (not (string-empty-p sha)) sha))))

;; INVALIDATE on every load so a reload picks up the new SHA — but do NOT
;; compute it here.  This runs at module-load time, which on startup is
;; before the first frame is painted, and `git rev-parse' is a synchronous
;; subprocess: the SHA is wanted by an interactive command and nothing
;; else, so it is computed on first use instead.
(setq zettel-workspace--version nil
      zettel-workspace--version-computed nil)

(defun zettel-workspace--version-string ()
  "Return the loaded config's git SHA, computing it once per load.
LAZY BY DESIGN: the git probe is a synchronous subprocess, and paying it
at load time cost every startup a `git rev-parse' before the frame
appeared."
  (unless zettel-workspace--version-computed
    (setq zettel-workspace--version-computed t
          zettel-workspace--version (zettel-workspace--compute-version))
    (zettel-workspace--boot-info "version: computed config-file={config_file} sha={sha}"
                           :config_file (prin1-to-string zettel-workspace--config-file) :sha (prin1-to-string zettel-workspace--version)))
  zettel-workspace--version)

(defun zettel-workspace-version ()
  "Display the git SHA of the loaded doom config in the echo area.
Computes the SHA on first use (and caches it for the rest of this load),
returning the SHA string (or the sentinel \"unknown\" when undetermined)."
  (interactive)
  (let ((version (or (zettel-workspace--version-string) "unknown")))
    (zettel-workspace--log '(:zettel-workspace-central "the loaded module version is process-wide")
                     "version command: cached-sha={cached_sha} display={display}"
                     :cached_sha (prin1-to-string zettel-workspace--version) :display (prin1-to-string version))
    (message "Zettel version: %s" version)
    version))

(zettel-workspace--load-module "log-site")
;; Every module after it asks where Zettel keeps its files.
(zettel-workspace--load-module "home")
(zettel-home-name-server)
(zettel-workspace--load-module "core")
;; WHY: stall-culprit.el times every timer, command and daemon connection
;; handler the command loop runs, so stall.el can name what held the loop.
;; It needs only core.el's clock, and loads before connect.el, whose
;; connection handlers it wraps.
(zettel-workspace--load-module "stall-culprit")
;; WHY: the wire-*.el codec is the protojson layer every zettel.v1 caller
;; sits on, so it loads directly after core.el — its only dependency is
;; core.el's logging ladder — and before anything that speaks to the daemon.
;; Order within the group is the dependency order: wire-common.el carries the
;; error, the shared primitives and the leaf vocabularies the other three
;; build on; wire-verbs.el is the workspace and daemon-admin verbs.
(zettel-workspace--load-module "wire-common")
(zettel-workspace--load-module "wire-host")
(zettel-workspace--load-module "wire-roster")
(zettel-workspace--load-module "wire-verbs")
(zettel-workspace--load-module "wire-chat")
;; WHY: connect.el is the Connect-over-HTTP/1.1 transport every daemon
;; exchange rides.  It loads right after the codec, whose error it never
;; needs but whose consumers all sit above it, and before any consumer of
;; the daemon.
(zettel-workspace--load-module "connect")
;; WHY: rpc.el is the one function per `zettel.v1' rpc Emacs calls, and
;; every daemon-facing module calls it rather than the transport directly.
;; It sits above both the codec it encodes through and the transport it
;; sends over.
(zettel-workspace--load-module "rpc")
;; WHY: popup.el is the ONE shared popup subroutine (it takes the view's
;; window, and `q' closes it and puts the view back); notes.el, commands.el, daemon.el,
;; verbs.el and the host stream's `open_in_editor' arm all call it, so it
;; loads above all of them.  It depends on core.el's logging ladder and
;; nothing else.
(zettel-workspace--load-module "popup")
;; WHY: daemon-link.el owns the daemon connection's whole life — discovery,
;; the one WatchDaemon stream, the reconnect loop and the blue-green
;; handover — and publishes the hooks every daemon-facing module hangs off.
;; It needs core.el, connect.el and rpc.el and nothing else, so it loads
;; immediately after the transport and before its first consumer.
(zettel-workspace--load-module "daemon-link")
;; latency-report.el is the one path Emacs's measurements take to the
;; daemon's metrics; startup.el, stall.el and elisp-build.el queue into it.
(zettel-workspace--load-module "latency-report")
;; stale-sink.el asks the daemon whether a registered workspace whose
;; directory is gone is still open, and warns only then.
(zettel-workspace--load-module "stale-sink")
;; heap-census.el measures what holds the editor's heap on an idle timer; it
;; needs only core.el's logging ladder.
(zettel-workspace--load-module "heap-census")
;; WHY: mutation-progress.el is the correlation seat the daemon-link's push
;; dispatch hands workspace-mutation progress to, and the create verb registers
;; its callbacks with; it needs only core.el, so it loads beside daemon-link.
(zettel-workspace--load-module "mutation-progress")
;; WHY: elisp-build.el answers the elisp build every WatchDaemon reports and
;; carries out a deploy's pushed `reload_elisp'.  daemon-link.el dispatches
;; that push to it and rpc.el asks it for the build, both at call time; its
;; own needs are core.el's logging ladder and heartbeat assertion.
(zettel-workspace--load-module "elisp-build")
(zettel-workspace--load-module "bytecode")
;; WHY: workspace.el owns `zettel-workspace--workspaces' and the hash
;; accessors that nearly every other module uses.  Must load right
;; after core.el (which provides the logging primitives workspace.el
;; calls) and before everything else.
(zettel-workspace--load-module "workspace")
;; WHY: host.el is the zettel.v1 HOST section (register / select /
;; WatchHostWorkspace / adopt).  It registers on daemon-link.el's up/down
;; hooks AND on workspace.el's perspective-activation boundary at load
;; time, so it loads after BOTH.  The W2-B surfaces it calls (the tab
;; blink, the webview reload, the editor popup) resolve at call time, long
;; after every module is loaded.
;; WHY: evaluate.el is the editor's one evaluation handler, which host.el's
;; `evaluate' push arm calls at push time.  It needs nothing but Emacs itself.
(zettel-workspace--load-module "evaluate")
(zettel-workspace--load-module "host")
;; WHY: verbs.el is the workspace and daemon-admin verbs as thin wrappers.
;; It sits directly on rpc.el, host.el (for the ref and the per-workspace
;; connection) and daemon-link.el (for the primary connection), all loaded
;; above.  The roster it reads for its open/create pickers and the tab
;; teardown it calls on a close resolve at call time, long after every
;; module is loaded.
(zettel-workspace--load-module "verbs")
;; WHY: persistent-wifi.el is the machine's persistent wifi mode: the
;; standing daemon-link.el hands it from WatchDaemon, and the toggle verb.
;; It sends through verbs.el's dispatcher, so it loads right after it.
(zettel-workspace--load-module "persistent-wifi")
;; WHY: roster.el is the WatchWorkspaceRoster consumer — the one source of
;; Emacs's tabs, their order and their paint.  It sits above rpc.el (it
;; subscribes through it) and calls workspace.el and status.el at runtime
;; only, so it may load before either.
;; It loads after host.el so the host accessors and hooks it reacts through
;; are defined before its own hook registrations run.
(zettel-workspace--load-module "roster")
;; WHY: open-tabs.el asks the daemon to open every workspace roster.el
;; reconciles, and holds each tab until it is answered open.  roster.el calls
;; it at runtime only.  startup.el is Doom's one-time setup its first open
;; arms.
(zettel-workspace--load-module "startup")
(zettel-workspace--load-module "open-tabs")
;; Chat threads: the new-thread prompt, and opening a thread (roster.el opens
;; each thread's workspace off the tab bar).
(zettel-workspace--load-module "threads")
;; WHY: frontends.el defines the presentation-frontend registry that
;; frontend.el (gui) registers into at load time.
(zettel-workspace--load-module "frontends")
(zettel-workspace--load-module "notifications")
(zettel-workspace--load-module "history")
(zettel-workspace--load-module "status")
;; WHY: frame-border.el is the one owner of a frame's internal border, which
;; titlebar.el and dividers.el, both loaded below, each record their state
;; with.  It logs through core.el, and syncs every frame at load.
(zettel-workspace--load-module "frame-border")
;; WHY: titlebar.el colors the title bar while Emacs is unfocused.  Its
;; orange is status.el's render-colors value, read at load, and it rides
;; notifications.el's focus hook, both loaded above.
(zettel-workspace--load-module "titlebar")
(zettel-workspace--load-module "autosave")
(zettel-workspace--load-module "stall")
;; WHY: input-help.el is the composer's header line of help buttons, which
;; `zettel-workspace-input-mode' (input.el, next) installs.  Each button's popup
;; reads its keys from the composer's keymaps only when clicked, and shows
;; them through popup.el, loaded above.
(zettel-workspace--load-module "input-help")
(zettel-workspace--load-module "input")
;; The composer's spellcheck (flyspell + hunspell); panels.el turns it on
;; for every composer it creates.
(zettel-workspace--load-module "spell")
;; WHY: completion-match.el is the one test both composer completions
;; (command-completion.el and workspace-completion.el, below) answer by: a
;; completion offers itself only when its own table's styles match.
(zettel-workspace--load-module "completion-match")
;; WHY: sigil-word.el is the one shape of a composer word that opens with a
;; sigil -- its bounds and the table completing the text after the sigil --
;; shared by command-completion.el (`/') and slack-channel-completion.el
;; (`#'), below.  It builds its table through completion-match.el, above.
(zettel-workspace--load-module "sigil-word")
;; WHY: completion-order.el is the one order both composer completions offer
;; their candidates in: taken before, then mentioned by the composer's own
;; workspace (host.el's record), then the rest.
(zettel-workspace--load-module "completion-order")
;; WHY: composer-mark.el owns the composer's one purple face for a known word
;; and the shape every kind of mark takes; command-completion.el and
;; workspace-completion.el, below, both mark through it.
(zettel-workspace--load-module "composer-mark")
;; WHY: command-completion.el is the composer's slash-command completion
;; (`zettel-workspace-input-mode' installs its capf).  It asks the daemon through
;; rpc.el and resolves the workspace's ref and connection through host.el,
;; both loaded above.
(zettel-workspace--load-module "command-completion")
;; WHY: slack-channel-completion.el is the composer's `#' Slack-channel
;; completion (`zettel-workspace-input-mode' installs its capf).  It asks the
;; daemon through rpc.el and finds its word through sigil-word.el, both
;; loaded above.
(zettel-workspace--load-module "slack-channel-completion")
;; WHY: prompt-entries.el marks a prompt's entries in the composer
;; (panels.el enables it on every composer); it reads the module root from
;; core.el and logs through it, both loaded above.
(zettel-workspace--load-module "prompt-entries")
;; WHY: workspace-completion.el is the composer's workspace-name completion
;; (`zettel-workspace-input-mode' installs its capf).  It reads the open workspaces
;; out of roster.el, loaded above.
(zettel-workspace--load-module "workspace-completion")
;; WHY: clipboard-image.el binds `zettel-workspace-attach-clipboard-image' into
;; `zettel-workspace-input-mode-map' (input.el) and writes captured images under
;; the workspace dir via `zettel-workspace--ws-dir' (status.el) -- both already
;; loaded above.  Named `clipboard-image', NOT `image', so its `provide'
;; never shadows Emacs's built-in `image' feature.
(zettel-workspace--load-module "clipboard-image")
;; WHY: kill-ring-picker.el reads clipboard-image.el's image marker, loaded
;; above.
(zettel-workspace--load-module "kill-ring-picker")
;; WHY: held-edit.el turns the composer's send into a held-prompt edit's
;; commit and its discard into the edit's cancel; it reads input.el's
;; composer and clipboard-image.el's marker, both loaded above, and hooks
;; the host view's update (host.el, above).
(zettel-workspace--load-module "held-edit")
(zettel-workspace--load-module "commands")
;; The recency walk's reach, which the sidebar draws as its rows' gutters:
;; it counts presses with commands.el's ring walk.
(zettel-workspace--load-module "recency-reach")
(zettel-workspace--load-module "session")
(zettel-workspace--load-module "daemon")
;; The deferred-prompt queue: a prompt the user asked to deliver as its own
;; turn once the running one finishes.  It needs only core.el and workspace.el
;; at load time; its release calls back into the transport from the roster's
;; finish edge, long after every module is loaded.
(zettel-workspace--load-module "prompt-queue")
;; WHY: held-ingress.el writes a prompt the daemon did not take into the
;; daemon-owned durable ingress and draws the composer's waiting line from
;; it.  It hooks host.el's update (above); input.el and panels.el call it at
;; run time only.
(zettel-workspace--load-module "held-ingress")
;; WHY: services.el owns the coordinated runtime restart (rebuild, then
;; replace the daemon, whose boot restarts the services).  It needs the
;; daemon/client plus the pushed state stores loaded, because it observes
;; the daemon's identity before changing any process.
(zettel-workspace--load-module "services")
(zettel-workspace--load-module "frontend")
;; WHY: webhost.el is the one web view every workspace's page lives in; it
;; creates the host through frontend.el's webview boundary and talks to it
;; through frontend.el's execute-script chokepoint, so it loads after it.
(zettel-workspace--load-module "webhost")
;; WHY: window-sizes.el stores the sizes the user gave the sidebar and the
;; composer; sidebar-view.el and window.el read them, so it loads before both.
;; WHY: sidebar-view.el is the sidebar's own web view, in a full-height side
;; window; it is made through webhost.el's shared web view shapes, and the
;; host's lifecycle calls it, so it loads right after.
(zettel-workspace--load-module "window-sizes")
(zettel-workspace--load-module "sidebar-view")
;; WHY: webview-recovery.el makes every workspace's slot and page ahead of
;; the look through frontend.el's mount and webhost.el's host, so it loads
;; after both.
(zettel-workspace--load-module "webview-recovery")
;; WHY: page-report.el tells the daemon which pages the web view holds; its
;; reports are sent through host.el's subject verbs, and page-unload.el,
;; frontend.el and host.el call it, so it loads before page-unload.el.
(zettel-workspace--load-module "page-report")
;; WHY: page-unload.el holds each page by its workspace's status, through
;; frontend.el's detach and webhost.el's host, and decides which pages
;; webview-recovery.el's slots are made with; it loads after both.
(zettel-workspace--load-module "page-unload")
;; WHY: notes.el owns the per-workspace org notes file, all that survives
;; of tasks.el.  It reads core.el's state-dir resolver, workspace.el's
;; `--ws-current-name' and autosave.el's save-on-kill helper — all loaded
;; above.
(zettel-workspace--load-module "notes")
;; WHY: profiling.el is Emacs's corner of the runtime profiling session
;; (proto/vocab/profile-session.json); bin/profile-zettel.sh calls its
;; reconcile through emacsclient.  It reads only core.el's log ladder.
(zettel-workspace--load-module "profiling")
(zettel-workspace--load-module "prompt-summary")
(zettel-workspace--load-module "window")
;; WHY: dividers.el paints the lines between a frame's windows the panels'
;; color while the frame shows Zettel.  It asks core.el's panel-buffer
;; and sidebar-view.el's window predicates, and reads input.el's
;; background, all loaded above, and its hook syncs every frame at load.
(zettel-workspace--load-module "dividers")
;; WHY: minibuffer-ground.el paints the minibuffer and the echo area the
;; composer's color.  It reads input.el's background and calls core.el's
;; buffer-background helper, both loaded above, and paints at load.
(zettel-workspace--load-module "minibuffer-ground")
;; WHY: vterm-ground.el paints every vterm the webapp feed's color.  It
;; calls core.el's ground helpers, loaded above, and paints at load.
(zettel-workspace--load-module "vterm-ground")
(zettel-workspace--load-module "sibling-popup")
(zettel-workspace--load-module "panels")
;; WHY: open-progress.el shows its placeholder in the SAME main-area window
;; the webview mount claims, so it needs frontend.el's host resolution.  It
;; subscribes to the pushed-state hook at load time; `add-hook' auto-vivifies
;; that variable, so the producer's position above is not load-critical.
(zettel-workspace--load-module "open-progress")
(zettel-workspace--load-module "worktree")
;; merge-handlers.el and workspace-create-client.el are DELETED.  Both were
;; written against the removed frontend-state/frontend-uds transport, and
;; both did work that is now the daemon's outright: verbs.el replaces them
;; with thin wrappers over MergeWorkspace and CreateWorkspace.
;; WHY: conversations.el is the `SPC j c' binding over
;; ListWorkspaceTranscripts and BindWorkspaceSession.  It sits on rpc.el,
;; verbs.el (the ref, the connection and the one send dispatcher) and
;; mutation-progress.el (the bind's stages), all loaded above, and it must
;; load before keybindings.el names its command.
(zettel-workspace--load-module "conversations")
(zettel-workspace--load-module "keybindings")
(zettel-workspace--load-module "magit")
;; WHY: terminal.el answers the `run_in_terminal' host push arm (a shell code
;; block's run control) through Doom's vterm popup.  host.el resolves its
;; entry point at call time, so it only has to load before a push arrives.
(zettel-workspace--load-module "terminal")
(zettel-workspace--load-module "emoji")
(zettel-workspace--load-module "prevent-select")
(zettel-workspace--load-module "close-panels-on-open")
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
(zettel-workspace--load-module "find-file-workspace")
;; WHY: settings.el lays the user's key binding edits over every binding
;; the modules above made, so it loads after all of them; its sections are
;; input-help.el's topics.
(zettel-workspace--load-module "settings")
;; WHY: splash.el dresses Doom's dashboard as LEARN.  Its shortcuts name
;; commands from keybindings.el, worktree.el and input-help.el, and its mode
;; line reads the release out of roster.el's view, all loaded above.
(zettel-workspace--load-module "splash")
;; WHY: interaction-record.el depends on core.el alone (the logging
;; ladder and the state-dir resolver) and is loaded LAST so its
;; startup env check (`ZETTEL_RECORD_INTERACTIONS') arms
;; `pre-command-hook' only once every other module's own hooks and
;; advice are installed — a recording that started mid-load would
;; capture the tail of the module load rather than the user's session.
(zettel-workspace--load-module "interaction-record")

;; ---- What runs once every module had its turn, whichever failed ----
;;
;; A MODULE THAT FAILED TO LOAD COSTS ITSELF, NEVER THE LIFECYCLE.  The
;; daemon ensure, the shutdown composer save and the log retention sweep are
;; registered BEFORE the failed modules are reported, and each one whose own
;; module is missing is reported instead of registered.  Regression,
;; 2026-10-25: the load-error report signalled before any of them was
;; registered, so a cosmetic module failing its load (the splash's banner
;; check) left a fresh Emacs with no daemon and no tabs at all.

(defun zettel-workspace--register-lifecycle-hook (hook fn depth what)
  "Add FN to HOOK at DEPTH, or report loudly that its module failed to load.
WHAT names the registration for the records.  FN undefined means the
module that defines it failed its load, already recorded in
`zettel-workspace--load-errors'; the registration it cannot make is reported
through `zettel-workspace--boot-warn' rather than added as a hook that would
signal `void-function' when it runs."
  (if (fboundp fn)
      (progn
        (add-hook hook fn depth)
        (zettel-workspace--boot-info "lifecycle: registered {what} on {hook}" :what what :hook hook))
    (zettel-workspace--boot-warn "lifecycle: {what} NOT registered on {hook}: `{fn}' is undefined, its module failed to load"
                           :what what :hook hook :fn fn)))

(defun zettel-workspace--register-lifecycle-hooks (batch)
  "Register Zettel's lifecycle hooks, whatever modules failed to load.
BATCH non-nil (a batch run, `noninteractive') registers nothing: a batch
run must never build or spawn a daemon, save composers or sweep logs.

COLD START.  Emacs owns bringing a daemon up and nothing after that:
`zettel-workspace-daemon-ensure' adopts any daemon that answers, and only
builds and starts one when `daemon.addr' names nobody.  What is registered
on `emacs-startup-hook' is `zettel-workspace-daemon-schedule-ensure', which only
ARMS an idle timer: `emacs-startup-hook' runs before Doom\='s UI init and
before the first redisplay, so an ensure run directly from it would hold
the frame back until the whole stack build finishes.  Gated on
`zettel-workspace-frontend-auto-start'.

UNSENT INPUT SURVIVES A RESTART.  Every workspace\='s non-empty composer
is saved to its history at shutdown, the same way
`zettel-workspace-discard-input' saves it, and put back when the composer is
born again.  Depth -50 runs it ahead of hooks that may tear buffers down.

LOG RETENTION.  Every log file Emacs writes is deleted once its last write
is `zettel-workspace-log-retention-seconds' (three days) old.  The first sweep
is armed on an IDLE timer, never run from the startup hook: unlinking
files before the first redisplay would hold the frame off screen to tidy
a directory.  Then it repeats hourly.

THE HEAP CENSUS.  What holds the editor\='s heap is measured once Emacs is
idle, at most every half hour (heap-census.el), armed from the startup
hook like the retention sweep, so nothing runs before the first
redisplay."
  (if batch
      (zettel-workspace--boot-info "lifecycle: nothing registered batch={batch}" :batch batch)
    (if (and (boundp 'zettel-workspace-frontend-auto-start)
             (not (symbol-value 'zettel-workspace-frontend-auto-start)))
        (zettel-workspace--boot-info "lifecycle: daemon ensure NOT registered auto-start=nil")
      (zettel-workspace--register-lifecycle-hook
       'emacs-startup-hook #'zettel-workspace-daemon-schedule-ensure nil "daemon ensure"))
    (zettel-workspace--register-lifecycle-hook
     'kill-emacs-hook #'zettel-workspace-input-save-all-on-shutdown -50 "composer save")
    (zettel-workspace--register-lifecycle-hook
     'emacs-startup-hook #'zettel-workspace-schedule-log-retention-sweep nil "log retention sweep")
    (zettel-workspace--register-lifecycle-hook
     'emacs-startup-hook #'zettel-workspace-heap-census-schedule nil "heap census")))

(defun zettel-workspace--report-load-errors (errors)
  "Report ERRORS, the modules that failed to load, loudly, then signal.
ERRORS is `zettel-workspace--load-errors', newest first.  Each failed module is
reported through `zettel-workspace--boot-warn', not `zettel-workspace--warn':
core.el
is a module, so the real ladder may not exist to report its own absence.
The `error' that follows is the FATAL report a failed load always made;
it is signalled only after the lifecycle hooks are registered
(`zettel-workspace--register-lifecycle-hooks'), so it costs the rest of the
load, never the daemon."
  (zettel-workspace--boot-warn "Loaded with {count} ERROR(S):" :count (length errors))
  (dolist (pair (reverse errors))
    (zettel-workspace--boot-warn "  {module}.el: {cause}" :module (car pair) :cause (prin1-to-string (cdr pair))))
  (error "[zettel] FATAL: %d module(s) failed to load — see messages above"
         (length errors)))

(zettel-workspace--register-lifecycle-hooks noninteractive)

;; NO SNAPSHOT RESTORE.  The durable Emacs workspace-roster snapshot is
;; gone: THE DAEMON is the source of which workspaces exist, and on connect
;; Emacs opens tabs from the roster stream (roster.el's reconciliation).  A
;; second, Emacs-authored roster on disk could only ever disagree with the
;; pushed one, and reconciling two sources of truth was the machinery this
;; overhaul removed rather than repaired.

(if zettel-workspace--load-errors
    (zettel-workspace--report-load-errors zettel-workspace--load-errors)
  (zettel-workspace--info '(:zettel-workspace-central "module loading is process-wide")
                    "Loaded Zettel package.")
  ;; EVERY MODULE WAS LOADED FROM SOURCE, so its functions run interpreted
  ;; until bytecode.el compiles them in place, a slice at a time and never
  ;; ahead of a keystroke.  GATED ON `noninteractive': a batch run's suites
  ;; stub functions by redefining them, and a compile landing mid-suite
  ;; would race those stubs.
  (if noninteractive
      (zettel-workspace--boot-info "bytecode: compile NOT scheduled batch={batch}" :batch noninteractive)
    (zettel-workspace-bytecode-schedule
     (file-name-directory (or load-file-name buffer-file-name))
     (mapcar #'car zettel-workspace--elisp-module-builds))))

(provide 'zettel-workspace)
;;; config.el ends here
