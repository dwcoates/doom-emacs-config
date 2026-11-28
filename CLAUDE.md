# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Repository Overview

This is a Doom Emacs configuration directory located at `~/.config/doom`. It contains a comprehensive Emacs setup with custom modules, keybindings, and configuration tailored for development work.

## Core Architecture

### Main Configuration Files
- **`init.el`** - Controls which Doom modules are enabled and their loading order
- **`config.el`** - Main personal configuration and customizations
- **`packages.el`** - Package declarations and additional package installations
- **`custom.el`** - Custom Emacs settings (untracked)

### Module System
Custom modules are organized in the `modules/` directory with three main categories:

#### Language Modules (`modules/lang/`)
- **`personal-cc/`** - C/C++ development configuration with LSP support
- **`personal-org/`** - Org-mode customizations for note-taking and task management
- **`protobuf/`** - Protocol buffer file support

#### Configuration Modules (`modules/config/`)
- **`personal-bindings/`** - Custom keybindings and window navigation
- **`treemacs/`** - File explorer configuration
- **`doom-tomorrow-night/`** - Custom theme configuration
- **`vc/`** - Version control enhancements
- **`javascript/`** - JavaScript development settings

#### Application Modules (`modules/app/`)
- **`chess/`** - Chess-related functionality

## Key Features and Customizations

### Development Tools
- **LSP Integration** - Enabled for C/C++, Go, JavaScript, Python, PHP, Swift, and Shell
- **Tree-sitter** - Syntax highlighting for multiple languages
- **Magit** - Git integration with custom keybindings
- **Company** - Code completion with reduced idle delay (0.1s)
- **Compilation** - Enhanced compilation buffer with auto-jump to errors

### Custom Functions
- **GitHub Integration** - Generate GitHub links for current line/selection (`SPC g h`)
- **Buffer Management** - Toggle between last two buffers (`SPC b p`)
- **Window Management** - Toggle window fullscreen (`SPC w f`)
- **Compilation Shortcuts** - Quick build with unit tests (`SPC c u`)
- **Org Mode Integration** - Custom TODO management and agenda views

### Keybinding Philosophy
- Uses Evil mode (Vim-like navigation) with Emacs insert mode bindings
- Window navigation with `C-h/j/k/l`
- Leader key (`SPC`) for most custom commands
- Maintains Emacs keybindings in insert mode (`C-a`, `C-e`, etc.)

## Development Commands

### Doom Emacs Management
```bash
doom sync          # Synchronize package changes after modifying init.el or packages.el
doom upgrade        # Update Doom and packages
doom doctor         # Check for configuration issues
doom env            # Refresh environment variables
```

### Package Management
After modifying `packages.el`, always run:
```bash
doom sync
```
Then restart Emacs or run `M-x doom/reload`.

## Working with This Configuration

### Adding New Packages
1. Add package declaration to `packages.el`
2. Run `doom sync`
3. Add configuration in `config.el` or create a new custom module

### Custom Module Structure
Each module follows the pattern:
- `config.el` - Main configuration
- `packages.el` - Package declarations
- `autoload.el` - Custom functions (optional)
- `doctor.el` - Health check functions (optional)

### Important Paths
- Snippets directory: `~/.doom.d/snippets`
- Workspace directory: `~/workspace` (added to load-path)
- Org files: `~/org/` and `~/workspace/ChessCom/org/`

## Environment Variables
Set these environment variables for full functionality:
- `EMACS_FULL_NAME` - Your full name for templates
- `EMACS_EMAIL` - Your email address for templates

## Performance Optimizations
- Garbage collection is gcmh's, which Doom turns on: a 64MB threshold while commands run, and once Emacs is idle a collection followed by gcmh's 800KB idle threshold (`gc-cons-percentage` 0.1 of the heap applies above it). The 100MB `gc-cons-threshold` in `config.el` is overwritten as soon as gcmh turns on
- Increased GC threshold during minibuffer operations
- Projectile uses 'alien indexing for large projects

## Testing

- Tests for `modules/app/agent-repl/` run through the daemon, naming only the tests the change added or changed (`agent-repld test run`); the `agent-repl-tests` skill says how. The full suite is the merge queue's gate, and a workspace never runs it.
  Every elisp source and suite lives in `lisp/`; only `config.el`, `packages.el`, and `doctor.el` stay at the module root, because Doom's module loader resolves those three by exact path.
  For the `webapp/`, type-checks run with `npm run typecheck` from `modules/app/agent-repl/webapp/`; its `pretypecheck` hook runs `npm ci` automatically when `node_modules` is absent.
- **Every new addition or change must have corresponding test cases.** New functions get new tests. Changed behavior requires updated or new tests that cover the change. One test case per edge case. A case is the smallest unit the runner names on failure: a `t.Run` subtest, a vitest `it`, an `ert-deftest`. A scenario test whose steps or observations are separate named cases, each asserting one edge case, satisfies this rule. Which service process a test runs against follows `modules/app/agent-repl/AGENTS.md` "Integration tests share one canonical process, each case on its own slice".
- **One test file per source module.** Tests for `lisp/status.el` go in `lisp/test-status.el`, tests for `lisp/sentinel.el` go in `lisp/test-sentinel.el`, etc.

DO NOT MAKE CHANGES TO CODE UNLESS EXPLICITLY ASKED OR SUGGESTED. If the prompt is a question or aside, do not come to own conclusions on changes to make -- answer question and, if you feel like it, suggest the change inferred while answering.
