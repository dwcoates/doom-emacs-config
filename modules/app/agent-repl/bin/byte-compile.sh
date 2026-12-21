#!/usr/bin/env bash
# Byte-compile every non-test elisp source in lisp/ and report warnings: the
# `byte-compile` suite's gate. Exits 1 when any file warns or fails, so a new
# warning fails the merge gate instead of landing.
#
# The module targets Doom Emacs, so the compile runs under
# bin/compile-prelude.el, which supplies the Doom macro shapes that
# `emacs -Q' lacks.  The .elc files go to a directory of the run's own and
# are removed with it: this script is a warning gate, not a build step.
# config.el loads every source by its full .el name with no suffix search, so
# an .elc left in lisp/ shadows nothing, but lisp/ holds sources only.
set -uo pipefail

MODULE_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$MODULE_DIR" || exit 1

OUT="$(mktemp -d "${TMPDIR:-/tmp}/byte-compile.XXXXXX")" || exit 1
trap 'rm -rf "$OUT"' EXIT

# NO EMACS, NO GATE: a PATH without emacs once passed every source as clean
# (2026-12-21), because the shell's "command not found" matched no warning and
# the compile's exit status went unread. The gate refuses to run instead.
if ! command -v emacs >/dev/null 2>&1; then
  printf 'byte-compile.sh: no emacs on PATH (%s); nothing was compiled\n' "$PATH" >&2
  exit 2
fi

SOURCES=()
for f in lisp/*.el; do
  case "$f" in lisp/test-*) ;; *) SOURCES+=("$f") ;; esac
done

dest="(setq byte-compile-dest-file-function
        (lambda (f) (expand-file-name (concat (file-name-nondirectory f) \"c\") \"$OUT\")))"

status=0
for f in "${SOURCES[@]}"; do
  rc=0
  out="$(emacs -batch -Q -L lisp -l bin/compile-prelude.el --eval "$dest" \
               -f batch-byte-compile "$f" 2>&1)" || rc=$?
  # A COMPILE THAT DID NOT END WELL FAILS THE FILE whatever it printed: emacs
  # exiting nonzero is a failure the warning grep cannot be trusted to see.
  if [ "$rc" -ne 0 ]; then
    printf '=== %s\nemacs exited %d\n%s\n' "$f" "$rc" "$out"
    status=1
  elif grep -q 'Warning:\|Error' <<<"$out"; then
    printf '=== %s\n%s\n' "$f" "$out"
    status=1
  fi
done

if [ "$status" -eq 0 ]; then
  printf 'byte-compile.sh: %d files compile with no warning\n' "${#SOURCES[@]}"
fi
exit $status
