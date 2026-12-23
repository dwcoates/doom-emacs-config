#!/usr/bin/env bash
# build-launcher.sh — build Zettel.app, the launcher, which opens Emacs and posts
# every macOS desktop banner (launcher/), into a complete bundle, signed with the local identity, at OUT (default
# $ZETTEL_HOME/bin/Zettel.app.staged), then, unless --no-install, install it
# at ~/Applications/Zettel.app, register it with LaunchServices, and restart
# its launchd agent (app.zettel.launcher) onto the new build.
#
# THE BUILD IN THE CACHE BIN IS NEVER NAMED *.app: macOS registers any .app it
# finds, so a build standing beside the installed ~/Applications/Zettel.app
# listed a second Zettel in System Settings (Notifications, Focus). A leftover
# Zettel.app beside OUT, from a build before this, is removed and named, so a
# machine heals on its next build. A deploy's staging copy IS named Zettel.app
# (OUT ends in it), because the running daemon, built from the previous
# revision, reads it there; that OUT is never removed as its own stray.
#
# THE BUNDLE IS ASSEMBLED, NEVER COMMITTED: the executable is SwiftPM's
# release build, the Info.plist is launcher/Bundle/Info.plist, and the icon is
# rendered from source by the ZettelIcon target at every size iconutil packs.
#
# THE INFO.PLIST CARRIES THE PINNED EMACS APP (ZettelEmacsApplication): the
# `emacs` requirement's install.source.darwin.app in requirements.json, the one
# app a banner click or an open by hand brings forward. The launcher never
# resolves Emacs by its bundle ID, which every Emacs build shares
# (launcher/Sources/ZettelLauncher/Emacs.swift).
#
# INSTALLING REPLACES THE WHOLE BUNDLE BY RENAME, so a click on a banner never
# finds a half-copied app: the new bundle is copied beside the old one, and
# the two are swapped by mv. ~/Applications is where Spotlight and Finder
# find it.
#
# Usage: bin/build-launcher.sh [--out BUNDLE] [--no-install]
#
# Test seams: ZETTEL_APPLICATIONS_DIR (default ~/Applications),
# ZETTEL_LAUNCHCTL (default launchctl, through lib-service.sh),
# ZETTEL_LSREGISTER.

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd -P)"
LAUNCHER="$ROOT/launcher"
# shellcheck source=lib-home.sh
. "$ROOT/bin/lib-home.sh"
ZETTEL_DIR="$(zettel_home)"
OUT="$ZETTEL_DIR/bin/Zettel.app.staged"
INSTALL=1
while [ $# -gt 0 ]; do
    case "$1" in
        --out) OUT="$2"; shift 2 ;;
        --no-install) INSTALL=0; shift ;;
        *) echo "build-launcher.sh: unknown argument $1" >&2; exit 2 ;;
    esac
done
APPS="${ZETTEL_APPLICATIONS_DIR:-$(zettel_applications)}"
LSREGISTER="${ZETTEL_LSREGISTER:-/System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister}"
LABEL="app.zettel.launcher$(zettel_label_suffix)"
EMACS_APP="$(jq -r '[.requirements[] | select(.id == "emacs") | .install.source.darwin.app // empty] | first // empty' "$ROOT/requirements.json")"
if [ -z "$EMACS_APP" ]; then
    echo "build-launcher.sh: $ROOT/requirements.json names no emacs install.source.darwin.app for the launcher to bring forward" >&2
    exit 1
fi

EMACS_APP="$(zettel_app "$EMACS_APP")"

echo "[build-launcher] building the release products..."
# ONE SwiftPM run for both products: each run resolves and plans the package
# again (measured 2026-11-23, two runs that compiled nothing cost 10.0s and 7.7s).
# No --product: it takes ONE value and keeps the last, so naming both built only
# ZettelIcon. A plain release build produces every product of the package.
BIN="$(cd "$LAUNCHER" && swift build -c release --show-bin-path)"
# The products are removed first, so a binary left by an earlier build is never
# there to be copied: what exists afterwards was produced by this run.
PRODUCTS=(Zettel ZettelIcon)
for product in "${PRODUCTS[@]}"; do rm -f "$BIN/$product"; done
( cd "$LAUNCHER" && swift build -c release )
for product in "${PRODUCTS[@]}"; do
    if [ ! -x "$BIN/$product" ]; then
        echo "build-launcher.sh: swift build -c release did not produce $BIN/$product" >&2
        exit 1
    fi
done

WORK="$(mktemp -d "${TMPDIR:-/tmp}/zettel-bundle.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT
STAGE="$WORK/Zettel.app"
mkdir -p "$STAGE/Contents/MacOS" "$STAGE/Contents/Resources" "$WORK/AppIcon.iconset"
cp "$LAUNCHER/Bundle/Info.plist" "$STAGE/Contents/Info.plist"
plutil -insert ZettelEmacsApplication -string "$EMACS_APP" "$STAGE/Contents/Info.plist"
plutil -insert ZettelLaunchAgent -string "$LABEL" "$STAGE/Contents/Info.plist"
# Two installs' launchers are two apps to macOS, each with its own permissions.
plutil -replace CFBundleIdentifier -string "$(plutil -extract CFBundleIdentifier raw "$STAGE/Contents/Info.plist")$(zettel_label_suffix)" "$STAGE/Contents/Info.plist"
cp "$BIN/Zettel" "$STAGE/Contents/MacOS/Zettel"
for px in 16 32 128 256 512; do
    "$BIN/ZettelIcon" "$px" "$WORK/AppIcon.iconset/icon_${px}x${px}.png"
    "$BIN/ZettelIcon" "$((px * 2))" "$WORK/AppIcon.iconset/icon_${px}x${px}@2x.png"
done
iconutil -c icns "$WORK/AppIcon.iconset" -o "$STAGE/Contents/Resources/AppIcon.icns"
# SIGNED WITH THE ONE LOCAL IDENTITY, never ad hoc: macOS keys an ad hoc app's
# Accessibility permission to its code's hash, so every deploy would lose the
# permission the Slack notification closer needs (bin/lib-signing.sh).
# shellcheck source=lib-signing.sh
. "$ROOT/bin/lib-signing.sh"
IDENTITY="$(local_signing_identity "$ROOT")"
codesign --force --sign "$IDENTITY" "$STAGE"

mkdir -p "$(dirname "$OUT")"
rm -rf "$OUT.new"
cp -R "$STAGE" "$OUT.new"
rm -rf "$OUT"
mv "$OUT.new" "$OUT"
echo "[build-launcher] built $OUT"
STRAY="$(dirname "$OUT")/Zettel.app"
if [ "$STRAY" != "$OUT" ] && [ -e "$STRAY" ]; then
    rm -rf "$STRAY"
    echo "[build-launcher] removed the stray $STRAY, which macOS would list beside the installed Zettel"
fi

[ "$INSTALL" -eq 1 ] || exit 0
DEST="$APPS/Zettel.app"
mkdir -p "$APPS"
rm -rf "$DEST.new" "$DEST.old"
cp -R "$OUT" "$DEST.new"
[ ! -e "$DEST" ] || mv "$DEST" "$DEST.old"
mv "$DEST.new" "$DEST"
rm -rf "$DEST.old"
"$LSREGISTER" -f "$DEST"
echo "[build-launcher] installed $DEST"
# The launcher is macOS's alone, so its service manager is launchd's.
# shellcheck source=lib-service.sh
. "$ROOT/bin/lib-service.sh"
SERVICE_PLATFORM=darwin
if service_held "$LABEL"; then
    service_restart "$LABEL"
    echo "[build-launcher] restarted $LABEL onto the new build"
fi
