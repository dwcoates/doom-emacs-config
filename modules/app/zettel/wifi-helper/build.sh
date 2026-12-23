#!/usr/bin/env bash
# Builds Zettel's Wi-Fi helper app (main.swift, args.swift, standing.swift, seats.swift, hotspot.swift,
# sharing.swift) into OUT (default
# ZettelWifi.app in Zettel's home), signed with the local identity (bin/lib-signing.sh) so macOS can hold its
# Location Services permission against a stable identity.
#
# THE APP CARRIES THE HASH OF ITS SOURCES (Contents/Resources/source-sha256,
# source_hash below), which the installer's app_build check compares with the
# checkout's: a rebuild re-signs the app and macOS may ask for the permission
# again, so the installer rebuilds only when the sources changed.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"

# source_hash DIR: the one hash of the helper's sources, the installer's
# (bin/requirements.sh, check_app_build) and the build's alike.
source_hash() {
  cat "$1/main.swift" "$1/args.swift" "$1/standing.swift" "$1/seats.swift" "$1/hotspot.swift" "$1/sharing.swift" \
    "$1/Info.plist" "$1/build.sh" | shasum -a 256 | cut -d' ' -f1
}
if [ "${1:-}" = --source-hash ]; then
  source_hash "$here"
  exit 0
fi
# compile_app BINARY: every helper source compiled into BINARY, with the flags
# the app ships with. THE ONE COMPILE of the helper: the build below and the
# harness's whole-app case (bin/test-wifi-helper.sh, --compile-only) both run
# it, so a source only the app's entry compiles (main.swift) can no longer pass
# the per-source unit compiles and fail at deploy (2026-12-01: a closure in
# main.swift without explicit self failed the deploy's wifi step).
compile_app() {
  swiftc -O -swift-version 5 -o "$1" "$here/main.swift" "$here/args.swift" "$here/standing.swift" "$here/seats.swift" \
    "$here/hotspot.swift" "$here/sharing.swift" -framework CoreWLAN -framework CoreLocation
}
# --compile-only BINARY: compile_app alone; nothing is bundled or signed.
if [ "${1:-}" = --compile-only ]; then
  compile_app "${2:?wifi-helper/build.sh: --compile-only needs the binary to write}"
  exit 0
fi
# shellcheck source=../bin/lib-home.sh
. "$here/../bin/lib-home.sh"
zettel="$(zettel_home)"
out="${1:-$zettel/ZettelWifi.app}"
# --reuse APP: an app already built from these same sources (the deploy hands
# the installed one) is copied to OUT as it stands, signature and all. A build
# signs with the local identity's private key, and each use of that key can ask
# for the login keychain's password, so signing runs only when the sources
# changed (2026-11-18: every deploy prompted).
reuse=""
if [ "${2:-}" = --reuse ]; then
  reuse="${3:?wifi-helper/build.sh: --reuse needs the app to reuse}"
fi
if [ -n "$reuse" ] && [ -f "$reuse/Contents/Resources/source-sha256" ] \
  && [ "$(cat "$reuse/Contents/Resources/source-sha256")" = "$(source_hash "$here")" ]; then
  mkdir -p "$(dirname "$out")"
  rm -rf "$out.new"
  ditto "$reuse" "$out.new"
  rm -rf "$out"
  mv "$out.new" "$out"
  echo "wifi-helper/build.sh: reused $reuse, built from the same sources; nothing was signed" >&2
  echo "$out"
  exit 0
fi
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
mkdir -p "$work/ZettelWifi.app/Contents/MacOS"
cp "$here/Info.plist" "$work/ZettelWifi.app/Contents/Info.plist"
compile_app "$work/ZettelWifi.app/Contents/MacOS/zettel-wifi"
mkdir -p "$work/ZettelWifi.app/Contents/Resources"
source_hash "$here" >"$work/ZettelWifi.app/Contents/Resources/source-sha256"
# SIGNED WITH THE ONE LOCAL IDENTITY, never ad hoc: macOS keys an ad hoc
# app's Location Services permission to its code's hash, so every rebuild lost
# it (2026-11-18). A certificate's signature names the certificate, which a
# rebuild keeps. The identity is self-signed, so it is chosen by its hash:
# codesign refuses an untrusted identity by name.
# shellcheck source=../bin/lib-signing.sh
. "$here/../bin/lib-signing.sh"
identity="$(local_signing_identity "$here/..")"
codesign --force --sign "$identity" --identifier com.zettel.wifi "$work/ZettelWifi.app"
mkdir -p "$(dirname "$out")"
rm -rf "$out.new"
mv "$work/ZettelWifi.app" "$out.new"
rm -rf "$out"
mv "$out.new" "$out"
echo "$out"
