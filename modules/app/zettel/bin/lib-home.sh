#!/usr/bin/env bash

# lib-home.sh — where Zettel keeps everything it installs or stores.
#
# The shell's one resolver of proto/vocab/home.json's contract, which the
# other runtimes' resolvers are asserted against too. No other script joins a
# default path of its own (test-lib-home.sh).
#
# Each function prints its answer, or says why it has none on stderr and
# returns non-zero: a caller under `set -e` assigns it on a line of its own,
# so a refusal ends the script.

# zettel_home_default: the platform's own home, under $HOME.
zettel_home_default() {
    local platform="${ZETTEL_SERVICE_PLATFORM:-}"
    [ -n "$platform" ] || platform="$(uname -s | tr '[:upper:]' '[:lower:]')"
    case "${HOME:-}" in
        /*) ;;
        *) echo "lib-home: HOME is '${HOME:-}', no absolute path to put Zettel's home under; set HOME or ZETTEL_HOME" >&2; return 1 ;;
    esac
    case "$platform" in
        darwin) printf '%s\n' "$HOME/Library/Application Support/Zettel" ;;
        linux) printf '%s\n' "$HOME/.local/share/zettel" ;;
        *) echo "lib-home: Zettel has no default home on $platform; set ZETTEL_HOME" >&2; return 1 ;;
    esac
}

# zettel_home: the home itself, with no trailing slash.
zettel_home() {
    case "${ZETTEL_HOME:-}" in
        "") zettel_home_default ;;
        /*)
            local home="$ZETTEL_HOME"
            while [ "${home%/}" != "$home" ] && [ "$home" != / ]; do home="${home%/}"; done
            printf '%s\n' "$home"
            ;;
        *) echo "lib-home: ZETTEL_HOME is '$ZETTEL_HOME', which is not an absolute path" >&2; return 1 ;;
    esac
}

# zettel_state_dir: the daemon's state directory.
zettel_state_dir() {
    local home
    case "${ZETTEL_STATE_DIR:-}" in
        "") home="$(zettel_home)" || return; printf '%s/state\n' "$home" ;;
        /*) printf '%s\n' "$ZETTEL_STATE_DIR" ;;
        *) echo "lib-home: ZETTEL_STATE_DIR is '$ZETTEL_STATE_DIR', which is not an absolute path" >&2; return 1 ;;
    esac
}

# zettel_home_hash: the hex SHA-256 of a home that is not the platform's own,
# which keeps that install apart from another's; nothing for the default home.
zettel_home_hash() {
    local home default sum
    home="$(zettel_home)" || return
    if default="$(zettel_home_default 2>/dev/null)" && [ "$home" = "$default" ]; then
        return
    fi
    if command -v shasum >/dev/null 2>&1; then
        sum="$(printf '%s' "$home" | shasum -a 256)" || return
    else
        sum="$(printf '%s' "$home" | sha256sum)" || return
    fi
    printf '%s\n' "${sum%% *}"
}

# zettel_label_suffix: what keeps this install's service labels apart from
# another install's: empty for the default home, else a dot and eight hex
# digits of the home's SHA-256.
zettel_label_suffix() {
    local hash
    hash="$(zettel_home_hash)" || return
    [ -z "$hash" ] || printf '.%s\n' "${hash:0:8}"
}

# zettel_app APP: where the app the manifests name APP stands: APP itself for
# the default home, else under the home's own Applications folder.
zettel_app() {
    local hash home
    hash="$(zettel_home_hash)" || return
    if [ -z "$hash" ]; then printf '%s\n' "$1"; return; fi
    home="$(zettel_home)" || return
    printf '%s/Applications/%s\n' "$home" "$(basename "$1")"
}

# zettel_applications: the folder Zettel.app is installed in, on the same rule.
zettel_applications() {
    local app
    app="$(zettel_app "$HOME/Applications/Zettel.app")" || return
    dirname "$app"
}

# zettel_metrics_port: the loopback port this install's metrics store listens on.
zettel_metrics_port() {
    local hash
    hash="$(zettel_home_hash)" || return
    if [ -z "$hash" ]; then echo 8428; else echo $((20000 + 16#${hash:0:4} % 10000)); fi
}
