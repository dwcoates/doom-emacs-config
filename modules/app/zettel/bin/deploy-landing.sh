#!/usr/bin/env bash
# deploy-landing.sh — Zettel's deploy hook (.zettel/lifecycle.yaml).
#
# It asks the daemon to roll out what the deploy landed
# (zettel.v1.RollOutLanding). The daemon owns the rollout itself: run by a
# deploy, the ask is registered and the rollout fires at the deploy's teardown,
# once its report is owed to it; run by a hold's release, with no deploy named,
# the rollout starts at once.
#
# It runs from the repository's main checkout root, which is where the front
# door below is the deployed build's.
#
# A deploy's ask names its ledger and DIALS THE DAEMON RUNNING THE DEPLOY
# (ZETTEL_DEPLOY_DAEMON): mid-handover the address file can name the other
# daemon, which knows no such deploy and refuses it.
set -euo pipefail

FRONT_DOOR="modules/app/zettel/skills/zettel-workspaces/zettel"
args=(runtime roll-out-landing)
if [ -n "${ZETTEL_DEPLOY_LEDGER:-}" ]; then
    args+=(-deploy "$ZETTEL_DEPLOY_LEDGER")
fi
if [ -n "${ZETTEL_DEPLOY_DAEMON:-}" ]; then
    args+=(-daemon "$ZETTEL_DEPLOY_DAEMON")
fi
exec "$FRONT_DOOR" "${args[@]}"
