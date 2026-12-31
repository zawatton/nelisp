#!/usr/bin/env bash
# How many shards does this run's gate-mutation sweep need?
#
#   ci-mutation-plan.sh EVENT [BEFORE]   prints "count=N" and "shards=[0,...]"
#
# A push or pull request runs only the related rows, usually none to a few:
# sixteen jobs for them only take runner slots from the long ERT jobs.  The
# count is the smallest one that keeps every shard within SHARD_SECONDS by the
# committed row weights.  Every other event, and any failure here, gives 20 (16 until 2026-12-31: a slow runner took 1.7x
# the weights, and rows were left without a start).
set -u
event=${1:?usage: $0 EVENT [BEFORE]} before=${2:-}
SHARD_SECONDS=900 count=20
case "$event" in
  push|pull_request)
    git fetch --quiet origin main 2>/dev/null || git fetch --quiet origin master 2>/dev/null || true
    # Same base as the selection step of the shards.  No base: a full sweep.
    for b in ${before:-origin/main origin/master}; do
      if base=$(git merge-base HEAD "$b" 2>/dev/null); then
        out=$(NELISP_GATE_MUTATION_BASE="$base" NELISP_GATE_MUTATION_PLAN=$SHARD_SECONDS \
              bash "$(dirname "$0")/nelisp-gate-mutation.sh" 2>&1) || out=
        if n=$(grep -oE '^gate-mutation: plan [0-9]+ shard' <<<"$out" | grep -oE '[0-9]+'); then
          count=$n
        elif grep -q '^GATE-SKIP ' <<<"$out"; then
          count=1
        fi
        break
      fi
    done ;;
esac
echo "count=$count"
echo "shards=[$(seq -s, 0 $((count - 1)))]"
