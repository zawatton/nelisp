#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-d759cc588.sh -o "$f" && echo "1829331b4fc6d07689f25c0148c0721407fa0cb68ec729971a2d0c7036260215  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
