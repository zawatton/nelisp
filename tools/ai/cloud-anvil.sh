#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-034a3d266.sh -o "$f" && echo "b4d0cd4744006a852803561a8d970ef09b88b5ac507baa5621945dd8ec80dd81  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
