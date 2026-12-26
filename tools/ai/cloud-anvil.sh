#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-d0aa327a9.sh -o "$f" && echo "eb404e7d06f875011b37ad158100228e23a5b5b5991447d1249c5fc9494dd86e  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
