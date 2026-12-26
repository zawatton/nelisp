#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-80cd035ce.sh -o "$f" && echo "1bdf4fb23685cc1acedcb08665252a954e590bf7febb25b26390fe299641ca62  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
