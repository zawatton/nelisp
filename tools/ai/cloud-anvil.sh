#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-76a2ecb86.sh -o "$f" && echo "fdd4f80f9d9201d7f5d8d8de8add06d5b7f4c5e2da50bcf2e5bf33bad7071acd  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
