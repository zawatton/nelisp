#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-9f366b1e6.sh -o "$f" && echo "1ee965e06690fc430b5c4ea59d96d09e989028b7e51dfd2eaf9e683d8929feca  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
