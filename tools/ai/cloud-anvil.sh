#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-3baf83e1f.sh -o "$f" && echo "29e3ecf6864422eacce34996e5b374b63afc539e78e2a43724beb93d0400ba9c  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
