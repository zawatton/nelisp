#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-391c83f82.sh -o "$f" && echo "5a245a02bceee5acde7b1c6430d287db86aa89b0c37f96f5ccffc8a97f2c678c  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
