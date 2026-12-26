#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-7ee506485.sh -o "$f" && echo "0dcb083fa6061c5cb441cafd0dc961e6874edb3b344874cba249df9c131406c5  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
