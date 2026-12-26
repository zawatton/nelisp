#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup.sh -o "$f" && echo "3b9d33fb52444cf5a761fd7b567ee35b4045bdb76abb806669b171c66a1b5b2b  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
