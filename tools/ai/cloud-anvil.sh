#!/bin/bash
# MCP server "anvil" of a Claude cloud session: edit, search and Elisp tools of zawatton/anvil.el (develop).
[ "${CLAUDE_CODE_REMOTE:-}" = true ] || [ -d /opt/anvil-cloud ] || { echo "cloud-anvil: only for cloud sessions" >&2; exit 1; }
f=$(mktemp); curl -fsSL --retry 3 https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187/anvil-setup-d757c1222.sh -o "$f" && echo "9c764b43b8b2fae38a59b84501ccf4018c88f61e2b3a443b88208b32dd319e2e  $f" | sha256sum -c --quiet >&2 && exec bash "$f" serve
