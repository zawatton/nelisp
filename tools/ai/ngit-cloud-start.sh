#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 1 ]]; then
  echo "usage: $0 NGIT_TARGET" >&2
  exit 2
fi
nelisp_root=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
target=$(mkdir -p "$1" && cd "$1" && pwd)
ref_root=/tmp/git-ref
ngit_url=https://github.com/zawatton/ngit.git

if [[ ! -x "$ref_root/bin/git" ]] || [[ $($ref_root/bin/git --version) != "git version 2.47.3" ]]; then
  mkdir -p /tmp/ngit-git-src "$ref_root"
  curl -fsSL https://github.com/git/git/archive/refs/tags/v2.47.3.tar.gz -o /tmp/ngit-git-v2.47.3.tar.gz
  tar -xzf /tmp/ngit-git-v2.47.3.tar.gz -C /tmp/ngit-git-src --strip-components=1
  make -C /tmp/ngit-git-src -j prefix="$ref_root" NO_GETTEXT=1 NO_TCLTK=1 all install
fi
if [[ -z "$(ls -A "$target")" ]]; then
  git clone "$ngit_url" "$target"
  git -C "$target" checkout d013948
elif [[ ! -d "$target/.git" ]]; then
  echo "target must be empty or an ngit checkout: $target" >&2
  exit 2
fi
export NGIT_NELISP="${NGIT_NELISP:-$nelisp_root/target/nelisp}"
export NGIT_NELISP_ROOT="$nelisp_root"
export NGIT_NELISP_COMPILER_ROOT="$nelisp_root"
if [[ ! -x "$NGIT_NELISP" ]]; then
  echo "NeLisp binary not found: $NGIT_NELISP" >&2
  exit 2
fi
(cd "$target" && sh tools/build-elc.sh)
cat > "$target/env.sh" <<ENV
export PATH="$ref_root/bin:\$PATH"
export NGIT_NELISP="$NGIT_NELISP"
export NGIT_NELISP_ROOT="$nelisp_root"
export NGIT_NELISP_COMPILER_ROOT="$nelisp_root"
ulimit -v 8388608
export LC_ALL=C
export GIT_CONFIG_GLOBAL=/dev/null
ENV
printf 'ready: %s\n' "$target"
