#!/usr/bin/env bash
# macOS standalone eval cache identity smoke.
#
# Builds the standalone eval binary once from a clean macOS target cache,
# builds it again from cached units, and verifies both Mach-O images are
# byte-stable.  No Rust toolchain is used.
set -euo pipefail

EMACS="${EMACS:-emacs}"
TARGET=""

while [ "$#" -gt 0 ]; do
  case "$1" in
    --emacs) EMACS="$2"; shift 2 ;;
    --target) TARGET="$2"; shift 2 ;;
    -h|--help) echo "usage: $0 [--emacs EMACS] [--target macos-aarch64]"; exit 0 ;;
    *) echo "usage: $0 [--emacs EMACS] [--target macos-aarch64]" >&2; exit 2 ;;
  esac
done

REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$REPO_ROOT"

if [ -z "$TARGET" ]; then
  case "$(uname -s 2>/dev/null || echo)-$(uname -m 2>/dev/null || echo)" in
    Darwin-arm64) TARGET="macos-aarch64" ;;
    Darwin-x86_64)
      echo "[macos-standalone-cache-identity] FAIL: macOS x86_64 (Intel) is not supported; use an arm64 Mac" >&2
      exit 2 ;;
    *) TARGET="macos-aarch64" ;;
  esac
fi

echo "--- macOS standalone cache identity smoke ---"
uname -a
"$EMACS" --version | head -1

export NELISP_STANDALONE_TARGET="$TARGET"
export NELISP_FORM_OP="+"
export NELISP_FORM_A="1"
export NELISP_FORM_B="2"

case "$TARGET" in
  # `nelisp-standalone--output-path' keeps the macOS arm64 eval binary at the
  # short `target/nelisp-standalone-eval' name -- only cross-built targets get
  # an arch suffix, and aarch64 is the host arch here (same rule the reader
  # smoke documents for `target/nelisp').
  macos-aarch64) EXE="$REPO_ROOT/target/nelisp-standalone-eval" ;;
  *) echo "[macos-standalone-cache] FAIL: unsupported target $TARGET" >&2; exit 2 ;;
esac
CACHE_DIR="$REPO_ROOT/target/standalone-units/$TARGET"

# The build adds mode suffixes to the directory name (`-tco' by default,
# `-dyn', `-reload'): clear every variant, or the "fresh" build is a cached one.
clear_unit_cache() {
  rm -rf "$CACHE_DIR" "$CACHE_DIR"-*
}
# Units in any variant directory; 0 after a clear, more after a real build.
count_units() {
  find "$CACHE_DIR" "$CACHE_DIR"-* -name '*.unit' 2>/dev/null | wc -l | tr -d ' '
}

clear_unit_cache
rm -f "$EXE"

sha256_file() {
  if command -v shasum >/dev/null 2>&1; then
    shasum -a 256 "$1" | awk '{print $1}'
  elif command -v sha256sum >/dev/null 2>&1; then  # macos-ok: probed
    sha256sum "$1" | awk '{print $1}'  # macos-ok: probed
  else
    openssl dgst -sha256 "$1" | awk '{print $NF}'
  fi
}

build_eval() {
  local label="$1"
  "$EMACS" --batch -Q -L lisp -L src -L scripts \
    --eval '(setq load-prefer-newer t)' \
    -l nelisp-standalone-build \
    -f nelisp-standalone-build
  if [ ! -f "$EXE" ]; then
    echo "[macos-standalone-cache] FAIL: $label missing $EXE"
    exit 1
  fi
}

build_eval fresh
if [ "$(count_units)" -eq 0 ]; then
  echo "[macos-standalone-cache] FAIL: the fresh build left no unit under $CACHE_DIR*; this test clears the wrong directory"
  exit 1
fi
FRESH_HASH="$(sha256_file "$EXE")"

build_eval cached
CACHED_HASH="$(sha256_file "$EXE")"

if [ "$FRESH_HASH" != "$CACHED_HASH" ]; then
  echo "[macos-standalone-cache] FAIL: fresh/cache hash mismatch"
  echo "  fresh: $FRESH_HASH"
  echo "  cached: $CACHED_HASH"
  exit 1
fi

echo "[macos-standalone-cache] PASS: fresh/cache SHA256 $FRESH_HASH"
