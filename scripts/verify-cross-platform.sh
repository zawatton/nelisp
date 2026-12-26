#!/usr/bin/env bash
# Cross-PC verification script for NeLisp — Linux / macOS
# Usage: bash scripts/verify-cross-platform.sh [--parallel-jobs N] [--skip-native-smokes] [--build-only-standalone-smokes] [--include-tarball] [--phases LIST]
# --phases is a comma list of `reader' (OS compat, self-host, reader smoke,
# tarball, installer), `eval' (parallel build, eval smoke) and `cache' (cache
# identity smoke); default `all'.  CI runs them as separate jobs.
# A phase reuses a binary built earlier in this run only when the build stamp
# (tools/nelisp-standalone-reader-build.sh) proves it up to date; otherwise it
# builds.
# Expected: last line = "=== Cross-platform verify PASS ==="
set -euo pipefail

# One version for the whole run.  The tarball is built under this name and
# the installer smoke looks for it under the same name; they used to be
# separate literals and drifted apart at the v1.0.1 bump.
. "$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/tools/nelisp-version.sh"
NELISP_RELEASE_VERSION="$(nelisp_version)"

REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$REPO_ROOT"
# Tracked .pyc files would dirty the tree and change the stamp key mid-run.
export PYTHONDONTWRITEBYTECODE=1
EMACS="${EMACS:-emacs}"
PARALLEL_JOBS=0
SKIP_NATIVE_SMOKES=0
BUILD_ONLY_STANDALONE_SMOKES=0
INCLUDE_TARBALL=0
PHASES=all

phase() {
  case ",$PHASES," in
    *,all,*|*",$1,"*) return 0 ;;
    *) return 1 ;;
  esac
}

# Always build (NELISP_STANDALONE_FORCE_REBUILD) and record a stamp for the
# eval binary, so that the eval smoke can prove it is the same build.
stamped_parallel_build() {
  local target="$1" out="$2"
  NELISP_STANDALONE_FORCE_REBUILD=1 NELISP_FORM_OP=+ NELISP_FORM_A=1 NELISP_FORM_B=2 \
    bash tools/nelisp-standalone-reader-build.sh --target "$target" \
    --output "$out" --emacs "$EMACS" -- \
    tools/build-standalone-parallel.sh --jobs "$PARALLEL_JOBS" --target "$target" --emacs "$EMACS"
}

default_parallel_jobs() {
  local cpus=2
  if command -v nproc >/dev/null 2>&1; then
    cpus="$(nproc)"
  elif [ "$(uname -s)" = "Darwin" ]; then
    cpus="$(sysctl -n hw.ncpu 2>/dev/null || echo 2)"
  fi
  if [ "$cpus" -lt 2 ]; then
    echo 1
  else
    echo 2
  fi
}

run_posix_standalone_install_smoke() {
  local label="$1" root prefix output code
  root="$(mktemp -d -t nelisp-install-smoke-XXXXXX)"
  prefix="$root/install"
  (
    trap 'rm -rf "$root"' EXIT
    release/stage-d-v3.0/install-v3.sh --version "$NELISP_RELEASE_VERSION" \
      --from "$(pwd)/dist" --prefix "$prefix"
    set +e
    output="$("$prefix/bin/nelisp" --eval "(+ 40 2)")"
    code=$?
    set -e
    if [ "$code" -ne 0 ]; then
      echo "verify-cross-platform: $label installed nelisp exited $code" >&2
      printf '%s\n' "$output" >&2
      exit 1
    fi
    if [ "$output" != "42" ]; then
      echo "verify-cross-platform: $label installed nelisp output mismatch" >&2
      printf 'expected: 42\nactual  : %s\n' "$output" >&2
      exit 1
    fi
    echo "[installer] PASS: $label installed bin/nelisp --eval -> 42"
  )
}

while [ "$#" -gt 0 ]; do
  case "$1" in
    --emacs) EMACS="$2"; shift 2 ;;
    --parallel-jobs|--jobs|-j) PARALLEL_JOBS="$2"; shift 2 ;;
    --skip-native-smokes) SKIP_NATIVE_SMOKES=1; shift ;;
    --build-only-standalone-smokes) BUILD_ONLY_STANDALONE_SMOKES=1; shift ;;
    --include-tarball) INCLUDE_TARBALL=1; shift ;;
    --phases) PHASES="$2"; shift 2 ;;
    -h|--help)
      echo "usage: $0 [--emacs EMACS] [--parallel-jobs N] [--skip-native-smokes] [--build-only-standalone-smokes] [--include-tarball] [--phases all|reader,eval,cache]"
      exit 0
      ;;
    *) echo "usage: $0 [--emacs EMACS] [--parallel-jobs N] [--skip-native-smokes] [--build-only-standalone-smokes] [--include-tarball] [--phases LIST]" >&2; exit 2 ;;
  esac
done

case "$PARALLEL_JOBS" in
  ''|*[!0-9]*)
    echo "verify-cross-platform: --parallel-jobs must be a non-negative integer: $PARALLEL_JOBS" >&2
    exit 2
    ;;
esac

IFS=, read -r -a requested_phases <<<"$PHASES"
[ "${#requested_phases[@]}" -gt 0 ] || { echo "verify-cross-platform: --phases is empty" >&2; exit 2; }
for p in "${requested_phases[@]}"; do
  case "$p" in
    all|reader|eval|cache) ;;
    *) echo "verify-cross-platform: unknown phase '$p' (all|reader|eval|cache)" >&2; exit 2 ;;
  esac
done

if [ "$PARALLEL_JOBS" -le 0 ]; then
  PARALLEL_JOBS="$(default_parallel_jobs)"
fi

echo "--- Platform info ---"
uname -a
"$EMACS" --version | head -1

if [ "$(uname -s)" = "Darwin" ]; then
  # Everything under this branch targets macos-aarch64.  macOS x86_64
  # (Intel) is not supported, so fail loudly rather than cross-build.
  if [ "$(uname -m)" != "arm64" ]; then
    echo "verify-cross-platform: macOS x86_64 (Intel) is not supported; use an arm64 Mac" >&2
    exit 2
  fi

  echo ""
  echo "--- make compile (byte-compile elisp) ---"
  make EMACS="$EMACS" compile 2>&1 | tail -5

  if [ "$SKIP_NATIVE_SMOKES" -eq 0 ] && phase reader; then
    echo ""
    echo "--- macOS arm64 Mach-O self-host smoke ---"
    tools/macos-selfhost-test.sh --emacs "$EMACS"

    echo ""
    echo "--- macOS OS compatibility ERT smoke ---"
    tools/macos-os-compat-test.sh --emacs "$EMACS"
  fi

  if phase eval; then
    echo ""
    echo "--- macOS standalone parallel build (zero-Rust) ---"
    stamped_parallel_build macos-aarch64 "$REPO_ROOT/target/nelisp-standalone-eval"

    echo ""
    echo "--- macOS standalone eval native smoke ---"
    if [ "$BUILD_ONLY_STANDALONE_SMOKES" -eq 1 ]; then
      tools/macos-standalone-eval-test.sh --emacs "$EMACS" --reuse-stamped --build-only
    else
      tools/macos-standalone-eval-test.sh --emacs "$EMACS" --reuse-stamped
    fi
  fi

  if phase cache; then
    echo ""
    echo "--- macOS standalone cache identity smoke ---"
    tools/macos-standalone-cache-identity-test.sh --emacs "$EMACS"
  fi

  if phase reader; then
    echo ""
    echo "--- macOS standalone reader native smoke ---"
    if [ "$BUILD_ONLY_STANDALONE_SMOKES" -eq 1 ]; then
      tools/macos-standalone-reader-test.sh --emacs "$EMACS" --build-only
    else
      tools/macos-standalone-reader-test.sh --emacs "$EMACS"
    fi
  fi

  if [ "$INCLUDE_TARBALL" -eq 1 ] && phase reader; then
    echo ""
    echo "--- macOS standalone tarball smoke ---"
    tools/build-standalone-tarball.sh "$NELISP_RELEASE_VERSION" macos-aarch64 --emacs "$EMACS"
    if [ "$BUILD_ONLY_STANDALONE_SMOKES" -eq 1 ]; then
      tools/verify-standalone-tarball.sh "$NELISP_RELEASE_VERSION" macos-aarch64 --layout-only
    else
      tools/verify-standalone-tarball.sh "$NELISP_RELEASE_VERSION" macos-aarch64
    fi

    if [ "$BUILD_ONLY_STANDALONE_SMOKES" -eq 0 ]; then
      echo ""
      echo "--- macOS standalone installer smoke ---"
      run_posix_standalone_install_smoke macos-aarch64
    fi
  fi

  echo ""
  echo "=== Cross-platform verify PASS ==="
  exit 0
fi

echo ""
echo "--- make compile (byte-compile elisp) ---"
make EMACS="$EMACS" compile 2>&1 | tail -5

if [ "$SKIP_NATIVE_SMOKES" -eq 0 ] && phase reader; then
  echo ""
  echo "--- Linux OS compatibility ERT smoke ---"
  tools/linux-os-compat-test.sh --emacs "$EMACS"

  echo ""
  echo "--- Linux x86_64 ELF self-host smoke ---"
  tools/selfhost-test.sh --emacs "$EMACS"
fi

if phase eval; then
  echo ""
  echo "--- Linux standalone parallel build (zero-Rust) ---"
  stamped_parallel_build linux-x86_64 "$REPO_ROOT/target/nelisp-standalone-eval"

  echo ""
  echo "--- Linux standalone eval native smoke ---"
  tools/linux-standalone-eval-test.sh --emacs "$EMACS" --reuse-stamped
fi

if phase cache; then
  echo ""
  echo "--- Linux standalone cache identity smoke ---"
  tools/linux-standalone-cache-identity-test.sh --emacs "$EMACS"
fi

if phase reader; then
  echo ""
  echo "--- Linux standalone reader native smoke ---"
  tools/linux-standalone-reader-test.sh --emacs "$EMACS" --reuse-stamped
fi

if [ "$INCLUDE_TARBALL" -eq 1 ] && phase reader; then
  echo ""
  echo "--- Linux standalone tarball smoke ---"
  tools/build-standalone-tarball.sh "$NELISP_RELEASE_VERSION" linux-x86_64 --emacs "$EMACS"
  tools/verify-standalone-tarball.sh "$NELISP_RELEASE_VERSION" linux-x86_64

  echo ""
  echo "--- Linux standalone installer smoke ---"
  run_posix_standalone_install_smoke linux-x86_64
fi

echo ""
echo "=== Cross-platform verify PASS ==="
