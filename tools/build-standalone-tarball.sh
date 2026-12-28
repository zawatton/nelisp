#!/usr/bin/env bash
# tools/build-standalone-tarball.sh — zero-Rust standalone tarball
#
# Produces a no-Rust bundle containing the pure-elisp standalone reader:
#   bin/nelisp   (built by `make standalone-reader` on POSIX targets)
#   bin/nelisp.exe on windows-x86_64
#   src/nelisp*.el
#   scripts/*.el
#   lisp/*.el
#   README.org (or README-stage-d.org)
#   install.sh
#   VERSION / PLATFORM / MANIFEST.txt
#
# The script always rebuilds the standalone reader for the requested platform
# before staging the tarball.
#
# Usage:
#   tools/build-standalone-tarball.sh [VERSION] [PLATFORM] [--emacs EMACS] [--project-cli]
# --project-cli adds the Python project frontend on Linux x86_64 and moves
# the standalone reader to libexec/nelisp-runtime. It provisions two reusable
# application runtimes alongside the reader.

set -euo pipefail

default_platform() {
  case "$(uname -s 2>/dev/null || echo)-$(uname -m 2>/dev/null || echo)" in
    Darwin-arm64) echo "macos-aarch64" ;;
    Linux-x86_64) echo "linux-x86_64" ;;
    MINGW*-x86_64|MSYS*-x86_64|CYGWIN*-x86_64) echo "windows-x86_64" ;;
    *) echo "linux-x86_64" ;;
  esac
}

. "$(dirname "${BASH_SOURCE[0]}")/nelisp-version.sh"
VERSION="$(nelisp_version)"
PLATFORM="${NELISP_STANDALONE_TARGET:-$(default_platform)}"
EMACS_BIN="${EMACS:-emacs}"
PROJECT_CLI=0
POSITIONAL=()

while [ "$#" -gt 0 ]; do
  case "$1" in
    --project-cli) PROJECT_CLI=1; shift ;;
    --emacs)
      if [ "$#" -lt 2 ]; then
        echo "usage: $0 [VERSION] [PLATFORM] [--emacs EMACS]" >&2
        exit 2
      fi
      EMACS_BIN="$2"
      shift 2
      ;;
    -h|--help)
      echo "usage: $0 [VERSION] [PLATFORM] [--emacs EMACS] [--project-cli]"
      exit 0
      ;;
    --)
      shift
      while [ "$#" -gt 0 ]; do
        POSITIONAL+=("$1")
        shift
      done
      ;;
    -*)
      echo "usage: $0 [VERSION] [PLATFORM] [--emacs EMACS]" >&2
      exit 2
      ;;
    *)
      POSITIONAL+=("$1")
      shift
      ;;
  esac
done

if [ "${#POSITIONAL[@]}" -gt 2 ]; then
  echo "usage: $0 [VERSION] [PLATFORM] [--emacs EMACS]" >&2
  exit 2
fi
if [ "${#POSITIONAL[@]}" -ge 1 ]; then
  VERSION="${POSITIONAL[0]}"
fi
if [ "${#POSITIONAL[@]}" -ge 2 ]; then
  PLATFORM="${POSITIONAL[1]}"
fi
if [ "$PROJECT_CLI" -eq 1 ] && [ "$PLATFORM" != "linux-x86_64" ]; then
  echo "project CLI bundles currently require linux-x86_64" >&2
  exit 2
fi

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
cd "$REPO_ROOT"

log() { printf "  \033[1;34m==>\033[0m %s\n" "$*"; }
err() { printf "  \033[1;31merror:\033[0m %s\n" "$*" >&2; }

ARTIFACT_NAME="anvil-${VERSION}-${PLATFORM}"
STAGE_DIR="dist/${ARTIFACT_NAME}"
TAR_FILE="dist/${ARTIFACT_NAME}.tar.gz"

log "zero-Rust standalone tarball"
log "  version : $VERSION"
log "  platform: $PLATFORM"
log "  emacs   : $EMACS_BIN"

# 1. Ensure the standalone reader binary is built for the requested platform.
case "$PLATFORM" in
  windows-x86_64)
    STAGED_BIN_NAME="nelisp.exe"
    ;;
  linux-x86_64|macos-aarch64)
    STAGED_BIN_NAME="nelisp"
    ;;
  *)
    err "unsupported platform: $PLATFORM"
    exit 2
    ;;
esac

mkdir -p target
BUILD_DIR="$(mktemp -d "$REPO_ROOT/target/nelisp-release.XXXXXX")"
trap 'rm -rf "$BUILD_DIR"' EXIT
STANDALONE_BIN="$BUILD_DIR/$STAGED_BIN_NAME"
# Keep the running development executable untouched. Unit caches remain shared;
# this isolates executable publication, not concurrent compiler invocations.
log "building standalone reader for $PLATFORM"
# Pass the target as a make VARIABLE, not as a shell environment prefix.
# Command-line make variables are exported to recipe shells; an
# environment prefix is not seen by make under MSYS on Windows, so the
# prefix form silently built the host default (ELF) and the PE check
# below then failed with "standalone binary missing: target/nelisp.exe".
# On Linux and macOS the reader build runs through a wrapper that records
# every repository file it reads: an installed `nelisp build' runs this same
# build, so those files are staged below (vendored GNU sources such as
# loaddefs.el and cl-extra.el included).
build_reads="$BUILD_DIR/build-reads.log"
build_emacs="$EMACS_BIN"
case "$(uname -s)" in
  Linux|Darwin)
    cat > "$BUILD_DIR/record-reads.el" <<'RECORD_READS'
;;; record-reads.el -*- lexical-binding: t -*-
(let ((log (getenv "NELISP_TARBALL_READ_LOG")))
  (when log
    (defvar nelisp-tarball--hashing nil)
    ;; This one reads every vendored source only to hash it, to decide whether
    ;; a bake can be skipped.  Those reads need no file in the bundle.
    (advice-add 'nelisp-standalone-cachekey-bake-input-digest :around
                (lambda (fn &rest args)
                  (let ((nelisp-tarball--hashing t)) (apply fn args))))
    (let ((record (lambda (file)
                    (when (and (stringp file) (not nelisp-tarball--hashing))
                      (write-region (concat (expand-file-name file) "\n") nil log t 'silent)))))
      (dolist (fn '(insert-file-contents insert-file-contents-literally))
        (advice-add fn :before (lambda (file &rest _) (funcall record file))))
      (advice-add 'load :before
                  (lambda (file &rest _)
                    (when (stringp file)
                      (funcall record (locate-file file load-path (get-load-suffixes)))))))))
RECORD_READS
    cat > "$BUILD_DIR/emacs-recording" <<EMACS_RECORDING
#!/bin/sh
if [ "\$1" = --batch ] && [ "\$2" = -Q ]; then
  shift 2
  NELISP_TARBALL_READ_LOG="$build_reads" exec "$EMACS_BIN" --batch -Q -l "$BUILD_DIR/record-reads.el" "\$@"
fi
exec "$EMACS_BIN" "\$@"
EMACS_RECORDING
    chmod +x "$BUILD_DIR/emacs-recording"
    build_emacs="$BUILD_DIR/emacs-recording"
    ;;
esac
: > "$build_reads"
make standalone-reader EMACS="$build_emacs" NELISP_STANDALONE_TARGET="$PLATFORM" \
  NELISP_STANDALONE_READER_OUTPUT="$STANDALONE_BIN"
[[ -f "$STANDALONE_BIN" ]] || { err "standalone binary missing: $STANDALONE_BIN"; exit 1; }

# 2. Stage the tarball directory.
rm -rf "$STAGE_DIR"
mkdir -p "$STAGE_DIR/bin" "$STAGE_DIR/src" "$STAGE_DIR/scripts" "$STAGE_DIR/lisp" \
  "$STAGE_DIR/tools/ai" "$STAGE_DIR/docs" \
  "$STAGE_DIR/packages/nelisp-eventloop/src" "$STAGE_DIR/packages/nelisp-process-adapter/src"

# bin/ — standalone reader binary.
cp "$STANDALONE_BIN" "$STAGE_DIR/bin/$STAGED_BIN_NAME"
if [[ "$STAGED_BIN_NAME" = "nelisp" ]]; then
  chmod +x "$STAGE_DIR/bin/nelisp"
fi
if [[ "$PLATFORM" = "macos-aarch64" && "$(uname -s)" = "Darwin" && "$(uname -m)" = "arm64" ]]; then
  if ! command -v codesign >/dev/null 2>&1; then
    err "codesign is required to build a runnable macOS arm64 tarball"
    exit 1
  fi
  log "ad-hoc signing bin/nelisp for macOS arm64"
  codesign -f -s - "$STAGE_DIR/bin/nelisp" >/dev/null
fi

# Elisp sources.
cp src/nelisp*.el "$STAGE_DIR/src/"
[[ -d scripts ]] && cp scripts/*.el "$STAGE_DIR/scripts/" 2>/dev/null || true
[[ -d lisp ]] && cp lisp/*.el "$STAGE_DIR/lisp/" 2>/dev/null || true
# An installed `nelisp build' runs the reader build, whose rooted-protocol
# preflight (`nelisp-standalone--rooted-protocol-preflight') also requires
# scripts/*.py and templates/*.in.
cp scripts/*.py "$STAGE_DIR/scripts/"
mkdir -p "$STAGE_DIR/templates"
cp templates/* "$STAGE_DIR/templates/"
# The bundled reader's development entry point is intentionally small: keep
# the launcher and its usage contract alongside the copied Lisp sources so a
# relocated extraction can start a normal REPL without a checkout.
cp tools/ai/nelisp-ai.sh "$STAGE_DIR/tools/ai/nelisp-ai.sh"
chmod +x "$STAGE_DIR/tools/ai/nelisp-ai.sh"
cp tools/ai/README.md "$STAGE_DIR/tools/ai/README.md"
cp docs/repl-development.md "$STAGE_DIR/docs/repl-development.md"
# These two runtime support packages are the only package sources pulled by
# the artifact-command REPL bootstrap; keep the bundle focused instead of
# copying the repository's complete package tree.
cp packages/nelisp-eventloop/src/*.el "$STAGE_DIR/packages/nelisp-eventloop/src/"
cp packages/nelisp-process-adapter/src/*.el "$STAGE_DIR/packages/nelisp-process-adapter/src/"
# The REPL entry point regenerates its runtime with
# `nelisp-standalone--artifact-command-runtime-src', which also reads
# vendored GNU sources and other package files.  Stage every repository file
# that generator reads (relative paths kept), as recorded from one run here,
# so the list follows the generator instead of a hand-kept copy.  target/
# caches are left out: the generator rebuilds what they hold.
runtime_inputs="$BUILD_DIR/runtime-inputs.txt"
"$EMACS_BIN" --batch -Q -L lisp -L src -L scripts --eval '(setq load-prefer-newer t)' \
  --eval '(progn
            (defvar nelisp-tarball--read nil)
            (dolist (fn (list (quote insert-file-contents) (quote insert-file-contents-literally)))
              (advice-add fn :before
                          (lambda (file &rest _)
                            (push (expand-file-name file) nelisp-tarball--read))))
            (require (quote nelisp-standalone-build))
            (nelisp-standalone--artifact-command-runtime-src t)
            (let ((root (file-name-as-directory (expand-file-name default-directory))))
              (dolist (file (delete-dups (append nelisp-tarball--read
                                                 (mapcar (function car) load-history))))
                (when (and (stringp file) (string-prefix-p root file) (file-regular-p file))
                  (let ((relative (file-relative-name file root)))
                    (unless (string-prefix-p "target/" relative)
                      (princ (concat relative "\n"))))))))' \
  > "$runtime_inputs" 2>/dev/null \
  || { err "listing the REPL runtime generator's inputs failed"; exit 1; }
[[ -s "$runtime_inputs" ]] || { err "the REPL runtime generator read no repository files"; exit 1; }
# The runtime then loads more files when the REPL boots (`require' of
# vendored GNU libraries and packages).  Boot it once with the binary just
# built and add every repository file in its `load-history'.  This runs the
# binary, so only where it runs natively with POSIX fifos (Linux, macOS); MSYS
# fifos give an instant EOF, so a Windows bundle carries the generator's list
# only.
root_prefix="$REPO_ROOT/"
case "$(uname -s)" in
  Linux|Darwin) boot_inputs=1 ;;
  *) boot_inputs=0; log "skipping the REPL boot list on $(uname -s)" ;;
esac
if [ "$boot_inputs" -eq 1 ]; then
printf '%s\n' \
  '(dolist (e load-history) (when (stringp (car e)) (princ (concat "NELISP-TARBALL-LOADED " (car e) "\n"))))' \
  '(exit 0)' \
  | NELISP_BIN="$STANDALONE_BIN" EMACS="$EMACS_BIN" tools/ai/nelisp-ai.sh repl 2>/dev/null \
  | sed -n 's/^NELISP-TARBALL-LOADED //p' \
  | while IFS= read -r loaded; do
      case "$loaded" in
        "$root_prefix"target/*) ;;
        "$root_prefix"*) printf '%s\n' "${loaded#"$root_prefix"}" ;;
      esac
    done > "$runtime_inputs.boot"
grep -q '^vendor/' "$runtime_inputs.boot" \
  || { err "booting the REPL runtime recorded no vendored library"; exit 1; }
sort -u -o "$runtime_inputs" "$runtime_inputs" "$runtime_inputs.boot"
fi
# Files the reader build read (see the wrapper above), minus target/.
if [ -s "$build_reads" ]; then
  sort -u "$build_reads" | while IFS= read -r read_file; do
    case "$read_file" in
      "$root_prefix"target/*) ;;
      "$root_prefix"*) if [ -f "$read_file" ]; then printf '%s\n' "${read_file#"$root_prefix"}"; fi ;;
    esac
  done > "$runtime_inputs.build"
  sort -u -o "$runtime_inputs" "$runtime_inputs" "$runtime_inputs.build"
fi
while IFS= read -r input; do
  mkdir -p "$STAGE_DIR/$(dirname "$input")"
  cp "$input" "$STAGE_DIR/$input"
done < "$runtime_inputs"
log "staged $(wc -l < "$runtime_inputs") REPL runtime and reader build inputs"

STAGED_RUNTIME_PATH="bin/$STAGED_BIN_NAME"
if [ "$PROJECT_CLI" -eq 1 ]; then
  mkdir -p "$STAGE_DIR/libexec"
  mv "$STAGE_DIR/bin/nelisp" "$STAGE_DIR/libexec/nelisp-runtime"
  cp "$STANDALONE_BIN.cold" "$STAGE_DIR/libexec/nelisp-runtime.cold"
  STAGED_RUNTIME_PATH="libexec/nelisp-runtime"
  bash tools/build-project-runtime.sh "$EMACS_BIN" "$STAGE_DIR/libexec/nelisp-app-runtime"
  python3 tools/nelisp_project_payload.py "$STAGE_DIR/libexec"
  cp bin/nelisp "$STAGE_DIR/bin/nelisp"
  cp bin/nelisp-lsp "$STAGE_DIR/bin/nelisp-lsp"
  cp tools/nelisp-project.py tools/nelisp_*.py "$STAGE_DIR/tools/"
  cp docs/project-cli.md docs/package-resolution.md docs/strategy-implementation.md \
    docs/nelisp-strategy.org docs/language-server.md "$STAGE_DIR/docs/"
fi

# Docs + version stamps.
[[ -f LICENSE ]] && cp LICENSE "$STAGE_DIR/"
if [[ -f README-stage-d-v3.0.org ]]; then
  cp README-stage-d-v3.0.org "$STAGE_DIR/README.org"
elif [[ -f README-stage-d.org ]]; then
  cp README-stage-d.org "$STAGE_DIR/README.org"
elif [[ -f README.org ]]; then
  cp README.org "$STAGE_DIR/README.org"
fi
cat >> "$STAGE_DIR/README.org" <<EOF

* Using the bundled REPL development entry point

From the extracted bundle directory, run:

#+begin_src sh
NELISP_BIN=$STAGED_RUNTIME_PATH tools/ai/nelisp-ai.sh repl
#+end_src

This launcher requires a host Emacs to generate the REPL support runtime.
For the Windows bundle, use =NELISP_BIN=bin/nelisp.exe= in a POSIX shell.
Native runtime rebuild, native artifact checks, and repository-wide checks
require a source checkout; the bundled reader remains usable for normal REPL
development commands.
EOF
if [ "$PROJECT_CLI" -eq 1 ]; then
  cat >> "$STAGE_DIR/README.org" <<'EOF'

* Project commands

Add this installation's =bin/= directory to PATH and run =nelisp new hello=.
Then =cd hello=, =nelisp run=, =nelisp test=, and =nelisp build=.
See =docs/project-cli.md= for prerequisites and the installation contract.
Python 3.11+ is required; builds and source tooling also require host Emacs.
Project builds keep native units in the user's cache, so the installation
can be read-only. See =NELISP_BUILD_CACHE= in the project guide.
EOF
fi
cp release/stage-d-v3.0/install-v3.sh "$STAGE_DIR/install.sh"
chmod +x "$STAGE_DIR/install.sh"
printf "%s\n" "$VERSION" > "$STAGE_DIR/VERSION"
printf "%s\n" "$PLATFORM" > "$STAGE_DIR/PLATFORM"

{
  printf "zero-Rust standalone manifest\n"
  printf "version    %s\n" "$VERSION"
  printf "platform   %s\n" "$PLATFORM"
  printf "standalone %s\n" "$STAGED_RUNTIME_PATH"
  if [ "$PROJECT_CLI" -eq 1 ]; then
    printf "frontend bin/nelisp\n"
  fi
  printf "built      %s\n" "$(date -u +%Y-%m-%dT%H:%M:%SZ)"
} > "$STAGE_DIR/MANIFEST.txt"

# 3. Assemble tarball.
log "assembling tarball"
( cd dist && tar -czf "${ARTIFACT_NAME}.tar.gz" "${ARTIFACT_NAME}/" )

# 4. SHA-256 checksum.
( cd dist && \
    if command -v sha256sum >/dev/null 2>&1; then \
      sha256sum "${ARTIFACT_NAME}.tar.gz" > "${ARTIFACT_NAME}.tar.gz.sha256"; \
    elif command -v shasum >/dev/null 2>&1; then \
      shasum -a 256 "${ARTIFACT_NAME}.tar.gz" > "${ARTIFACT_NAME}.tar.gz.sha256"; \
    else \
      err "neither sha256sum nor shasum found"; \
      exit 1; \
    fi )

# 5. Size cap check (26 MB; raised from 15 MB when the bundle began carrying
#    the vendored sources its REPL entry point reads, then from 17 MB when
#    the reader build began reading the emacs-lib packages, then from 22 MB
#    on 2026-12-28 for the bundled cold-start image; the libraries step is to
#    make that image smaller).
SIZE_BYTES=$(wc -c < "$TAR_FILE" | tr -d ' ')
SIZE_MB=$(( (SIZE_BYTES + 1048575) / 1048576 ))
if (( SIZE_BYTES >= 26 * 1024 * 1024 )); then
  err "tarball exceeds 26 MB cap: ${SIZE_BYTES} bytes"
  exit 2
fi

rm -rf "$STAGE_DIR"

log "built $TAR_FILE ($(du -h "$TAR_FILE" | cut -f1))"
log "checksum: $TAR_FILE.sha256"
log "size cap: OK (< 26 MB; rounded=${SIZE_MB} MiB)"
