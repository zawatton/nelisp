#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
set -eu
repo=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
binary=${NELISP_BIN:-$repo/target/nelisp-dynamic}
emacs_bin=${EMACS:-emacs}
repeats=${NC4_REPEATS:-50}
work=$(mktemp -d "${TMPDIR:-/tmp}/nelisp-stage4.XXXXXX")
trap 'rm -rf "$work"' EXIT HUP INT TERM
cd "$work"
mkdir -p build/home build/user build/eln
cc -nostartfiles -shared -Wl,-z,norelro -o "$work/probe.eln" \
   "$repo/test/fixtures/eln-handler/stage4-probe.S" -lc
elf_hash=$(sha256sum "$work/probe.eln" | cut -d ' ' -f1)
hashes=
for symbol in nc4_condition nc4_catch; do
  set -- $(nm -SD "$work/probe.eln" | awk -v sym="$symbol" '$4 == sym { print $1, $2 }')
  objcopy -O binary -j .text "$work/probe.eln" "$work/text"
  text=$(objdump -h "$work/probe.eln" | awk '$2 == ".text" { print $4 }')
  hash=$(dd if="$work/text" bs=1 skip="$((0x$1 - 0x$text))" count="$((0x$2))" 2>/dev/null |
         sha256sum | cut -d ' ' -f1)
  hashes="$hashes $hash"
done

cat > "$work/raiser.el" <<'LISP'
;;; -*- lexical-binding: t -*-
(defvar nc4--data)
(defun nc4--bytecode-signal ()
  (signal 'nc4-signal nc4--data))
LISP
env HOME="$work/build/home" NC4_WORK="$work" "$emacs_bin" -Q --batch \
    -L "$repo/lisp" -L "$repo/packages/emacs-lib-core/src" -l nelisp-eln-emitter \
    --eval '(let ((root (getenv "NC4_WORK")))
              (setq user-emacs-directory (expand-file-name "build/user/" root)
                    native-comp-eln-load-path (list (expand-file-name "build/eln/" root)))
              (byte-compile-file (expand-file-name "raiser.el" root)))'

. "$repo/test/lib/nelisp-boot-args.sh"
nl_cold_image_setup "$binary"
# Freeze only loaded Lisp definitions.  No probe or registration artifact is
# open yet.  Each child restores a fresh heap with its own configuration.
env HOME="$work/build/home" NC4_SCENARIO=prepare NC4_IMAGE="$work/driver.cold" \
    NC4_PROFILE="$work/profile" \
    "$binary" ${NL_COLD_IMAGE_PATH:+--cold-load-from "$NL_COLD_IMAGE_PATH"} \
    -L "$repo/lisp" -L "$repo/packages/nl-ffi/src" -L "$repo/packages/emacs-lib-core/src" \
    --load "$repo/test/nelisp-eln-handler-stage4-driver.el" >"$work/prepare.out" 2>"$work/prepare.err"
if ! grep -Fxq 'NC4-PREPARED' "$work/prepare.out" || [ -s "$work/prepare.err" ] ||
   [ ! -s "$work/driver.cold" ]; then
  cat "$work/prepare.out" "$work/prepare.err" >&2
  exit 1
fi

# The producer profile depends on the live primitive census.  Use the
# standalone's profile so the GNU host is only assembling the probe.
env HOME="$work/build/home" NC4_WORK="$work" "$emacs_bin" -Q --batch \
    -L "$repo/lisp" -l nelisp-eln-emitter \
    --eval '(let* ((root (getenv "NC4_WORK"))
                   (profile (with-temp-buffer
                              (insert-file-contents (expand-file-name "profile" root))
                              (read (current-buffer)))))
              (setq user-emacs-directory (expand-file-name "build/user/" root)
                    native-comp-eln-load-path (list (expand-file-name "build/eln/" root)))
              (cl-letf (((symbol-function (quote nelisp-eln-emitter--nelisp-profile))
                         (lambda () profile)))
                (nelisp-eln-emitter-write-ir
                 [defun :name nc4-registered-leaf :params nil :body [imm :value 41]]
                 (expand-file-name "registration.eln" root) profile
                 ["Registration metadata under GC."])))'

run() {
  scenario=$1
  dir="$work/run-$scenario-$2"
  mkdir -p "$dir/home" "$dir/user" "$dir/eln"
  env HOME="$dir/home" NC4_USER_DIR="$dir/user" NC4_ELN_DIR="$dir/eln" \
      NC4_BYTECODE="$work/raiser.elc" NC4_SCENARIO="$scenario" \
      NC4_PROBE="$work/probe.eln" NC4_BODY_HASHES="$hashes" NC4_ELF_HASH="$elf_hash" \
      NC4_REGISTER="$work/registration.eln" NC4_RED="${3:-}" \
      "$binary" --cold-load-from "$work/driver.cold" \
      --eval '(nc4--main)' >"$dir/out" 2>"$dir/err"
}

for scenario in condition catch normal replace nested registration; do
  i=1
  while [ "$i" -le "$repeats" ]; do
    if ! run "$scenario" "$i" ||
       ! grep -Fxq "NC4-PASS $scenario" "$work/run-$scenario-$i/out" ||
       [ -s "$work/run-$scenario-$i/err" ]; then
      cat "$work/run-$scenario-$i/out" "$work/run-$scenario-$i/err" >&2
      echo "Stage 4 failed: $scenario run $i" >&2
      exit 1
    fi
    i=$((i + 1))
  done
  echo "Stage 4 $scenario: $repeats/$repeats"
done

for red in divert roots; do
  run condition "$red" "$red" || :
  if grep -Fxq 'NC4-PASS condition' "$work/run-condition-$red/out" ||
     ! grep -Fq 'NC4-EXPECTED-RED' "$work/run-condition-$red/out"; then
    cat "$work/run-condition-$red/out" "$work/run-condition-$red/err" >&2
    echo "Stage 4 red control failed: $red" >&2
    exit 1
  fi
  echo "Stage 4 red control: $red"
done
