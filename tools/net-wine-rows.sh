#!/usr/bin/env bash
# net-wine-rows.sh WIN64-DIR NAME...
#
# Run test/NAME.el under wine on the Windows distribution in WIN64-DIR (the
# NeLisp/bin of tools/win64/build-win64-zip.sh: nelisp.exe and the editor
# image nemacs-win32.dump) and compare it, row by row, with test/NAME.gnu,
# or with a run of GNU Emacs when there is none.  Prints the rows which differ
# (see docs/design/194a-network-windows-survey.org for the expected ones).
# The network and TLS modules are loaded from this source tree over the image.
#
#   WINEPREFIX               [a new directory, removed at the end]
#   NELISP_ROW_SETUP         a form evaluated before each test
#   NELISP_ROW_KEEP          a directory which receives the outputs
#   NELISP_TEST_SQLITE_DLL   stand-in for the winsqlite3.dll wine lacks
set -u
ulimit -v 8388608
[ $# -ge 2 ] || { sed -n '2,13p' "$0" >&2; exit 2; }
root=$(cd "$(dirname "$0")/.." && pwd) || exit 2
bin=$(cd "$1" && pwd) || exit 2; shift
wine=$(command -v wine64 || command -v wine) || { echo "SKIP: no wine" >&2; exit 77; }
work=$(mktemp -d) || exit 2
trap '[ -n "${NELISP_ROW_KEEP:-}" ] && cp "$work"/*.out "$work"/*.err "$work"/*.gnu "$NELISP_ROW_KEEP"/ 2>/dev/null; rm -rf "$work"' EXIT
prefix=${WINEPREFIX:-$work/prefix}
# wine gets a small environment: wine64 9.0 aborts on a very large one.
run() { env -i HOME="$work" PATH="$PATH" NELISP_ROOT=. WINEPREFIX="$prefix" \
          WINEDEBUG=-all NELISP_GNUTLS_DIR="${NELISP_GNUTLS_DIR:-}" \
          timeout "${NELISP_ROW_TIMEOUT:-300}" "$wine" "$@"; }
if [ -n "${NELISP_TEST_SQLITE_DLL:-}" ]; then
  run wineboot -i || exit 2
  cp "$NELISP_TEST_SQLITE_DLL" "$prefix/drive_c/windows/system32/winsqlite3.dll" || exit 2
fi
cd "$root" || exit 2
# The tests' servers are python3 programs of the host.
mingw=$(command -v x86_64-w64-mingw32-gcc) &&
  "$mingw" -municode -O1 -o "$work/python3.exe" tools/net-wine-python.c || exit 2
# Definitions of the tree which live in the image: an older image lacks them.
printf ';; -*- lexical-binding: t; -*-\n(defvar emacs-cc-decompress-1--zlib nil)\n' > "$work/tree.el"
for d in packages/emacs-lib-core/src/emacs-command-loop.el:emacs-command-loop--now \
         packages/emacs-lib-core/src/emacs-cc-pipe-process-1.el:emacs-cc-pipe-process-1--core-call \
         scripts/nelisp-stdlib-prelude.el:nelisp--hash-without-helper \
         scripts/nelisp-stdlib-prelude.el:secure-hash \
         packages/emacs-lib-core/src/emacs-cc-decompress-1.el:zlib-decompress-region \
         packages/emacs-lib-core/src/emacs-cc-decompress-1.el:emacs-cc-decompress-1--inflate-gzip \
         packages/emacs-lib-core/src/emacs-cc-decompress-1.el:emacs-cc-decompress-1--zlib-functions \
         packages/emacs-lib-core/src/emacs-cc-decompress-1.el:emacs-cc-decompress-1--inflate-dll \
         packages/emacs-lib-core/src/emacs-cc-census-buffer-w205.el:zlib-available-p; do
  "${EMACS:-emacs}" -Q --batch --eval "(with-temp-buffer
      (insert-file-contents \"${d%:*}\") (re-search-forward \"^ *(defun ${d##*:} \")
      (beginning-of-line) (prin1 (read (current-buffer))) (terpri))" >> "$work/tree.el" || exit 2
done
# As a fresh image does at startup (nemacs-runtime-dump-reinit).
printf '(when (boundp (quote url-mime-encoding-string)) (setq url-mime-encoding-string (and (zlib-available-p) "gzip")))\n' >> "$work/tree.el"
printf "(setq default-process-coding-system (cons 'utf-8-unix 'utf-8-unix))\n" >> "$work/tree.el"
failed=0
for name; do
  { printf '(dolist (d (directory-files "Z:%s/packages" t))\n' "$root"
    printf '  (let ((src (expand-file-name "src" d)))\n'
    printf '    (when (file-directory-p src) (add-to-list (quote load-path) src))))\n'
    # The modules to load over the image; loading the adapter a second time breaks
    # the cancel rows, so set NELISP_ROW_LOAD for those (or use a fresh image).
    for f in ${NELISP_ROW_LOAD-nelisp-process-adapter/src/nelisp-process-adapter emacs-lib-core/src/emacs-tls-ffi}; do
      printf '(load "Z:%s/packages/%s.el" nil t)\n' "$root" "$f"
    done
    printf '(load "Z:%s/tree.el" nil t)\n' "$work"
    printf '(push "Z:%s" exec-path)\n' "$work"
    printf '%s\n' "${NELISP_ROW_SETUP:-}"
    printf '(load "Z:%s/test/%s.el" nil t)\n' "$root" "$name"
    printf '(kill-emacs 0)\n'
  } > "$work/$name.el"
  run "$bin/nelisp.exe" --cold-load-from "$bin/nemacs-win32.dump" \
      --load "Z:$work/$name.el" < /dev/null 2> "$work/$name.err" | sed 's/\r$//' > "$work/$name.out"
  expected=test/$name.gnu
  if [ ! -f "$expected" ]; then
    expected=$work/$name.gnu
    timeout 300 "${EMACS:-emacs}" -Q --batch -l "test/$name.el" > "$expected" 2>/dev/null
  fi
  if cmp -s "$work/$name.out" "$expected"; then
    echo "PASS $name"
  else
    failed=1
    echo "DIFF $name: $(diff "$work/$name.out" "$expected" | grep '^>' | awk '{print $2}' | tr '\n' ' ' | cut -c1-200)"
    grep -a -m3 "file-missing\|uncaught" "$work/$name.err" | cut -c1-600
  fi
done
exit $failed
