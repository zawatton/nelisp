#!/usr/bin/env bash
# net-wine-dll-errors.sh WIN64-DIR DLL-DIR
#
# Under wine, check that a missing or damaged GnuTLS DLL gives one error
# which names the file.  DLL-DIR holds the pinned DLLs (fetch-gnutls-dlls.sh);
# it is copied, never changed.  WINEPREFIX as for net-wine-rows.sh.
set -u
ulimit -v 8388608
[ $# -eq 2 ] || { sed -n '2,6p' "$0" >&2; exit 2; }
root=$(cd "$(dirname "$0")/.." && pwd) || exit 2
bin=$(cd "$1" && pwd) || exit 2
dlls=$(cd "$2" && pwd) || exit 2
wine=$(command -v wine64 || command -v wine) || { echo "SKIP: no wine" >&2; exit 77; }
work=$(mktemp -d) || exit 2
trap 'rm -rf "$work"' EXIT
prefix=${WINEPREFIX:-$work/prefix}
cat > "$work/check.el" <<LISP
(load "Z:$root/packages/nelisp-process-adapter/src/nelisp-process-adapter.el" nil t)
(load "Z:$root/packages/emacs-lib-core/src/emacs-tls-ffi.el" nil t)
(require 'gnutls)
(dotimes (_ 2)
  (princ (format "%S %S\n" (emacs-tls-ffi-available-p)
                 (condition-case e (emacs-tls-ffi-address "gnutls_init")
                   (error (error-message-string e))))))
(kill-emacs 0)
LISP
failed=0
for case in missing:libgmp-10.dll damaged:libnettle-9.dll \
            missing:libgnutls-30.dll damaged:libgnutls-30.dll; do
  kind=${case%:*} file=${case#*:}
  rm -rf "$work/dlls"; mkdir "$work/dlls"; cp "$dlls"/*.dll "$work/dlls/"
  if [ "$kind" = missing ]; then
    rm "$work/dlls/$file"; why="not found"
  else
    printf 'not a DLL' > "$work/dlls/$file"; why="could not be loaded"
  fi
  env -i HOME="$work" PATH="$PATH" WINEPREFIX="$prefix" WINEDEBUG=-all \
      NELISP_GNUTLS_DIR="Z:$work/dlls" timeout 120 "$wine" "$bin/nelisp.exe" \
      --cold-load-from "$bin/nemacs-win32.dump" --load "Z:$work/check.el" \
      < /dev/null 2>&1 | tr -d '\r' > "$work/out"
  line="nil \"GnuTLS not available: Z:$work/dlls/$file $why\""
  if [ "$(grep -cxF "$line" "$work/out")" = 2 ] &&
     [ "$(grep -c '^GnuTLS not available: ' "$work/out")" = 1 ]; then
    echo "PASS $kind $file"
  else
    failed=1
    echo "FAIL $kind $file: $(grep -a 'GnuTLS\|^nil\|^t\|uncaught' "$work/out" | head -3 | cut -c1-200)"
  fi
done
exit $failed
