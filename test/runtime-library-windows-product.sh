#!/usr/bin/env bash
# Win64 complete runtime acceptance under Wine.  Reuses a capture, its stock
# reader and cold image (test/runtime-library-windows-{capture,bake}.el).
# WINEPREFIX must be a private prefix in which winsqlite3.dll resolves.
set -euo pipefail
ulimit -v 8388608
root=$(cd "$(dirname "$0")/.." && pwd)
: "${NELISP_RUNTIME_CAPTURE:?path to the captured (units . imports)}"
: "${NELISP_RUNTIME_EXECUTABLE:?path to the matching stamped reader}"
: "${NELISP_RUNTIME_IMAGE:?path to the matching cold image}"
: "${NELISP_RUNTIME_PRODUCT_OUTPUT:?path to the product output directory}"
: "${WINEPREFIX:?private Wine prefix}"
export XDG_RUNTIME_DIR=${XDG_RUNTIME_DIR:-/run/user/$(id -u)} WINEDEBUG=${WINEDEBUG:--all}
export NELISP_STANDALONE_TARGET=windows-x86_64
output=$NELISP_RUNTIME_PRODUCT_OUTPUT
mkdir -p "$output"
for product in product_a product_b; do
    NELISP_RUNTIME_PRODUCT=$product timeout 1800 "${EMACS:-emacs}" -Q --batch \
        -L "$root/lisp" -L "$root/scripts" -L "$root/src" \
        -l "$root/test/runtime-library-windows-product-build.el" \
        > "$output/$product-build.log" 2>&1
    grep -q RUNTIME-PRODUCT-BUILD-PASS "$output/$product-build.log"
done
cc=${CC:-$HOME/.local/bin/x86_64-w64-mingw32-gcc}
"$cc" -O2 -Wall -Wextra -Werror -Wno-array-bounds -I"$output" "$root/test/runtime-library-windows-product.c" \
    -L"$output" -lproduct_a -lproduct_b -o "$output/product-test.exe"
timeout 300 wine "$output/product-test.exe"
timeout 600 wine "$output/product-test.exe" --resources
timeout 300 wine "$output/product-test.exe" --objects
# Memory runs out: the address space of this process is 3 GiB.
(ulimit -v 3145728; timeout 600 wine "$output/product-test.exe" --memory)

# A damaged image digest is rejected without ending the host.
mkdir -p "$output/corrupt"
cp "$output"/product-test.exe "$output"/product_b-1.dll "$output/corrupt/"
python3 -I - "$output/product_a-1.dll" "$output/corrupt/product_a-1.dll" <<'PY'
import struct, sys
data = bytearray(open(sys.argv[1], 'rb').read())
mark = struct.pack('<QQ', 1195655758, 4)
hits = []
at = data.find(mark)
while at >= 0:
    hits.append(at)
    at = data.find(mark, at + 1)
assert len(hits) == 1, hits
data[hits[0] + 16] ^= 1
open(sys.argv[2], 'wb').write(data)
PY
timeout 300 wine "$output/corrupt/product-test.exe" --bad-image
