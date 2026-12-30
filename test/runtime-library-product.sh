#!/usr/bin/env bash
# Complete runtime acceptance.  Reuse a capture and matching stamped image.
set -euo pipefail
ulimit -v 8388608
root=$(cd "$(dirname "$0")/.." && pwd)
: "${NELISP_RUNTIME_CAPTURE:?path to captured (units . imports)}"
: "${NELISP_RUNTIME_EXECUTABLE:?path to matching stamped executable}"
: "${NELISP_RUNTIME_IMAGE:?path to matching cold image}"
: "${NELISP_RUNTIME_PRODUCT_OUTPUT:?path to product output directory}"
output=$NELISP_RUNTIME_PRODUCT_OUTPUT
mkdir -p "$output"
for product in product_a product_b; do
    NELISP_RUNTIME_PRODUCT=$product timeout 240 "${EMACS:-emacs}" -Q --batch \
        -L "$root/lisp" -L "$root/scripts" -L "$root/src" \
        -l "$root/test/runtime-library-product-build.el" \
        > "$output/$product-build.log" 2>&1
    grep -q RUNTIME-PRODUCT-BUILD-PASS "$output/$product-build.log"
done
cc=${CC:-gcc}
"$cc" -O2 -Wall -Wextra -Werror -I"$output" "$root/test/runtime-library-product.c" \
    -L"$output" -lproduct_a -lproduct_b -Wl,-rpath,'$ORIGIN' -pthread -o "$output/product-shared-test"
timeout 90 "$output/product-shared-test"
timeout 90 "$output/product-shared-test" --mapping "$NELISP_RUNTIME_IMAGE"
"$cc" -O2 -Wall -Wextra -Werror -I"$output" "$root/test/runtime-library-resources.c" \
    -L"$output" -lproduct_a -lproduct_b -Wl,-rpath,'$ORIGIN' -o "$output/resources-test"
timeout 200 "$output/resources-test"
# The .pc files carry the exact import SONAMEs and private link dependencies.
read -r -a dependencies <<< "$(PKG_CONFIG_PATH="$output" pkg-config --static --libs-only-l product_a | sed -e 's/^-lproduct_a //')"
"$cc" -O2 -Wall -Wextra -Werror -no-pie -I"$output" "$root/test/runtime-library-product.c" \
    "$output/libproduct_a.a" "$output/libproduct_b.a" "${dependencies[@]}" -pthread -o "$output/product-static-test"
timeout 90 "$output/product-static-test"
timeout 90 "$output/product-static-test" --mapping "$NELISP_RUNTIME_IMAGE"
"$cc" -O2 -Wall -Wextra -Werror -fPIE -pie -I"$output" "$root/test/runtime-library-product.c" \
    "$output/libproduct_a.a" "$output/libproduct_b.a" "${dependencies[@]}" -pthread -o "$output/product-static-pie-test"
timeout 90 "$output/product-static-pie-test"
timeout 90 "$output/product-static-pie-test" --mapping "$NELISP_RUNTIME_IMAGE"

timeout 60 "${EMACS:-emacs}" -Q --batch -L "$root/lisp" -L "$root/scripts" -L "$root/src" \
    -l "$root/test/runtime-library-corrupt-image.el"
LD_LIBRARY_PATH="$output/corrupt:$output" timeout 90 "$output/product-shared-test" --bad-image \
    > "$output/bad-image.log" 2> "$output/bad-image.stderr"
grep -q RUNTIME-BAD-IMAGE-PASS "$output/bad-image.log"
test ! -s "$output/bad-image.stderr"
