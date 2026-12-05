#!/bin/sh
# Fetch verbatim packages and compile all three with the same GNU Emacs.
set -eu
cd "$(dirname "$0")/.."
emacs=${EMACS:-emacs-31.1}
fixture=$PWD/build/emojify-fixture

mkdir -p "$fixture"
scratch=$(mktemp -d "$fixture/fetch.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
trap 'exit 1' HUP INT TERM

fetch() {
    name=$1 upstream=$2 revision=$3
    mkdir "$scratch/$name"
    curl -fsSL "https://codeload.github.com/$upstream/tar.gz/$revision" \
        -o "$scratch/$name.tar.gz"
    tar -xzf "$scratch/$name.tar.gz" -C "$scratch/$name" --strip-components=1
}

fetch dash magnars/dash.el fcb5d831fc08a43f984242c7509870f30983c27c
fetch ht Wilfred/ht.el 2eddb85a66508ad607e94fd8384b18feb07a2449
# Upstream calls this 1.2.1 in emojify.el, without a corresponding Git tag.
fetch emojify iqbalansari/emacs-emojify 1b726412f19896abf5e4857d4c32220e33400b55

"$emacs" -Q --batch -L "$scratch/dash" -L "$scratch/ht" -L "$scratch/emojify" \
    -f batch-byte-compile "$scratch/dash/dash.el" "$scratch/ht/ht.el" \
    "$scratch/emojify/emojify.el"
for package in dash ht emojify; do
    rm -rf "$fixture/$package"
    mv "$scratch/$package" "$fixture/$package"
done
