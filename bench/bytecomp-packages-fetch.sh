#!/bin/sh
# Fetch the release-tagged source fixtures without compiling them.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
destination=${1:-"$root/build/bytecomp-packages"}
mkdir -p "$destination"

fetch () {
    repo=$1 tag=$2
    name=${repo##*/}
    output="$destination/$name-$tag"
    if [ ! -d "$output" ]; then
        scratch=$(mktemp -d "$destination/.fetch.XXXXXXXX")
        trap 'rm -rf "$scratch"' EXIT
        curl -fsSL "https://codeload.github.com/$repo/tar.gz/refs/tags/$tag" -o "$scratch/source.tar.gz"
        mkdir "$scratch/source"
        tar -xzf "$scratch/source.tar.gz" --strip-components=1 -C "$scratch/source"
        mv "$scratch/source" "$output"
        rm -rf "$scratch"
        trap - EXIT
    fi
    printf '%s\n' "$output"
}

fetch seagle0128/doom-modeline v4.3.0
fetch rainstormstudio/nerd-icons.el 0.1.0
fetch zbelial/shrink-path.el v0.3.1
# Dependencies of shrink-path and doom-modeline.  Timeout is in GNU 31.1
# and the NeLisp vendor tree.
fetch magnars/dash.el 2.20.0
fetch magnars/s.el 1.13.1
fetch rejeep/f.el v0.21.0
fetch emacs-compat/compat 31.1.0.0
fetch emacsorphanage/anzu 0.67
fetch tarsius/minions v1.2.2
