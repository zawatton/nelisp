#!/bin/sh
# Fetch and compile the public fixture with GNU Emacs 31.1.
# EAT_LOAD_ARCHIVE may name a local 0.9.4 release archive.
set -eu
root=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
destination=${1:-"$root/build/eat-load"}
emacs=${EMACS:-emacs-31.1}
mkdir -p "$destination"
destination=$(CDPATH= cd -- "$destination" && pwd)

case ${EAT_LOAD_FIXTURE:-eat} in
  eat)
    scratch=$(mktemp -d "$destination/.fetch.XXXXXXXX")
    trap 'rm -rf "$scratch"' EXIT
    archive=${EAT_LOAD_ARCHIVE:-"$scratch/eat.tar"}
    if [ -z "${EAT_LOAD_ARCHIVE:-}" ]; then
        curl -fsSL https://elpa.nongnu.org/nongnu/eat-0.9.4.tar -o "$archive"
    fi
    package="$scratch/eat-0.9.4"
    mkdir "$package"
    tar -xf "$archive" --strip-components=1 -C "$package"
    if ! grep -qx ';; Version: 0.9.4' "$package/eat.el"; then
        printf '%s\n' 'Expected eat.el version 0.9.4' >&2
        exit 1
    fi
    "$emacs" -Q --batch -L "$package" -f batch-byte-compile "$package/eat.el"
    mkdir -p "$destination/eat-0.9.4"
    cp "$package/eat.elc" "$destination/eat-0.9.4/"
    printf '%s\n' "$destination/eat-0.9.4"
    ;;
  synthetic)
    cp "$root/bench/eat-load-synthetic.el" "$destination/"
    "$emacs" -Q --batch -f batch-byte-compile "$destination/eat-load-synthetic.el"
    printf '%s\n' "$destination"
    ;;
  *)
    printf '%s\n' 'EAT_LOAD_FIXTURE must be eat or synthetic' >&2
    exit 2
    ;;
esac
