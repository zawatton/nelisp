#!/bin/sh
# Fetch the upstream benchmark input and compile it with GNU Emacs 31.1.
set -eu

revision=7a6398ea3538a898eba0276f0f89b2f878325a89
directory=${1:-build/flycheck-load}
emacs=${EMACS:-emacs-31.1}

"$emacs" -Q --batch --eval '(unless (equal emacs-version "31.1")
                              (error "Flycheck fixture requires GNU Emacs 31.1"))'
mkdir -p "$directory"
temporary=$(mktemp -d "$directory/.flycheck.XXXXXX")
trap 'rm -rf "$temporary"' EXIT
curl -fsSL "https://raw.githubusercontent.com/flycheck/flycheck/$revision/flycheck.el" \
    -o "$temporary/flycheck.el"
"$emacs" -Q --batch -f batch-byte-compile "$temporary/flycheck.el"
mv "$temporary/flycheck.el" "$temporary/flycheck.elc" "$directory/"
