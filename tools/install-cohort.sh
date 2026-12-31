#!/bin/sh
# Install a self-contained runtime cohort from a built tree.
#
#   tools/install-cohort.sh BUILD_TREE COHORT_DIR
#
# COHORT_DIR/tree holds the program in target/, the saved runtime image in
# build/ and the Lisp and data files both need.  The program adopts the image
# beside its target/ directory and finds the files there, so COHORT_DIR may be
# moved and BUILD_TREE removed.  COHORT_DIR/nelisp links to the program.
set -eu
[ $# -eq 2 ] || { echo "usage: $0 BUILD_TREE COHORT_DIR" >&2; exit 2; }
build=$(cd "$1" && pwd -P)
dest=$2
if [ -e "$dest" ] && [ -n "$(ls -A "$dest")" ]; then
    echo "install-cohort: $dest is not empty" >&2
    exit 1
fi
program="target/nelisp target/nelisp.cold target/nelisp.cold.digest
    target/nelisp.artifact.cold target/nelisp.native-startup.el
    target/nelisp.version.json build/nemacs-runtime.dump
    build/nemacs-bootstrap.el"
for f in $program; do
    [ -f "$build/$f" ] || { echo "install-cohort: missing $build/$f" >&2; exit 1; }
done
mkdir -p "$dest/tree"
dest=$(cd "$dest" && pwd -P)

# $program is a list of names without blanks.
(cd "$build" && tar -cf - --exclude='packages/*/test' $program \
    lisp packages scripts src standalone-compat \
    vendor/emacs-lisp vendor/emacs-etc vendor/staged-emacs-lisp \
    build/nemacs-bootstrap.el.bytecode) | (cd "$dest/tree" && tar -xf -)
ln -s tree/target/nelisp "$dest/nelisp"

echo "installed $dest, total size $(du -sh "$dest" | cut -f1)"
