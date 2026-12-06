#!/bin/sh
# Stage a standalone batch runtime and bake it against its installed Lisp.
set -eu

prefix=${1:?set NEMACS_STAGE_DIR to a new directory outside any Git working tree}
binary=${2:?pass the standalone reader binary}
shift 2

# Resolve the parent so a symlink cannot hide a checkout in the ancestry.
parent=$(cd -P -- "$(dirname -- "$prefix")" && pwd)
prefix=$parent/$(basename -- "$prefix")
ancestor=$parent
while :; do
    if [ -e "$ancestor/.git" ] || [ -L "$ancestor/.git" ]; then
        echo "Runtime staging directory is under a Git working tree: $ancestor" >&2
        exit 1
    fi
    [ "$ancestor" != / ] || break
    ancestor=$(dirname -- "$ancestor")
done

test -x "$binary"
mkdir -- "$prefix"
mkdir -p "$prefix/target" "$prefix/bin/emacs-lib"
cp -p -- bin/nemacs "$prefix/bin/"
cp -p -- bin/emacs-lib/nemacs "$prefix/bin/emacs-lib/"
cp -p -- "$binary" "$prefix/target/nelisp"
if [ -f "$binary.cold" ]; then
    cp -p -- "$binary.cold" "$prefix/target/nelisp.cold"
fi
cp -a -- apps lisp mk packages scripts src standalone-compat test tools vendor "$prefix"

# Bootstrap paths still use vendor/emacs-lisp. Keep that alias inside the
# installation so hardcoded preloads and lazy lookup share one Lisp tree.
mkdir -p "$prefix/share/emacs/31.1"
mv -- "$prefix/vendor/emacs-lisp" "$prefix/share/emacs/31.1/lisp"
ln -s ../share/emacs/31.1/lisp "$prefix/vendor/emacs-lisp"

# These lazy libraries are not members of the bootstrap bytecode bundle.
# Compile the staged copies with the same GNU host used to build that bundle.
net=$prefix/vendor/emacs-lisp/net
"$@" -Q -L "$net" -f batch-byte-compile "$net/trampver.el" "$net/tramp.el"
