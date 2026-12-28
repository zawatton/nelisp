#!/usr/bin/env bash
# A read error must signal as GNU Emacs signals it, and EINTR must be retried.
# Usage: nelisp-read-error-smoke.sh OPS PROGRAM...  where OPS is a list like
# "ifc literally load" and PROGRAM... loads the file given as its last argument.
# GNU:   ... emacs --batch -Q -l
# bare:  ... target/nelisp --load
# Linux x86_64 only; needs a C compiler.
set -u
ulimit -v 8388608
here=$(cd "$(dirname "$0")" && pwd)
ops=$1; shift
program=("$@")
work=$(mktemp -d "${TMPDIR:-/tmp}/read-error.XXXXXX") || exit 1
trap 'rm -rf "$work"' EXIT
work=$(cd "$work" && pwd -P)
${CC:-cc} -O1 -Wall -o "$work/read-fault" "$here/support/read-fault.c" || exit 1
file=$work/data.el
{ printf ';; '; head -c 1048576 /dev/zero | tr '\0' x; printf '\n'; } > "$file"
size=$(stat -c %s "$file")
failed=0
check() { # label expected actual
    if [[ $3 != "$2" ]]; then
        echo "[read-error] FAIL $1: ${3:0:200} (expected ${2:0:200})"; failed=1
    fi
}
run() { # op file, then an optional wrapper
    local op=$1 f=$2; shift 2
    NELISP_READ_OP=$op NELISP_READ_FILE=$f NELISP_READ_COPY=$work/copy \
        timeout 120 "$@" "$here/nelisp-read-error-smoke.el" 2>/dev/null |
        grep -a "^\"\\?$op " | head -1 | sed "s|$work|W|g"
    return "${PIPESTATUS[0]}"
}
for op in $ops; do
    # Real errors: a directory, and /proc/self/mem, unmapped at offset 0.
    for f in /proc/self/mem "$work"; do
        [[ $f == "$work" && ( $op == load || $op == copy ) ]] && continue
        why="Input/output error"; [[ $f == "$work" ]] && why="Is a directory"
        shown=${f/#$work/W}
        want="$op (file-error \"Read error\" \"$why\" \"$shown\") \"abc\" 2 nil"
        check "$op $shown" "$want" "$(run $op "$f" "${program[@]}")"
    done
    # The second read of a regular file fails, so a part has been read
    # already; a reader which takes the file in one call gets that call failed
    # (read-fault exits 99 when it had nothing to fail).
    want="$op (file-error \"Read error\" \"Input/output error\" \"W/data.el\") \"abc\" 2 nil"
    out=$(run $op "$file" "$work/read-fault" "$file" 2 5 "${program[@]}")
    (( $? == 99 )) && out=$(run $op "$file" "$work/read-fault" "$file" 1 5 "${program[@]}")
    check "$op partway" "$want" "$out"
    # EINTR is retried: same result as without it.
    plain=$(run $op "$file" "${program[@]}")
    [[ $plain == "$op (ok "* ]] || { echo "[read-error] FAIL $op plain: $plain"; failed=1; }
    for nth in 1 2; do
        check "$op EINTR $nth" "$plain" "$(run $op "$file" "$work/read-fault" "$file" $nth 4 "${program[@]}")"
    done
done
[[ $failed == 0 ]] && echo "[read-error] PASS: $ops"
exit $failed
