#!/usr/bin/env bash
# Compare a packaged-style plain start with the in-tree editor image.
# Usage: plain-par-rows.sh BIN OUT [ROWS-FILE] [ACCEPTED-FILE]
# ROWS-FILE contains par-NAME (one per line); default: every row with a golden.
# ACCEPTED-FILE contains row<TAB>reason. An accepted row still appears in table.
set -euo pipefail
ulimit -v 8388608
binary=$(realpath "${1:?binary}")
mkdir -p "${2:?output directory}"
out=$(realpath "$2")
rows=${3:-}
accepted=${4:-}
if [[ -n $rows ]]; then rows=$(realpath "$rows"); fi
if [[ -n $accepted ]]; then accepted=$(realpath "$accepted"); fi
cd "$(dirname "$0")/.."
tree=$PWD
binary_tree=$(realpath "$(dirname "$binary")/..")
case "$out/" in "$tree/"*|"$binary_tree/"*)
    echo "Output must be outside the source and binary trees" >&2
    exit 2
esac
if [[ ! -r $binary_tree/build/nemacs-runtime.dump ]]; then
    echo "Missing editor runtime dump next to the in-tree binary" >&2
    exit 2
fi
plain_dir=$(mktemp -d "$out/plain.XXXXXX")
plain=$plain_dir/$(basename "$binary")
cp "$binary" "$plain"
for suffix in cold native-startup.el buffer-local-bytecode.tsv variable-alias-bytecode.tsv; do
    if [[ -f $binary.$suffix ]]; then cp "$binary.$suffix" "$plain.$suffix"; fi
done
if [[ -z $rows ]]; then
    for golden in test/par-*.gnu; do
        if [[ -f ${golden%.gnu}.el ]]; then basename "$golden" .gnu; fi
    done > "$out/rows"
    rows=$out/rows
fi
export binary plain out tree accepted
run_row() {
    local row=$1 kind program status reason
    [[ $row =~ ^par-[A-Za-z0-9_.-]+$ && -f test/$row.gnu && -f test/$row.el ]] ||
        { printf 'INVALID %s\n' "$row"; return; }
    for kind in plain image; do
        program=$binary
        [[ $kind == plain ]] && program=$plain
        mkdir -p "$out/home/$row/$kind"
        status=0
        env -u NELISP_HOME -u NELISP_NO_RUNTIME_DUMP -u NEMACS_RUNTIME_DUMP \
            HOME="$out/home/$row/$kind" LC_ALL=C.UTF-8 \
            timeout "${PAR_TIMEOUT:-120}" "$program" --load "test/$row.el" --eval nil \
            </dev/null > "$out/$row.$kind" 2> "$out/$row.$kind.err" || status=$?
        printf '%s\n' "$status" > "$out/$row.$kind.status"
    done
    if [[ $(cat "$out/$row.plain.status") == 0 ]] && cmp -s "test/$row.gnu" "$out/$row.plain"; then
        if [[ $(cat "$out/$row.image.status") == 0 ]] && cmp -s "test/$row.gnu" "$out/$row.image"; then
            printf 'BOTH-PASS %s\n' "$row"
        else
            printf 'IMAGE-ONLY %s\n' "$row"
        fi
    elif [[ $(cat "$out/$row.image.status") == 0 ]] && cmp -s "test/$row.gnu" "$out/$row.image"; then
        reason=
        if [[ -n $accepted ]]; then
            reason=$(awk -F '\t' -v row="$row" '$1==row && NF>=2 {print substr($0,index($0,"\t")+1); exit}' "$accepted")
        fi
        if [[ -n $reason ]]; then printf 'ACCEPTED %s %s\n' "$row" "$reason"
        else printf 'PLAIN-ONLY %s\n' "$row"; fi
    else
        printf 'BOTH-DIFFER %s\n' "$row"
    fi
}
export -f run_row
xargs -r -P "${PAR_JOBS:-4}" -I{} bash -c 'run_row "$1"' _ {} < "$rows" | sort > "$out/table"
awk '/^PLAIN-ONLY |^ACCEPTED /' "$out/table"
awk '{n[$1]++} END {for (k in n) print k,n[k]}' "$out/table" | sort
if grep -Eq '^(PLAIN-ONLY|INVALID) ' "$out/table"; then exit 1; fi
