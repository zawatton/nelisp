#!/usr/bin/env bash
# Run from the NeLisp root. Pass the GNU 31.1 source lisp directory and
# source checkouts of ddskk, evil, and its goto-chg dependency.
# Revisions used for the comparison:
#   https://github.com/skk-dev/ddskk.git e8bf68b27021c29781dbfa6a8ef7b770565bdb5b
#   https://github.com/emacs-evil/evil.git 76e094309f615594ced89afa7b32c2051715b402
#   https://github.com/emacs-evil/goto-chg.git 72f556524b88e9d30dc7fc5b0dc32078c166fda7
# TREE_BENCH_ROWS selects rows and TREE_BENCH_SAMPLES sets the sample count.
# Select evil-elc with TREE_BENCH_EVIL_ELC pointing to a GNU-compiled checkout.
# evil-eager-calls uses that same checkout to count the eager hook during require.
# Select evil-org with TREE_BENCH_EVIL_ORG_SOURCE pointing to its exact .el file.
# Evil and Org are loaded outside the evil-org workload timer.
# Evil Org revision: https://github.com/Somelauw/evil-org-mode.git ad6608f6ef77f761ae1b95991887e1711f5ff003
# display-time-eval measures 2000 evaluations of the stock time.el forms.
# widget-convert measures 1000 conversions with wid-edit already loaded.
# Set TREE_BENCH_PROFILE_DIR for NeLisp snapshots or TREE_BENCH_CALLGRIND_DIR
# for Callgrind output. Use uninstrumented samples for elapsed times.
set -euo pipefail
if [[ $# != 5 ]]; then
    echo "Usage: $0 gnu|nelisp GNU_LISP DDSKK EVIL GOTO_CHG" >&2
    exit 2
fi
mode=$1
gnu_lisp=$(realpath "$2")
ddskk=$(realpath "$3")
evil=$(realpath "$4")
goto_chg=$(realpath "$5")
here=$(cd "$(dirname "$0")" && pwd)
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT

# Copy sources into a fresh directory so neither .elc nor native artifacts
# can shadow the requested source files or Org's same-directory dependencies.
cp "$gnu_lisp/wid-edit.el" "$gnu_lisp/cus-edit.el" "$stage/"
cp "$gnu_lisp"/org/*.el "$stage/"
org_loaddefs=$("${EMACS31:-emacs-31.1}" -Q --batch --eval \
    '(let* ((directory (file-name-directory (locate-library "org")))
            (source (expand-file-name "org-loaddefs.el" directory)))
       (princ (if (file-readable-p source) source (concat source ".gz"))))')
if [[ $org_loaddefs == *.gz ]]; then
    gzip -dc "$org_loaddefs" > "$stage/org-loaddefs.el"
else
    cp "$org_loaddefs" "$stage/org-loaddefs.el"
fi
export TREE_BENCH_PATH="$stage"
# Use the same UTF-8 source on both hosts. This keeps ISO-2022 decoding
# outside evaluation timing and excludes all compiled DDSKK artifacts.
export TREE_BENCH_DDSKK_CHECKOUT="$ddskk"
export TREE_BENCH_DDSKK="$stage/ddskk"
"${EMACS31:-emacs-31.1}" -Q --batch -l "$here/stage-ddskk.el"
export TREE_BENCH_EVIL="$evil"
export TREE_BENCH_GOTO_CHG="$goto_chg"
export TREE_BENCH_MICRO="$here/micro.el"
export NELISP_HOME="$PWD"

case "$mode" in
    gnu) command=("${EMACS31:-emacs-31.1}" -Q --batch) ;;
    nelisp)
        ulimit -v 8388608
        command=("${NELISP_BIN:-target/nelisp}" --cold-load-from
                 "${NELISP_DUMP:-build/nemacs-runtime.dump}")
        ;;
    *) exit 2 ;;
esac

run() {
    local row=$1 sample=$2
    local TIMEFORMAT="process $row %3R s"
    local -a instrumentation=(timeout 120)
    local -x TREE_BENCH_ROW=$row
    local -x HOME="$stage/home-$row-$sample"
    mkdir -p "$HOME/.emacs.d" || return
    local -x XDG_CACHE_HOME="$HOME/.cache"
    local -x XDG_CONFIG_HOME="$HOME/.config"
    local -x XDG_DATA_HOME="$HOME/.local/share"
    if [[ $mode == nelisp ]]; then
        case "$row" in
            loop|call|setq|specbind|handler|macro-fresh|macro-eager)
                local -x NELISP_FX_DISABLE=1
                ;;
        esac
    fi
    if [[ $mode == nelisp && -n ${TREE_BENCH_PROFILE_DIR:-} ]]; then
        local -x NELISP_PROFILE="$TREE_BENCH_PROFILE_DIR/$row-$sample.snapshot"
    fi
    if [[ -n ${TREE_BENCH_CALLGRIND_DIR:-} ]]; then
        instrumentation=(timeout 1200 "${VALGRIND:-valgrind}" --tool=callgrind
                         --dump-instr=yes --collect-jumps=yes
                         "--callgrind-out-file=$TREE_BENCH_CALLGRIND_DIR/$row-$sample.cg")
    fi
    time "${instrumentation[@]}" "${command[@]}" --eval \
        "(progn ${reinit} (load \"$here/measure.el\" nil t t))"
}

reinit=
if [[ $mode == nelisp ]]; then
    reinit='(nemacs-runtime-dump-reinit)'
fi

for directory in "${TREE_BENCH_PROFILE_DIR:-}" "${TREE_BENCH_CALLGRIND_DIR:-}"; do
    if [[ -n $directory ]]; then
        mkdir -p "$directory"
    fi
done

status=0
for sample in $(seq "${TREE_BENCH_SAMPLES:-5}"); do
    for row in ${TREE_BENCH_ROWS:-ddskk skk-cus wid-edit cus-edit org-source evil org loop call setq handler macro-fresh macro-eager bytecode native}; do
        if run "$row" "$sample"; then
            continue
        fi
        echo "Benchmark failed: $mode $row sample $sample" >&2
        status=1
    done
done
exit "$status"
