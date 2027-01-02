#!/bin/sh
# nelisp-ai.sh --- one entry point for working in this repository.
#
# The root Makefile has 76 targets and no `help'.  This script is not a
# replacement for it; it is the short list of things worth running on
# every change, wired to emit machine-checkable gate reports instead of
# bare exit codes.  See AI.md for the workflow and tools/ai/README.md for
# the report contract.

set -eu

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$root"

EMACS=${EMACS:-emacs}
GATE_DIR=${NELISP_GATE_DIR:-target/gates}
export NELISP_GATE_DIR="$GATE_DIR"

# Mirrors the load path the root Makefile builds for `test', plus
# `-L scripts'.  The Makefile's own `test:'/`TEST_LOADS' omit `scripts'
# too, which already leaves any `test/nelisp*-test.el' that
# `(require 'nelisp-standalone-build)' (or any other scripts/ module)
# unable to load under EITHER runner -- confirmed 2026-09-12 against
# test/nelisp-native-runtime-dispatch-test.el, part of the plain TESTS
# glob, not a scripts-dependent file this change added.  Adding a search
# directory only ever adds resolution, so this is safe for every other
# gate that goes through `load_path_args'.
load_path_args() {
    printf -- '-L lisp -L src -L test -L bench -L scripts'
    for d in packages/*/src packages/*/test; do
        [ -d "$d" ] && printf -- ' -L %s' "$d"
    done
}

test_files() {
    # Same shape as the Makefile's TESTS: `*-test.el' only, soak excluded.
    # The `-test.el' suffix is load-bearing — a plain `test/*.el' glob in a
    # sibling repository swept in driver scripts, the batch run died before
    # defining any test, and the suite reported an exit code instead of
    # "0 tests".
    #
    # NELISP_GATE_MUTATION_TEST_FILES, when set, replaces the glob below
    # with an explicit list.  It exists only for
    # `tools/nelisp-gate-mutation.sh': proving the `ert-full' gate goes red
    # on a corrupted widely-used helper has to run tests through this same
    # function and `run_ert_gate', but the full suite costs about 75s per
    # injection — too slow to carry inside `nelisp-ai.sh check''s fast
    # lane.  Scoping to the one file that calls the corrupted helper
    # exercises the identical mechanism at a fraction of the cost; see
    # `tools/gate-mutations.txt' and the `ert-full' note in
    # `tools/ai/gates.expected'.  Every ordinary invocation of
    # `nelisp-ai.sh test' / `check' / `verify' leaves this unset and gets
    # the real, unscoped glob below.
    if [ -n "${NELISP_GATE_MUTATION_TEST_FILES:-}" ]; then
        printf '%s\n' "$NELISP_GATE_MUTATION_TEST_FILES"
        return 0
    fi
    ls test/nelisp*-test.el packages/*/test/nelisp*-test.el \
       packages/*/test/nl-*-test.el 2>/dev/null \
        | grep -v 'nelisp-worker-soak-test\.el$' || true
}

nelisp_binary() {
    if [ -n "${NELISP_BIN:-}" ]; then printf '%s' "$NELISP_BIN"; return 0; fi
    case "$(uname -s)" in
        MINGW*|MSYS*|CYGWIN*) candidate=target/nelisp.exe ;;
        *) candidate=target/nelisp ;;
    esac
    if [ -x "$candidate" ]; then printf '%s' "$candidate"; return 0; fi
    return 1
}

binary_identity() {
    # Which binary produced a number matters as much as the number.  This
    # repository keeps a dozen experimental builds in target/ at once.
    bin=$1
    if command -v sha256sum >/dev/null 2>&1; then
        sha=$(sha256sum "$bin" | cut -c1-16)
    else
        sha="nosha"
    fi
    size=$(wc -c < "$bin" | tr -d ' ')
    printf '%s sha=%s size=%s' "$bin" "$sha" "$size"
}

cmd_help() {
    cat <<'EOF'
usage: tools/ai/nelisp-ai.sh <command> [args]

  status              regenerate target/ai/STATUS.{json,md} — read this first
  check               run the fast gates, then verify — the pre-commit command
  verify              aggregate gate reports and print one verdict
  test                run the full ERT suite as gate "ert-full"
  standalone          build the binary and run "standalone-reader-test",
                      "binary-size-ratchet" and "emacs-parity"
  native-artifact     build the binary and run gate "nelisp-native-artifact-gate"
  selfhost            build the binary and run gate "standalone-selfhost-test"
  perf                build the binary and run gate "nelisp-performance-gate"
  smokes              run the 28 individual reader smokes as one gate
  extras [GROUP]      run the remaining binary-building gates, one report each;
                      GROUP is parity|variants|build|smokes (default: all, in
                      the historical order); "extras --list-all" prints
                      "group gate" lines
  presence            build the binary and run gate "substrate-presence-sweep"
                      (~354-name fboundp sweep, own tier: too slow for extras)
  test-one FILE...    run selected test files as gate "ert-focus"
  compile             byte-compile with error-on-warn as gate "compile"
  ns [FILE...]        namespace check (defaults to the recipe skeletons)
  recipes             run every recipe smoke against the standalone binary
  repl [OPTIONS]      start a live REPL with the full artifact runtime loaded
  alloc-sites [--depth N] [--top N] [--report FILE] SCRIPT
                      count allocations per call site in SCRIPT's marked
                      windows, under gdb
  runtime-probe       report what the standalone binary can actually do
  gate NAME -- CMD    run CMD and report it, reading its GATE-COUNT line
  probe EXPR          evaluate EXPR in the standalone runtime, output to files
  build-probe [-- CMD] build, then probe -- and refuse to probe if the build failed
  dev --request FILE --json  dispatch a v0.2 development protocol request
  doctor              print the toolchain and binary identity of this checkout
  gates-clean         delete every gate report (they are per-machine)

Every command that checks something writes a report into target/gates/.
`verify' is the only command whose exit code you should trust for "is the
tree good", because it is the only one that also knows which gates are
missing entirely.
EOF
}

cmd_status() {
    "$EMACS" --batch -Q -l "$here/nelisp-status.el" -f nelisp-status-run
    printf '\n'
    cat target/ai/STATUS.md
}

cmd_check() {
    # The same set the CI fast lane runs, in one command, so that
    # "what will CI say" is answerable before pushing rather than after.
    #
    # The full ERT suite is deliberately NOT here: it takes minutes, and
    # `verify' already holds you to the last ert-full report and prints
    # its age.  Run `test' when the age column says the evidence is old.
    check_steps="compile parens-check generated-source-parse doc200-census \
prelude-toplevel-check partial-inventory gate-selfcheck version-consistency \
gate-mutation \
ns-gate nl-check-gate fallback-inventory-selftest \
fallback-inventory bootstrap-contract \
wasm-dtw-skeleton-smoke \
unsafe-inventory ns-inventory \
reader-surface-audit pkg-graph pkg-load-lists \
parity-coverage substrate-presence-corpus-check \
vendor-shadow-gate \
doc-claims divergence-ledger ns"
    # NELISP_CHECK_SKIP lets CI hand a step to a job of its own rather than
    # drop it.  `gate-mutation' is the only user today: it is 1257 of the
    # Linux lane's 2784 seconds, in one serial stretch, and it now runs as
    # four parallel shards elsewhere.  A skipped step leaves no gate report,
    # so `verify' still counts it MISSING unless that other job's report is
    # merged in -- which is exactly the property that must not be lost here.
    for skip in ${NELISP_CHECK_SKIP:-}; do
        check_steps=$(printf '%s\n' $check_steps | grep -vx "$skip" | tr '\n' ' ')
        printf 'check: skipping %s (NELISP_CHECK_SKIP; it must run elsewhere)\n' "$skip"
    done
    failures=0
    for step in $check_steps; do
        printf '\n=== %s ===\n' "$step"
        case "$step" in
            compile) ( cmd_compile ) || failures=$((failures + 1)) ;;
            ns)      ( cmd_ns ) || failures=$((failures + 1)) ;;
            *)       ( cmd_gate "$step" -- make "$step" ) || failures=$((failures + 1)) ;;
        esac
    done
    # `check' only ran the steps above, so holding its trailing verify to
    # every gate in `gates.expected' -- including the binary-tier gates
    # `standalone'/`native-artifact'/`perf'/`extras'/`test' produce -- means
    # it fails on gates that have not had a chance to run yet, not on gates
    # this command actually exercised.  Measured on GitHub Actions run
    # 32604739757 (2026-08-23): every check-tier gate passed
    # (GATE-COUNT findings=0, gate-mutation 13/13) and the step still exited
    # nonzero, because the CI lane runs the binary-tier steps AFTER `check',
    # so their reports could not exist yet -- verify read that as
    # "ert-full: no report (the gate never ran)" etc. and failed the job
    # before it ever reached the steps that produce them.
    #
    # Scope the trailing verify to a manifest filtered to check's own gate
    # names.  Each kept line is copied verbatim (including a trailing `?')
    # from the real manifest, so a check-tier gate that IS missing or red
    # still fails verify -- only the gates outside this tier drop out of
    # scope, not the requiredness of the ones inside it.  Plain `verify',
    # run directly with no `NELISP_GATE_MANIFEST' override, is unaffected:
    # this only changes what `check' itself asks for at the end.
    scoped_manifest=$(check_tier_manifest "$check_steps")
    printf '\n=== verify (check-tier scope) ===\n'
    set +e
    NELISP_GATE_MANIFEST="$scoped_manifest" cmd_verify
    verify_code=$?
    set -e
    rm -f "$scoped_manifest"
    return "$verify_code"
}

check_tier_manifest() {
    # Build a `gates.expected'-shaped file containing only the gate names
    # `cmd_check' produces reports for, each copied verbatim (trailing `?'
    # and all) from the real manifest -- see `cmd_check' above for why.
    # Reads from `NELISP_GATE_MANIFEST' when the caller already pointed it
    # somewhere else, so a caller's own manifest stays the source of truth
    # for which of check's gates are required vs. optional.
    #
    # `ns' is the one step whose reported gate name differs from the step
    # name: `cmd_ns' called with no FILE arguments (as `check' calls it)
    # reports as `ns-recipes', not `ns' -- see `cmd_ns' below.
    #
    # A step name with no matching manifest line is not silently dropped:
    # that is `check' and `gates.expected' having drifted apart, the exact
    # shape of silent failure this whole harness exists to catch, so it is
    # a loud error here instead.
    steps=$1
    src=${NELISP_GATE_MANIFEST:-$here/gates.expected}
    out=$(mktemp)
    missing=""
    for s in $steps; do
        case "$s" in
            ns) name=ns-recipes ;;
            *)  name=$s ;;
        esac
        line=$(grep -E "^${name}\\??\$" "$src" | head -1 || true)
        if [ -z "$line" ]; then
            missing="$missing $name"
        else
            printf '%s\n' "$line" >> "$out"
        fi
    done
    if [ -n "$missing" ]; then
        rm -f "$out"
        printf 'nelisp-ai.sh check: gate(s)%s run by `check'"'"' are not in %s -- the check step list and gates.expected have drifted\n' "$missing" "$src" >&2
        exit 1
    fi
    printf '%s' "$out"
}

cmd_verify() {
    "$EMACS" --batch -Q -l "$here/nelisp-verify.el" -f nelisp-verify-run
}

run_ert_gate() {
    gate_name=$1
    shift
    files=$*
    if [ -z "$(printf '%s' "$files" | tr -d ' \n')" ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind ert --ran 0 \
            --failed 1 --reason "no test file matched; nothing was run" \
            --command "nelisp-ai.sh $gate_name"
        exit 1
    fi
    # Each file runs in its own `emacs --batch' (tools/run-tests-parallel.sh).
    # One Emacs loading every file never completed: files that called
    # `ert-run-tests-batch-and-exit' at load time ended the run early, and
    # without them the run reached tests whose files redefine each other's
    # functions ("source owner changed") and an ELF registration test that
    # crashes the host Emacs after the raw-call tests.  A file that fails to
    # load is an ERROR file, counted as one failure.
    started=$(date +%s)
    out_dir="target/test-parallel/$gate_name"
    summary="target/test-parallel/$gate_name.summary"
    mkdir -p target/test-parallel
    set +e
    # shellcheck disable=SC2086
    # The runner's default selector leaves out `:expensive-test', as
    # `make test' does; NELISP_GATE_SELECTOR overrides it.
    # The list goes through a file, not argv: the full suite overran the
    # Windows command-line limit (see TEST_FILES_FROM in the runner).
    list="target/test-parallel/$gate_name.files"
    printf '%s\n' $files > "$list"
    OUT_DIR="$out_dir" EMACS="$EMACS" TEST_FILES_FROM="$list" \
    SELECTOR="${NELISP_GATE_SELECTOR:-(not (tag :expensive-test))}" \
        "$here/../run-tests-parallel.sh" > "$summary" 2>&1
    code=$?
    set -e
    cat "$summary"
    totals=$(sed -n 's/^\[parallel-test\] TOTALS //p' "$summary" | tail -1)
    ran=$(printf '%s' "$totals" | sed -nE 's/.*ran=([0-9]+).*/\1/p')
    unexpected=$(printf '%s' "$totals" | sed -nE 's/.*unexpected=([0-9]+).*/\1/p')
    skipped=$(printf '%s' "$totals" | sed -nE 's/.*skipped=([0-9]+).*/\1/p')
    error_files=$(printf '%s' "$totals" | sed -nE 's/.*error-files=([0-9]+).*/\1/p')
    elapsed=$(( $(date +%s) - started ))
    if [ -z "$ran" ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind ert --ran 0 \
            --failed 1 --reason "the parallel runner printed no totals (exit $code)" \
            --command "nelisp-ai.sh $gate_name" || true
        code=1
    else
        failed=$(( unexpected + error_files ))
        # A nonzero runner exit with no counted failure (a file timed out
        # after printing its summary) still fails the gate.
        [ "$code" -ne 0 ] && [ "$failed" -eq 0 ] && failed=1
        "$here/gate-report.sh" --name "$gate_name" --kind ert \
            --ran "$(( ran - skipped ))" --passed "$(( ran - skipped - unexpected ))" \
            --failed "$failed" --skipped "$skipped" \
            --command "nelisp-ai.sh $gate_name" \
            --duration-ms "$(( elapsed * 1000 ))" || code=1
    fi
    printf 'GATE-COUNT checked=%s findings=%s\n' "${ran:-0}" "${failed:-1}"
    printf 'elapsed: %ss\n' "$elapsed"
    return $code
}

cmd_test() {
    run_ert_gate ert-full "$(test_files)"
}

cmd_native_artifact() {
    # The native artifact contract: bulk .neln builds, `--native-policy
    # required' proving every top-level defun entered native code, the audit
    # reporting coverage gaps, and the load/eval/exec commands preferring the
    # adjacent artifact.  Builds a binary, so it is out of `check' alongside
    # `standalone'.
    cmd_gate nelisp-native-artifact-gate -- make nelisp-native-artifact-gate
}

cmd_selfhost() {
    # The standalone interpreter loading its own compiler toolchain as source
    # and emitting a native ELF, with no Emacs in the loop.  Builds a binary,
    # so it is out of `check' with the other standalone gates.
    cmd_gate standalone-selfhost-test -- make standalone-selfhost-test
}

cmd_perf() {
    # Artifact runtime cache vs source fallback: both paths must load and eval
    # the same module, and the build must restore the cache enable marker it
    # removed.  Builds a binary; out of `check'.
    #
    # Doc 187's checked-arithmetic AOT comparison belongs in this perf tier:
    # ten independent compile + five-round measurements took 9.4s total on
    # the wiring host (~0.94s each), well inside this tier's cost, and it is a
    # performance ceiling rather than one of `extras'' subsystem smokes.
    failures=0
    cmd_gate nelisp-performance-gate -- make nelisp-performance-gate \
        || failures=$((failures + 1))
    cmd_gate bench-aot-checked-arith -- make bench-aot-checked-arith \
        || failures=$((failures + 1))
    [ "$failures" -eq 0 ]
}

cmd_smokes() {
    # The 28 `standalone-reader-*' targets, as one gate.  They test things
    # `standalone-reader-test' does not -- format directives, getenv, TLS,
    # processes, match-data, intern-soft, the FFI bridge -- and until the
    # 2026-08-21 sweep nothing ran them.
    cmd_gate standalone-reader-smokes -- make standalone-reader-smokes
}

cmd_presence() {
    # Task A: the definable-name surface (~354 names), one `fboundp' probe
    # each, across every substrate.  Its own command rather than folded
    # into `extras': measured at ~2400 process launches (vs. ~250 for
    # `substrate-parity-smoke'), too slow for that tier's per-gate budget
    # -- see tools/ai/gates.expected's substrate-presence-sweep entry for
    # the measurement.  Builds a binary, so it is out of `check' with the
    # other standalone gates.
    cmd_gate substrate-presence-sweep -- make substrate-presence-sweep
}

# "GROUP GATE" table for `extras', in the order the single-job tier ran them
# before it was split.  Each gate is in exactly one group
# (tools/check-extras-partition.sh enforces this against the original list).
# Groups are balanced by measured per-gate seconds:
#   parity   substrate-parity-smoke: ~510 process launches, 1261-2298 s
#            serial; runs through the NELISP_SUBSTRATE_PARITY_JOBS pool.
#   variants standalone-chunk-growth-test and standalone-eval-test rebuild
#            unit variants: ~1100-1650 s cold cache, 20-60 s warm.  Alone so
#            a cold unit cache costs only this leg.
#   build    the remaining binary-heavy gates (~2-3 min).
#   smokes   the small smokes (~1-2 min).
extras_table() {
    cat <<'TABLE_END'
build nelisp-runtime-image-cache-gate
build nelisp-source-command-substrate-gate
variants standalone-chunk-growth-test
build standalone-midform-gc-bounded
build standalone-parallel-compile-test
build standalone-selfhost-mt-test
evaltest standalone-eval-test
smokes wasm-runtime-image-smoke
smokes nelisp-nelix-native-hot-gate
parity substrate-parity-smoke
smokes nl-condition-standalone-smoke
smokes nl-safe-standalone-smoke
smokes nelisp-eval-closure-standalone-smoke
smokes nelisp-gcs-done-standalone-smoke
smokes nl-resource-standalone-smoke
smokes nl-num-standalone-smoke
smokes nelisp-toml-standalone-smoke
smokes nelisp-thread-standalone-smoke
smokes nelisp-thread-allocating-standalone-smoke
smokes nelisp-thread-mirror-guard-standalone-smoke
smokes nelisp-thread-percpu-roots-smoke
smokes standalone-reader-buffer-smoke
build precise-root-coverage
smokes nl-actor-standalone-smoke
TABLE_END
}

cmd_extras() {
    # The green gates that build a binary and were not wired.  One report each,
    # because unlike the reader smokes these are independent gates over
    # different subsystems: collapsing them would hide which one went red.
    #
    #   extras              every gate, in the historical order
    #   extras GROUP        only the gates of GROUP (parity|variants|build|smokes)
    #   extras --list-all   print "GROUP GATE" lines and exit
    group=${1:-}
    case "$group" in
      --list-all) extras_table; return 0 ;;
      ""|parity|variants|evaltest|build|smokes) ;;
      *) echo "extras: unknown group '$group' (parity|variants|evaltest|build|smokes|--list-all)" >&2
         return 2 ;;
    esac
    failures=0
    # The table is read on fd 3 so a gate's stdin is never the table.  A
    # here-document, not `< <(...)': this runs under /bin/sh (dash).
    while read -r grp g <&3; do
        [ -z "$group" ] || [ "$grp" = "$group" ] || continue
        printf '\n=== %s ===\n' "$g"
        # NELISP_AI_EXTRAS_EXCLUDE: space-separated gates a caller has moved
        # to another ledger (tools/ai/main-ci-reds/run-heavy.sh extras-s3).
        # Empty by default, so CI runs every gate.
        case " ${NELISP_AI_EXTRAS_EXCLUDE:-} " in
          *" $g "*) echo "excluded by NELISP_AI_EXTRAS_EXCLUDE"; continue ;;
        esac
        ( cmd_gate "$g" -- make "$g" ) || failures=$((failures + 1))
    done 3<<EXTRAS_TABLE_EOF
$(extras_table)
EXTRAS_TABLE_EOF
    [ "$failures" -eq 0 ]
}

cmd_standalone() {
    # Not in `check' for the same reason `test' is not: it builds a binary
    # from the tree, which is minutes rather than seconds.  `verify' holds
    # you to the last report and prints its age, so this is the command to
    # run when that column says the evidence is old.  On a host that cannot
    # run the target it reports a reasoned skip, not a pass.
    failures=0
    cmd_gate standalone-reader-test -- make standalone-reader-test \
        || failures=$((failures + 1))
    # binary-size-ratchet consumes the binary standalone-reader-test just
    # built (its own prerequisite is conditional -- it does not build
    # again).  Wired here rather than as its own command: every other
    # binary-tier gate already has a `cmd_X' of its own, but this one has
    # nothing to measure without a fresh build having just happened, and
    # `nelisp-ai.sh standalone' is the command that makes that happen.
    cmd_gate binary-size-ratchet -- make binary-size-ratchet \
        || failures=$((failures + 1))
    # emacs-parity: differential vs the host Emacs already on this
    # machine, over `test/nelisp-shadow-differential-cases.el'.
    # Mutation-proven (tools/gate-mutations.txt) since 2026-08-19 but
    # never wired into `nelisp-ai.sh' at all until this pass -- it needs
    # the same binary this command already built, and its own Makefile
    # prerequisite is the identical conditional-build check
    # `binary-size-ratchet' uses, so it costs nothing extra here.
    cmd_gate emacs-parity -- make emacs-parity \
        || failures=$((failures + 1))
    [ "$failures" -eq 0 ]
}

cmd_test_one() {
    [ $# -gt 0 ] || { echo "usage: nelisp-ai.sh test-one test/nelisp-FOO-test.el" >&2; exit 2; }
    run_ert_gate ert-focus "$*"
}

cmd_compile() {
    # Mirrors the root Makefile's SRCS + PACKAGE_SRCS, including the
    # nl-* packages.  Keep the two in step: a glob that quietly stops
    # matching is the same failure this harness exists to catch, and it
    # is easiest to introduce right here.
    # Keep core ahead of packages, as the Makefile does with its separate
    # SRCS and PACKAGE_SRCS lists.  One `ls' over all three globs globally
    # sorts packages/ before src/; package compilation can then `require'
    # core sources before their lint pass and mask unknown-function errors.
    core_srcs=$(ls src/nelisp*.el 2>/dev/null || true)
    package_srcs=$(ls packages/*/src/nelisp*.el \
                      packages/*/src/nl-*.el 2>/dev/null || true)
    srcs="$core_srcs
$package_srcs"
    if [ -z "$srcs" ]; then
        "$here/gate-report.sh" --name compile --kind lint --ran 0 --failed 1 \
            --reason "no source file matched" --command "nelisp-ai.sh compile"
        exit 1
    fi
    started=$(date +%s)
    set +e
    # shellcheck disable=SC2046,SC2086
    "$EMACS" --batch -Q -L src $(load_path_args) \
        --eval '(setq byte-compile-error-on-warn t)' \
        -f batch-byte-compile $srcs
    code=$?
    set -e
    produced=$(ls src/nelisp*.elc packages/*/src/nelisp*.elc \
                  packages/*/src/nl-*.elc 2>/dev/null | wc -l | tr -d ' ')
    # Byte-compiled artifacts are removed again unless asked for.  This
    # is a lint check, and the root Makefile's `test' target deletes
    # them before every run for a documented reason: byte-compiled
    # `nelisp-eval.el' adds host stack frames that trip
    # `max-lisp-eval-depth' inside the self-host probes.  Leaving .elc
    # behind would make a later test run depend on whether someone had
    # linted first.  NELISP_KEEP_ELC=1 opts out.
    if [ -z "${NELISP_KEEP_ELC:-}" ]; then
        rm -f src/nelisp*.elc packages/*/src/nelisp*.elc packages/*/src/nl-*.elc
        printf 'removed %s .elc (set NELISP_KEEP_ELC=1 to keep them)\n' "$produced"
    fi
    "$here/gate-report.sh" --name compile --kind lint \
        --ran "$produced" --passed "$produced" \
        --failed "$([ $code -eq 0 ] && echo 0 || echo 1)" \
        --duration-ms "$(( ($(date +%s) - started) * 1000 ))" \
        --command "nelisp-ai.sh compile"
}

cmd_recipes() {
    # The recipes are the answer to "can I build something on this?", so
    # they are the surface most expensive to let rot: nobody notices a
    # stale recipe until they follow it.  One command runs them all.
    #
    # Each smoke reports its own gate and skips with a reason when the
    # binary is missing, so this loop does not need to know which shapes
    # are viable on this host.
    found=0
    failures=0
    for script in recipes/*/verify.sh; do
        [ -f "$script" ] || continue
        found=$((found + 1))
        printf '\n=== %s ===\n' "$(dirname "$script" | sed 's|recipes/||')"
        ( sh "$script" ) || failures=$((failures + 1))
    done
    if [ "$found" -eq 0 ]; then
        printf 'no recipe smoke found under recipes/*/verify.sh\n' >&2
        exit 1
    fi
    printf '\n%d recipe(s), %d failing\n' "$found" "$failures"
    [ "$failures" -eq 0 ]
}

cmd_runtime_probe() {
    # Asks the binary what it can do, instead of consulting a table
    # somebody wrote down once.  The recipes used to carry these facts by
    # hand and two of them were already wrong.
    gate_name=${NELISP_GATE_NAME:-runtime-probe}
    if ! bin=$(nelisp_binary); then
        "$here/gate-report.sh" --name "$gate_name" --kind probe             --reason "no nelisp binary in target/; build one or set NELISP_BIN"             --command "nelisp-ai.sh runtime-probe"
        return 0
    fi
    mkdir -p target/ai
    log=$(mktemp)
    set +e
    "$bin" --load tools/ai/runtime-probe.el > "$log" 2>&1
    code=$?
    set -e
    # The identity goes into the OUTPUT, not only into the report.  A probe
    # table is read as a transcript -- pasted into a message, scrolled back
    # to, compared against an earlier run -- and on its own it cannot say
    # which binary produced it.  Measured 2026-08-19: a build failed, the
    # next command probed the binary that was already in target/, and the
    # table it printed was indistinguishable from a passing run.  That
    # happened three times in one day, once immediately after building the
    # command meant to prevent it, because `build-probe' can only guard
    # measurements it starts.  A line that travels with the output guards
    # every reader of it.
    printf 'PROBE-BINARY %s\n' "$(binary_identity "$bin")"
    grep -aE '^PROBE ' "$log" || true
    checked=$(grep -acE '^PROBE ' "$log" || true)
    rm -f "$log"
    if [ "$code" -ne 0 ] || [ "${checked:-0}" -eq 0 ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind probe             --ran "${checked:-0}" --failed 1             --reason "the probe did not finish (exit $code)"             --command "nelisp-ai.sh runtime-probe"
        exit 1
    fi
    "$here/gate-report.sh" --name "$gate_name" --kind probe         --ran "$checked" --passed "$checked" --failed 0         --command "nelisp-ai.sh runtime-probe ($(binary_identity "$bin"))"
}

cmd_gate() {
    # Wrap a command that already knows what it checked.  The command
    # must print a line of the form
    #
    #   GATE-COUNT checked=<files> findings=<n>
    #
    # and its absence is itself a failure: a gate that will not say what
    # it examined cannot be believed when it says nothing is wrong.
    # `make parens-check' prints nothing at all on a clean run, so an
    # empty file list and a clean tree looked identical from outside.
    #
    # A gate that cannot run on this host prints instead
    #
    #   GATE-SKIP <reason>
    #
    # which is recorded as a reasoned skip.  The standalone gates used to
    # exit 0 on the wrong platform, which reads exactly like a pass.
    [ $# -ge 3 ] || { echo 'usage: nelisp-ai.sh gate NAME -- COMMAND...' >&2; exit 2; }
    gate_name=$1
    shift
    [ "$1" = "--" ] || { echo 'nelisp-ai.sh gate: expected -- after NAME' >&2; exit 2; }
    shift
    log=$(mktemp)
    started=$(date +%s)
    # Stream the output while the command runs and keep the full log for
    # the parsing below.  The command writes to the log file, never into a
    # pipe: a pipe would also wait for any child the gate leaves behind
    # holding stdout, so a finished gate could hang the job.  `tail --pid'
    # follows the file until the command exits.  Where tail has no --pid
    # (BSD tail on macOS) the log is printed once the command finishes, as
    # before.  `<&0' keeps the caller's stdin, which an asynchronous list
    # would otherwise replace with /dev/null.
    set +e
    "$@" <&0 > "$log" 2>&1 &
    gate_pid=$!
    if tail --pid="$$" -n 0 /dev/null >/dev/null 2>&1; then
        tail --pid="$gate_pid" -n +1 -f "$log"
    else
        streamed=no
    fi
    wait "$gate_pid"
    code=$?
    set -e
    if [ "${streamed:-yes}" = no ]; then
        cat "$log"
    fi
    skip=$(grep -aE '^GATE-SKIP ' "$log" | tail -1 | sed 's/^GATE-SKIP //' || true)
    if [ -n "$skip" ]; then
        duration=$(( ($(date +%s) - started) * 1000 ))
        rm -f "$log"
        "$here/gate-report.sh" --name "$gate_name" --kind wrapped \
            --duration-ms "$duration" --reason "$skip" --command "$*"
        return 0
    fi
    line=$(grep -aE '^GATE-COUNT ' "$log" | tail -1 || true)
    checked=$(printf '%s' "$line" | sed -n 's/.*checked=\([0-9][0-9]*\).*/\1/p')
    findings=$(printf '%s' "$line" | sed -n 's/.*findings=\([0-9][0-9]*\).*/\1/p')
    # The command's own verdict line, when it has one.  A wrapped gate
    # that reports only a count says "1704 findings" where the tool
    # itself said which kind went over its baseline -- keep that half.
    detail=$(grep -aE 'FAIL' "$log" | tail -1 | cut -c1-200 || true)
    duration=$(( ($(date +%s) - started) * 1000 ))
    rm -f "$log"
    if [ -z "$checked" ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind wrapped --ran 0 \
            --failed 1 --duration-ms "$duration" \
            --reason "no GATE-COUNT line; the command did not report what it checked (exit $code)" \
            --command "$*"
        exit 1
    fi
    if [ "$code" -eq 0 ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind wrapped \
            --ran "$checked" --passed "$checked" --failed 0 \
            --duration-ms "$duration" --command "$*"
    else
        "$here/gate-report.sh" --name "$gate_name" --kind wrapped \
            --ran "$checked" --passed 0 --failed 1 \
            --duration-ms "$duration" \
            --reason "${detail:-exit $code with ${findings:-?} finding(s)}" \
            --command "$*"
    fi
}

cmd_ns() {
    # Elisp has one obarray, so a second definition of a name silently
    # wins.  `nl-ns' reports the boundaries the language cannot enforce.
    # Whole-tree checking is `make ns-inventory', which ratchets against
    # a baseline; this is for a small set that should simply be clean.
    if [ $# -gt 0 ]; then
        files=$*
        gate_name=${NELISP_GATE_NAME:-ns}
    else
        files=$(ls recipes/*/skeleton/*.el 2>/dev/null || true)
        gate_name=${NELISP_GATE_NAME:-ns-recipes}
    fi
    if [ -z "$(printf '%s' "$files" | tr -d ' \n')" ]; then
        "$here/gate-report.sh" --name "$gate_name" --kind ns --ran 0 \
            --failed 1 --reason "no file matched; nothing was checked" \
            --command "nelisp-ai.sh ns"
        exit 1
    fi
    # shellcheck disable=SC2086
    NELISP_GATE_NAME="$gate_name" \
        "$EMACS" --batch -Q -L packages/nl-prelude/src -L packages/nl-ns/src \
            -l "$here/nelisp-ns-check.el" -f nelisp-ns-check-run $files
}

cmd_probe() {
    [ $# -gt 0 ] || { echo "usage: nelisp-ai.sh probe '(+ 40 2)'" >&2; exit 2; }
    expr=$1
    bin=$(nelisp_binary) || { echo "no nelisp binary in target/; set NELISP_BIN" >&2; exit 2; }
    dir="target/ai/probe/$(date +%Y%m%d-%H%M%S)-$$"
    mkdir -p "$dir"
    printf '%s' "$expr" > "$dir/expr.el"
    set +e
    "$bin" --eval "$expr" > "$dir/stdout.txt" 2> "$dir/stderr.txt"
    code=$?
    set -e
    {
        printf 'expr_file: %s\n' "$dir/expr.el"
        printf 'exit: %s\n' "$code"
        printf 'binary: %s\n' "$(binary_identity "$bin")"
        printf 'finished: %s\n' "$(date +%Y-%m-%dT%H:%M:%S%z)"
    } > "$dir/meta.txt"
    # Only the path goes to stdout.  Reading the value out of a terminal
    # transcript is how `tail -1' ends up returning the shell's own echo,
    # and how oversized frames get truncated on the way back.
    printf '%s\n' "$dir"
}

cmd_repl_cleanup() {
    # The full artifact runtime is generated for this session only.  Keep it
    # out of target/ (which may belong to another build) and remove it on
    # normal exit as well as an interrupted interactive session.
    if [ -n "${repl_tmp_dir:-}" ]; then
        rm -rf "$repl_tmp_dir"
    fi
}

cmd_repl_signal() {
    # Kill and reap both sides explicitly before leaving the shell.  The
    # bootstrap is streamed through a named pipe by a tracked shell producer;
    # leaving it behind would let it keep reading the caller's terminal.
    repl_signal_status=$1
    if [ -n "${repl_generator_pid:-}" ]; then
        kill "$repl_generator_pid" 2>/dev/null || true
    fi
    if [ -n "${repl_pid:-}" ]; then
        kill "$repl_pid" 2>/dev/null || true
    fi
    if [ -n "${repl_producer_pid:-}" ]; then
        kill "$repl_producer_pid" 2>/dev/null || true
    fi
    if [ -n "${repl_pid:-}" ]; then
        wait "$repl_pid" 2>/dev/null || true
    fi
    if [ -n "${repl_generator_pid:-}" ]; then
        wait "$repl_generator_pid" 2>/dev/null || true
    fi
    if [ -n "${repl_producer_pid:-}" ]; then
        wait "$repl_producer_pid" 2>/dev/null || true
    fi
    cmd_repl_cleanup
    trap - EXIT HUP INT TERM
    exit "$repl_signal_status"
}

cmd_alloc_sites() {
    if [ "${1:-}" = "-h" ] || [ "${1:-}" = "--help" ] || [ $# -eq 0 ]; then
        cat <<'EOF'
usage: tools/ai/nelisp-ai.sh alloc-sites [--depth N] [--top N] [--report FILE] SCRIPT

Run SCRIPT with `target/nelisp --load' under gdb and count its allocations by
call site.  SCRIPT marks each window to measure with (nelisp--debug-switch 24)
before it and (nelisp--debug-switch 25) after it, the switches that turn the
allocator's own counters on and off.  For each window this prints the
allocations grouped by the caller above the allocator and by caller chain
(--depth frames, default 6; --top rows per table, default 15), and checks
their number against the allocator's success counters, so an allocation the
breakpoint missed makes the window INCOMPLETE rather than short.  The full
report is written as JSON to --report (default
target/ai/alloc-sites/SCRIPT-NAME.json).

Every allocation inside a window stops the reader once: keep windows to a few
thousand allocations.  Exit status 0 when every window was complete, 1 when a
window was incomplete or left open or the reader failed, 2 when SCRIPT marked
no window or the arguments were wrong.  NELISP_BIN selects the binary;
NELISP_ALLOC_SITES_SCRIPT runs another copy of the gdb script.
EOF
        [ $# -eq 0 ] && return 2
        return 0
    fi
    alloc_depth=6
    alloc_top=15
    alloc_report=
    while [ $# -gt 1 ]; do
        case "$1" in
            --depth)  alloc_depth=$2; shift 2 ;;
            --top)    alloc_top=$2; shift 2 ;;
            --report) alloc_report=$2; shift 2 ;;
            *)        break ;;
        esac
    done
    if [ $# -ne 1 ]; then
        printf 'alloc-sites: expected one SCRIPT after the options, got: %s\n' "$*" >&2
        return 2
    fi
    alloc_script=$1
    if [ ! -f "$alloc_script" ]; then
        printf 'alloc-sites: no such script: %s\n' "$alloc_script" >&2
        return 2
    fi
    if ! command -v gdb >/dev/null 2>&1; then
        printf 'alloc-sites: gdb is required\n' >&2
        return 2
    fi
    alloc_bin=${NELISP_BIN:-target/nelisp}
    if [ ! -x "$alloc_bin" ]; then
        printf 'alloc-sites: no binary at %s; build it with make standalone-reader\n' "$alloc_bin" >&2
        return 2
    fi
    if [ -z "$alloc_report" ]; then
        alloc_name=$(basename "$alloc_script" .el)
        alloc_report=target/ai/alloc-sites/$alloc_name.json
    fi
    mkdir -p "$(dirname "$alloc_report")"
    NELISP_ALLOC_SITES_DEPTH=$alloc_depth NELISP_ALLOC_SITES_TOP=$alloc_top \
    NELISP_ALLOC_SITES_REPORT=$alloc_report \
        gdb -batch -nx -x "${NELISP_ALLOC_SITES_SCRIPT:-$here/nelisp-alloc-sites.py}" \
            --args "$alloc_bin" --load "$alloc_script"
}

cmd_repl() {
    if [ "${1:-}" = "-h" ] || [ "${1:-}" = "--help" ]; then
        cat <<'EOF'
usage: tools/ai/nelisp-ai.sh repl [--runtime-only] [--no-prompt] [--no-print]

Start the standalone REPL after loading the full artifact-command runtime in
the same live session.  This makes `nelisp-artifact-reload-source-file'
available to an interactive development session.  The command uses an
existing target binary; build it first with `make standalone-reader`, or set
NELISP_BIN to a host-runnable binary. Use --runtime-only first to load the
native allocator/GC development API with host-side compilation.
EOF
        return 0
    fi

    repl_mode=artifact
    repl_required=nelisp-artifact-reload-source-file
    if [ "${1:-}" = "--runtime-only" ]; then
        repl_mode=runtime
        repl_required=nelisp-runtime-build-and-stage
        shift
    fi

    repl_bin=$(nelisp_binary 2>/dev/null || true)
    if [ -z "$repl_bin" ] || [ ! -f "$repl_bin" ]; then
        cat >&2 <<'EOF'
nelisp-ai.sh repl: no standalone binary was found.
Build one with:
  make standalone-reader
or set NELISP_BIN to a host-runnable target/nelisp binary.
EOF
        return 1
    fi

    repl_tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/nelisp-ai-repl.XXXXXX") || {
        echo 'nelisp-ai.sh repl: cannot create a temporary runtime directory' >&2
        return 1
    }
    trap 'cmd_repl_cleanup' EXIT
    trap 'cmd_repl_signal 129' HUP
    trap 'cmd_repl_signal 130' INT
    trap 'cmd_repl_signal 143' TERM
    repl_runtime="$repl_tmp_dir/runtime.el"
    repl_bootstrap="$repl_tmp_dir/bootstrap.el"
    repl_generator_pid=

    # Generate through the same source producer used by the standalone
    # artifact command.  Passing the output path through an environment
    # variable keeps shell quoting out of the Elisp form, including when
    # TMPDIR contains spaces or quote characters.  The generator's progress
    # lines go to a log shown only on failure, and the runtime is loaded with
    # `inhibit-message' bound: vendored GNU sources print obsolete-macro
    # warnings while loading (as GNU does), which are not the session's
    # output.
    set +e
    NELISP_AI_REPL_RUNTIME="$repl_runtime" NELISP_AI_REPL_MODE="$repl_mode" \
        "$EMACS" --batch -Q -L lisp -L src -L scripts \
        --eval '(setq load-prefer-newer t)' \
        --eval '(if (equal (getenv "NELISP_AI_REPL_MODE") "runtime")
                    (with-temp-file (getenv "NELISP_AI_REPL_RUNTIME")
                      (prin1 (list (quote load)
                                   (expand-file-name "lisp/nelisp-runtime-development.el")
                                   nil t) (current-buffer))
                      (insert "\n"))
                  (require (quote nelisp-standalone-build))
                  (with-temp-file (getenv "NELISP_AI_REPL_RUNTIME")
                    ;; A session started from a runtime image defaults to
                    ;; dynamic binding, and the runtime has closures.
                    (insert ";;; -*- lexical-binding: t; -*-\n"
                            (nelisp-standalone--artifact-command-runtime-src t))))' \
        2> "$repl_tmp_dir/generate.log" &
    repl_generator_pid=$!
    wait "$repl_generator_pid"
    repl_generation_status=$?
    repl_generator_pid=
    set -e
    if [ "$repl_generation_status" -ne 0 ]; then
        cat "$repl_tmp_dir/generate.log" >&2
        echo "nelisp-ai.sh repl: failed to generate $repl_runtime" >&2
        return 1
    fi

    # The path is read from the environment inside NeLisp rather than
    # interpolated into source.  A tracked shell producer writes exactly one
    # bootstrap form and then copies the caller's input into a named pipe.
    # Keeping its PID lets normal exit and signal paths reap it along with the
    # native child, including when stdin remains open after `(exit)'.
    printf '%s\n' '(condition-case err (progn (let ((inhibit-message t)) (load (getenv "NELISP_AI_REPL_RUNTIME"))) (unless (fboundp (intern (getenv "NELISP_AI_REPL_REQUIRED"))) (error "selected runtime API was not loaded"))) (error (nelisp--write-stderr-line (format "nelisp-ai.sh repl: runtime bootstrap failed: %S" err)) (exit 1)))' > "$repl_bootstrap"
    repl_input_fifo="$repl_tmp_dir/input.fifo"
    if ! mkfifo "$repl_input_fifo"; then
        echo "nelisp-ai.sh repl: cannot create $repl_input_fifo" >&2
        return 1
    fi
    # POSIX shells commonly give an asynchronous command /dev/null as its
    # stdin.  Duplicate the caller's descriptor before starting the producer
    # so its explicit FD3 remains the live pipe or terminal input.
    exec 3<&0
    set +e
    (
        # These are shell builtins, so killing this producer cannot leave a
        # second `cat' process consuming the terminal after the REPL exits.
        while IFS= read -r repl_bootstrap_line || [ -n "$repl_bootstrap_line" ]; do
            printf '%s\n' "$repl_bootstrap_line"
        done < "$repl_bootstrap"
        while IFS= read -r repl_input_line || [ -n "$repl_input_line" ]; do
            printf '%s\n' "$repl_input_line"
        done <&3
    ) > "$repl_input_fifo" &
    repl_producer_pid=$!
    NELISP_AI_REPL_RUNTIME="$repl_runtime" NELISP_AI_REPL_REQUIRED="$repl_required" \
        "$repl_bin" --repl "$@" < "$repl_input_fifo" &
    repl_pid=$!
    exec 3<&-
    wait "$repl_pid"
    repl_status=$?
    set -e
    kill "$repl_producer_pid" 2>/dev/null || true
    wait "$repl_producer_pid" 2>/dev/null || true
    repl_pid=
    repl_producer_pid=
    trap - EXIT HUP INT TERM
    cmd_repl_cleanup
    return "$repl_status"
}

cmd_build_probe() {
    # Build, then measure -- and refuse to measure when the build failed.
    #
    # The event this prevents, measured 2026-08-19: a reader build exited
    # 255 and the next steps in the same shell command ran the binary that
    # was already there, printing a clean `42' and a full probe table.
    # Read without the exit code, that is indistinguishable from "built
    # fine, nothing changed" -- a failure wearing a pass, which is the
    # same shape as a gate that exits 0 without running.
    #
    # Noticing it took a habit (print BUILD_EXIT first), and a habit is a
    # memory dependency.  This is the same rule as an exit code, moved
    # somewhere it cannot be skipped.
    #
    # Everything after `--' replaces the default build command.
    if [ "${1:-}" = "--" ]; then shift; fi
    [ $# -gt 0 ] || set -- make standalone-reader
    printf '=== build: %s ===\n' "$*"
    set +e
    "$@"
    code=$?
    set -e
    if [ "$code" -ne 0 ]; then
        printf '\n=== NOT MEASURING ===\n'
        printf 'build failed (exit %s).  Any measurement now would run the\n' "$code"
        printf 'binary that was already in target/, and report it as this\n'
        printf "build's result.\n"
        # `|| true': a failing gate report must not become the exit
        # status.  Without it `set -e' ends the script here and the
        # build's own code never propagates -- a build that died 255
        # reported 1, which is the report's status wearing the build's
        # name.
        "$here/gate-report.sh" --name build-probe --kind smoke \
            --ran 1 --passed 0 --failed 1 \
            --reason "build failed (exit $code); no measurement taken" \
            --command "nelisp-ai.sh build-probe -- $*" || true
        exit "$code"
    fi
    if ! bin=$(nelisp_binary); then
        printf '\n=== NOT MEASURING ===\n'
        printf 'build reported success but left no binary in target/.\n'
        "$here/gate-report.sh" --name build-probe --kind smoke \
            --ran 1 --passed 0 --failed 1 \
            --reason "build exited 0 but produced no binary" \
            --command "nelisp-ai.sh build-probe -- $*" || true
        exit 1
    fi
    # Which binary produced the numbers is part of the numbers.
    printf '\n=== measuring: %s ===\n' "$(binary_identity "$bin")"
    NELISP_GATE_NAME=build-probe cmd_runtime_probe
}

cmd_doctor() {
    printf 'repo:        %s\n' "$root"
    printf 'branch:      %s\n' "$(git rev-parse --abbrev-ref HEAD 2>/dev/null || echo '?')"
    printf 'head:        %s\n' "$(git rev-parse --short HEAD 2>/dev/null || echo '?')"
    printf 'worktrees:   %s\n' "$(git worktree list 2>/dev/null | wc -l | tr -d ' ')"
    printf 'emacs:       %s\n' "$("$EMACS" --version 2>&1 | head -1)"
    printf 'make:        %s\n' "$(make --version 2>&1 | head -1)"
    if bin=$(nelisp_binary); then
        printf 'nelisp:      %s\n' "$(binary_identity "$bin")"
        printf 'nelisp mtime:%s\n' " $(date -r "$bin" +%Y-%m-%dT%H:%M:%S 2>/dev/null || echo '?')"
    else
        printf 'nelisp:      (none in target/)\n'
    fi
    printf 'gate dir:    %s (%s report(s))\n' "$GATE_DIR" \
        "$(ls "$GATE_DIR"/*.json 2>/dev/null | wc -l | tr -d ' ')"
}

cmd_dev() {
    [ "$#" -eq 3 ] && [ "${1:-}" = "--request" ] || { printf 'dev requires --request FILE --json\n' >&2; exit 2; }
    request=$2
    [ "${3:-}" = "--json" ] || { printf 'dev requires --json\n' >&2; exit 2; }
    [ -r "$request" ] || { printf 'request is not readable: %s\n' "$request" >&2; exit 2; }
    NELISP_DEV_REQUEST_FILE=$(cd "$(dirname "$request")" && pwd)/$(basename "$request")
    export NELISP_DEV_REQUEST_FILE
    set +e
    "$EMACS" --batch -Q -L lisp -L src -L test -L scripts \
        --load scripts/nelisp-dev-cli.el --eval '(nelisp-dev-cli-main)'
    code=$?
    set -e
    return "$code"
}

cmd_gates_clean() {
    rm -f "$GATE_DIR"/*.json
    printf 'cleared %s\n' "$GATE_DIR"
}

command=${1:-help}
[ $# -gt 0 ] && shift || true
case "$command" in
    help|-h|--help) cmd_help ;;
    status)         cmd_status ;;
    check)          cmd_check ;;
    verify)         cmd_verify ;;
    test)           cmd_test ;;
    standalone)     cmd_standalone ;;
    native-artifact) cmd_native_artifact ;;
    selfhost)       cmd_selfhost ;;
    perf)           cmd_perf ;;
    smokes)         cmd_smokes ;;
    extras)         cmd_extras "$@" ;;
    presence)       cmd_presence ;;
    test-one)       cmd_test_one "$@" ;;
    compile)        cmd_compile ;;
    gate)           cmd_gate "$@" ;;
    ns)             cmd_ns "$@" ;;
    recipes)        cmd_recipes ;;
    runtime-probe)  cmd_runtime_probe ;;
    probe)          cmd_probe "$@" ;;
    repl)            cmd_repl "$@" ;;
    alloc-sites)    cmd_alloc_sites "$@" ;;
    build-probe)    cmd_build_probe "$@" ;;
    dev)            cmd_dev "$@" ;;
    doctor)         cmd_doctor ;;
    gates-clean)    cmd_gates_clean ;;
    *)              printf 'unknown command: %s\n\n' "$command" >&2; cmd_help >&2; exit 2 ;;
esac
