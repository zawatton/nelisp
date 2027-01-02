#!/usr/bin/env bash
export NELISP_NO_RUNTIME_DUMP=1 # This harness owns its bootstrap/image selection.
# Run the standalone-reader smoke targets, several at a time.
#
# Why parallel.  Measured on the ubuntu/30.1 lane of run 32931012524,
# `nelisp-ai.sh smokes' took 1269 seconds -- 21.2 of that lane's 60.6
# minutes, and the single largest step once gate-mutation is narrowed.
#
# They all read ./target/nelisp, and most of them rebuild it first.  The
# `standalone-reader' rule has no prerequisites and its target name is not
# the file it produces, so make can never see it as up to date: every
# invocation runs the full build.  Measured here, one smoke takes 26
# seconds of which 25 are that rebuild -- so the sequential gate spent the
# bulk of its 1269 seconds building the same binary 28 times over, from
# sources that do not change while it runs.
#
# Build it once, then pass `-o standalone-reader' so no worker rebuilds
# it (26s -> 1s per smoke, measured).  That is also what makes the
# parallel run safe: with every worker building, they collided on the
# output file --
#
#   Opening output file: Text file busy, .../target/nelisp
#   make[1]: *** [Makefile:421: standalone-reader] Error 255
#
# -- 13 of 28 targets, twice, and a serial pre-build did NOT fix it
# because the rule reruns regardless of what is already on disk.
#
# The mutation harness is unaffected: it invokes the individual smoke
# targets itself and relies on their rebuild, and never goes through here.
#
# Output is deliberately NOT interleaved: each target's log is captured
# whole and only printed if that target fails.  A parallel run that
# shuffles 28 streams together is unreadable exactly when you need to
# read it.
set -u
cd "$(dirname "$0")/.." || exit 1

jobs="${NELISP_SMOKE_JOBS:-}"
if [ -z "$jobs" ]; then
  cpus="$( (nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null || echo 2) )"
  jobs=$(( cpus > 4 ? 4 : cpus ))
  [ "$jobs" -lt 1 ] && jobs=1
fi

MAKE_BIN="${MAKE:-make}"

# Which target the sub-makes must build and run.  It arrives as
# `--target NAME' (an ARGUMENT, not an environment variable) and is
# re-stated on every sub-make below as a COMMAND-LINE variable.
#
# Both halves of that are deliberate.  The aggregate used to rely on
# `NELISP_STANDALONE_TARGET' reaching the sub-makes through the
# environment, which is true only where the environment survives -- and on
# at least one host this repository is developed on it does not.  There,
# `make' is a CYGWIN build while its recipes run MSYS2's `/bin/sh', and
# nothing crosses that boundary: `FOO=bar make' leaves FOO unset as a make
# variable AND inside the recipe shell, and even `export FOO' within a
# recipe leaves `env' without it.  Every gate then falls back to
# `./target/nelisp' instead of `./target/nelisp.exe' and the aggregate
# reports 41 failures of `Exec format error', which reads exactly like a
# real regression and names nothing.  Arguments cross that boundary;
# environment variables do not.
#
# NELISP_SMOKE_TARGET is still honoured as a fallback for a direct
# invocation, where the environment does work.
smoke_target="${NELISP_SMOKE_TARGET:-}"
if [ "${1:-}" = "--target" ]; then
  smoke_target="${2:-}"
  shift 2
fi
MAKE_TARGET_ARG=""
if [ -n "$smoke_target" ]; then
  MAKE_TARGET_ARG="NELISP_STANDALONE_TARGET=$smoke_target"
fi
export MAKE_TARGET_ARG
# Say which target every gate below is about to build and run.  When this
# went wrong the aggregate reported 41 `Exec format error' failures and
# nothing in its output named the cause.
printf '[reader-smokes] target=%s make=%s\n' \
  "${smoke_target:-<unset, gates fall back to their own default>}" \
  "$MAKE_BIN"

# CI runs the targets as two shards: shard 2 is the list below, shard 1 is
# every other target, so the two always add up to the full list.
SECOND_SHARD="standalone-reader-prelude-test standalone-reader-repl-smoke"
if [ -n "${READER_SMOKE_SHARD:-}" ]; then
  case "$READER_SMOKE_SHARD" in 1|2) ;; *) echo "[reader-smokes] bad shard '$READER_SMOKE_SHARD'" >&2; exit 2 ;; esac
  for t in $SECOND_SHARD; do
    case " $* " in *" $t "*) ;; *) echo "[reader-smokes] shard 2 names unknown target $t" >&2; exit 2 ;; esac
  done
  picked=""
  for t in "$@"; do
    case " $SECOND_SHARD " in *" $t "*) s=2 ;; *) s=1 ;; esac
    [ "$s" != "$READER_SMOKE_SHARD" ] || picked="$picked $t"
  done
  set -- $picked
fi
if [ -n "${READER_SMOKE_LIST_ONLY:-}" ]; then printf '%s\n' "$@"; exit 0; fi

mkdir -p target/tmp
status_dir="$(mktemp -d)"
trap 'rm -rf "$status_dir"' EXIT

# Record one finished target: its duration for the slowest-targets table
# and one progress line, so a long run is not silent until the end.  The
# line is a single printf (one write) so parallel workers cannot split it.
finish_target() {
  local t="$1" secs="$2" verdict="$3"
  printf '%s\n' "$secs" > "$status_dir/$t.secs"
  printf '[reader-smokes] %s done in %ss (%s)\n' "$t" "$secs" "$verdict"
}

run_one() {
  local t="$1" log="target/tmp/nelisp-smoke-$1.log" t0=$SECONDS
  if "$MAKE_BIN" --no-print-directory -o standalone-reader "$t" $MAKE_TARGET_ARG > "$log" 2>&1; then
    : > "$status_dir/$t.ok"
    finish_target "$t" $((SECONDS - t0)) ok
  else
    # Keep the tail with the marker: the aggregator prints it later, in
    # target order, instead of whenever this worker happened to finish.
    tail -40 "$log" > "$status_dir/$t.fail"
    finish_target "$t" $((SECONDS - t0)) FAIL
  fi
  rm -f "$log"
}
export -f run_one finish_target
export status_dir MAKE_BIN

# Six of these targets do NOT just read the binary: they rebuild it
# themselves, each with a different configuration --
# `standalone-reader-ffi-smoke' dynamic, `standalone-reader-tls-smoke'
# dynamic, `standalone-reader-ffi-unsupported-smoke' explicitly static
# (env -u NELISP_READER_DYNAMIC).  Each needs ./target/nelisp to BE its
# own variant while it runs, so they cannot share it with anything,
# including each other.  Measured: with all 41 in parallel these three
# were the only failures, `Text file busy' on the binary, while the other
# 38 passed against the default build.  They run serially, after the
# fan-out, so nobody is executing the binary while one of them replaces it.
#
# The other three -- prelude-test, repl-smoke, malformed-input-smoke --
# rebuild it too, and were NOT on this list because the guard below could
# not see them.  They reach the build through
# `-f nelisp-standalone-reader-{prelude,repl,malformed-input}-test', a
# driver that builds the reader itself, so grepping their recipe for the
# literal `nelisp-standalone-build-reader' finds nothing.  A guard with a
# false negative by construction: it reported "all clear" for exactly the
# targets it existed to catch.  On Windows the collision surfaces as
# `Opening output file: Permission denied, .../target/nelisp.exe'
# (`standalone-reader-prelude-test', 2026-08-30) rather than the
# `Text file busy' this comment describes -- same race, different OS
# wording.  The detection below now matches both spellings.
# The two dyn targets are adjacent so a sweep switches default -> dyn -> default
# once; they share target/nelisp-dyn and must never run concurrently.
SERIAL_SMOKES="standalone-reader-ffi-smoke standalone-reader-tls-smoke standalone-reader-ffi-unsupported-smoke standalone-reader-prelude-test standalone-reader-repl-smoke standalone-reader-malformed-input-smoke"

# That list is a copy of a fact about the Makefile, so check it still
# holds.  If a new smoke starts building the reader and is not listed, it
# joins the parallel group and reintroduces exactly the race this split
# exists to remove -- intermittently, which is the worst way to find out.
detected=""
for t in "$@"; do
  if awk "/^$t:/,/^\$/" Makefile 2>/dev/null \
       | grep -qE 'nelisp-standalone-build-reader|-f nelisp-standalone-reader-[a-z-]*-test'; then
    detected="$detected $t"
  fi
done
for t in $detected; do
  case " $SERIAL_SMOKES " in
    *" $t "*) ;;
    *) echo "[reader-smokes] FAIL: $t rebuilds the reader but is not in SERIAL_SMOKES"
       echo "GATE-COUNT checked=0 findings=1"; exit 1 ;;
  esac
done

par_list=""
for t in "$@"; do
  case " $SERIAL_SMOKES " in
    *" $t "*) ;;
    *) par_list="$par_list $t" ;;
  esac
done

# Build the binary once, before the fan-out.  A failure here is a build
# error, not a smoke result, and must not be reported as 28 failing smokes.
if ! "$MAKE_BIN" --no-print-directory standalone-reader $MAKE_TARGET_ARG > target/tmp/reader-build.log 2>&1; then
  echo "[reader-smokes] FAIL: standalone-reader did not build"
  tail -5 target/tmp/reader-build.log | sed 's/^/    /'
  echo "GATE-COUNT checked=0 findings=1"
  exit 1
fi

printf '%s\n' $par_list | xargs -P "$jobs" -I{} bash -c 'run_one "$@"' _ {}

# Serial tail: these replace ./target/nelisp, so nothing else may be
# running.  They rebuild it themselves -- no -o here.
for t in $SERIAL_SMOKES; do
  case " $* " in *" $t "*) ;; *) continue ;; esac
  log="target/tmp/nelisp-smoke-$t.log"
  t0=$SECONDS
  if "$MAKE_BIN" --no-print-directory "$t" $MAKE_TARGET_ARG > "$log" 2>&1; then
    : > "$status_dir/$t.ok"
    finish_target "$t" $((SECONDS - t0)) ok
  else
    tail -40 "$log" > "$status_dir/$t.fail"
    finish_target "$t" $((SECONDS - t0)) FAIL
  fi
  rm -f "$log"
done

ran=0; failed=0; failed_names=""
for t in "$@"; do
  if [ -e "$status_dir/$t.ok" ]; then
    ran=$((ran + 1))
  elif [ -e "$status_dir/$t.fail" ]; then
    ran=$((ran + 1)); failed=$((failed + 1)); failed_names="$failed_names $t"
    echo "[reader-smokes] FAIL: $t"
    sed 's/^/    /' "$status_dir/$t.fail"
  else
    # Neither marker: the worker died before it could write one (OOM, a
    # kill, xargs giving up).  That is not a pass, and counting it as one
    # would be the "gate that never ran read as green" failure this
    # repository has already been bitten by.
    ran=$((ran + 1)); failed=$((failed + 1)); failed_names="$failed_names $t(no-result)"
    echo "[reader-smokes] FAIL: $t produced no result (worker died before reporting)"
  fi
done

# Slowest targets first, shown whether or not anything failed.
echo "[reader-smokes] slowest targets"
for f in "$status_dir"/*.secs; do
  [ -e "$f" ] || continue
  printf '%s %s\n' "$(cat "$f")" "$(basename "$f" .secs)"
done | sort -k1,1nr -k2,2 | head -10 | while read -r secs name; do
  printf '    %4ss  %s\n' "$secs" "$name"
done

echo "GATE-COUNT checked=$ran findings=$failed"
if [ "$failed" -eq 0 ]; then
  echo "[reader-smokes] PASS: $ran smokes (-P $jobs)"
else
  echo "[reader-smokes] FAIL:$failed_names"
  exit 1
fi
