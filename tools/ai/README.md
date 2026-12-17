# tools/ai — gate reports and the status snapshot

## Start developing in a REPL

Run `make standalone-reader`, then `tools/ai/nelisp-ai.sh repl` from the
repository root. The command loads the full artifact runtime into a live
standalone session, so `nelisp-artifact-reload-source-file` can rebuild and
replace supported definitions without restarting it.

Follow the [REPL development guide](../../docs/repl-development.md) for a
complete error → edit → reload example, first-session setup, limitations,
and the smoke command. `tools/ai/nelisp-ai.sh repl --help` is the short
command reference. Interactive results complement the gates below.

## Why counts instead of exit codes

An exit code has two states.  A check has three: it passed, it failed, or
it never ran.  The third state is invisible to `$?`, and it is the one
that has actually cost time in this repository:

- a CI gate was appended after a target that was already red, so the job
  stopped before reaching it — it never executed once and was counted as
  passing for its entire life;
- a `wildcard test/*.el` pulled non-ERT driver scripts into the load
  list, the batch run died before defining a single test, and the result
  surfaced as `Error 127` rather than as "0 tests";
- three standalone smokes invoked a Linux binary on Windows, failed
  every run, and were ignored by everyone because they always failed.

So every gate here reports how many cases it executed, and the
aggregator, not the gate, decides the verdict.

## The report

One JSON file per gate in `target/gates/<name>.json`:

```json
{
  "schema": "nelisp-gate/1",
  "name": "ert-full",
  "kind": "ert",
  "status": "pass",
  "ran": 4873,
  "passed": 4873,
  "failed": 0,
  "skipped": 143,
  "reason": "",
  "command": "tools/ai/nelisp-ai.sh test",
  "duration_ms": 412300,
  "finished": "2026-08-17T17:12:29+0900",
  "host": "THINKPAD-E14-GE"
}
```

Status is derived, in this order:

| condition | status |
|---|---|
| non-empty `reason` and `failed` = 0 | `skip` — an explicit, reasoned skip |
| `failed` > 0 | `fail` |
| `ran` = 0 | `fail` — wired up, never exercised |
| otherwise | `pass` |

`ran` counts cases *executed*.  For ERT that is `total - skipped`, so a
suite in which everything skipped reports `ran` = 0 and fails.  A gate
that legitimately cannot run on this host says so with `--reason`, which
produces `skip`: loud, attributable, and distinct from both green and
red.  A skip with no reason is indistinguishable from a gate that quietly
stopped working, so it is rejected.

## The manifest

`gates.expected` lists the gates that must have produced a report.  This
is the half an exit code cannot supply: without it, "no report" and
"nothing to report" look identical, which is exactly how a gate can be
green and absent at the same time.  A trailing `?` marks a gate optional.

## Emitting a report

From Elisp:

```elisp
(require 'nelisp-gate-lib)
(nelisp-gate-emit :name "my-gate" :kind "smoke"
                  :ran 20 :passed 20 :failed 0
                  :command "make my-gate")
```

From shell — the usual case when wrapping an existing Makefile target:

```sh
tools/ai/gate-report.sh --name standalone-reader --kind smoke \
    --ran "$cases" --passed "$ok" --failed "$bad" \
    --command "make standalone-reader-test"

# or, when the gate cannot run here at all:
tools/ai/gate-report.sh --name standalone-reader --reason \
    "linux ELF, host is windows-x86_64"
```

Pass a real count.  A hard-coded `--ran 1` reintroduces precisely the
blindness this exists to remove.

## Wrapping a command: the GATE-COUNT line

Most existing checks already know what they examined; they just do not
say so. `make parens-check` scans 417 files and, on a clean tree,
prints nothing at all — indistinguishable from a run whose file list
came back empty.

The cheap fix is one line at the end of the tool:

```elisp
(princ (format "GATE-COUNT checked=%d findings=%d\n"
               (length paths) (length findings)))
```

and then:

```sh
tools/ai/nelisp-ai.sh gate parens-check -- make parens-check
```

The wrapper runs the command, reads the last `GATE-COUNT` line, and
reports `ran = checked`. **A missing GATE-COUNT line is a failure** —
rather than assuming the command checked something, the wrapper says it
refused to answer. `checked` counts files or cases; `findings` is
informational, because a ratchet gate legitimately passes with findings
below its baseline.

## GC phase summaries

`python3 tools/ai/gcstage-phase-summary.py .lane-tmp/COHORT --markdown`
reads existing gcstage0 `fresh/gcl-{nl,gnu}-{1,2,3}.{log,probe}` files,
checks completion, one explicit collection, required phases and finite
nonnegative timings, then writes `phases.json` and prints medians of three.
It consumes the entry/return probe's exclusive phase times; nested marking
inside weak processing stays in weak. It does not collect new probes.
The default runtime labels are `nl,gnu`; an optional comma-separated second
argument supports renamed NL cohorts. Incomplete or duplicate samples fail
before the JSON output is replaced. No other lane checkout is imported.

## Measurements: bench-compare.sh

A benchmark has a third outcome too: it can produce a number that the
machine invalidated. `tools/ai/bench-compare.sh` reports that as a
`skip` with the reason, never as a pass.

```sh
tools/ai/bench-compare.sh --name bench-borrow-check \
    --base      'PROBE_ARM=plain   PROBE_ITERATIONS=%N% nelisp --load probe.el' \
    --candidate 'PROBE_ARM=checked PROBE_ITERATIONS=%N% nelisp --load probe.el'
```

Three guards, each of which corresponds to a real wrong answer this
repository has published:

| guard | what it caught |
|---|---|
| slope: run each arm at `n=0` and `n=N`, subtract | start-up counted as work |
| drift: run the base arm twice at `n=N` | a "2.5x regression" that was background load |
| identity: commands, and optionally artifact digests, must differ | a "1.00x parity" between one program and itself |

## One command before committing

```sh
tools/ai/nelisp-ai.sh check
```

Runs compile, parens-check, unsafe-inventory, ns-inventory and the
recipe namespace check, then verifies — the same set the CI fast lane
runs, so the answer arrives before the push instead of after it.

That pairing is the point. `ns-inventory` existed for two days without
being in CI and drifted 85 findings past its baseline in that time; the
gate was fine, nothing ran it. A local command that mirrors CI, and a
CI step that mirrors the local command, is what keeps a ratchet a
ratchet.

## Bringing an existing gate under the contract

1. Make the gate print or return a case count instead of only exiting.
2. Call `gate-report.sh` at the end of the target, on both paths.
3. Move its name above the comment block in `gates.expected`.
4. Run `nelisp-ai.sh verify` and confirm the gate appears in the table.

## The harness is held to its own standard

`test/nelisp-ai-gate-test.el` runs in the normal ERT suite and covers
the rule everything else rests on: zero cases is a failure, a reasoned
skip is neither pass nor fail, a reason does not mask failures, reports
survive quotes and newlines in their text, and an unreadable report is a
finding rather than a crash.

Writing those tests found a real defect on the first run. The Elisp
`nelisp-gate-derive-status` tested the skip reason *before* the failure
count, so a gate that explained itself while failing reported `skip` —
while `gate-report.sh`, which implements the same rule in shell, had the
guard. Two implementations of one rule had silently diverged, and the
rule in question is the one that decides whether anything else is
believed.

## Files

| file | role |
|---|---|
| `nelisp-ai.sh` | the entry point; `help` lists commands |
| `bench-compare.sh` | two-arm measurement with slope, drift and identity guards |
| `nelisp-alloc-sites.py` | gdb script behind `alloc-sites`: allocations per call site in marked windows |
| `nelisp-gate-lib.el` | report writer for Elisp gates |
| `nelisp-ert-gate.el` | ERT batch runner that reports executed counts |
| `gate-report.sh` | report writer for shell gates |
| `nelisp-verify.el` | aggregator, manifest check, verdict |
| `nelisp-status.el` | generates `target/ai/STATUS.{json,md}` |
| `gates.expected` | which gates must exist |

Reports and STATUS live under `target/` — untracked and per machine, so
that a snapshot can never drift away from the tree it describes.  That
drift is the failure this tooling was built to end; committing its output
would recreate it.

## Lane self-gate instruction counter

`lane-selfgate.sh` uses `SELFGATE_IR_BACKEND=pmc` by default on Linux x86_64. It
compiles `selfgate/pmcrun.c` with `gcc -O2` into its private work directory,
then runs with ASLR disabled, on the first `SELFGATE_CPUS` CPU, with an
8 GiB virtual-memory limit. A usable Linux user-instruction perf event is
required; an unavailable or multiplexed counter fails the row. There is
no automatic availability fallback. VC directory status (vcd) and process-wait (prw) explicitly retain
Callgrind: native VC polling exceeded 0.1% spread at the required cold N=1;
prw's fixed 40 ms delay changes the polling work under native execution. `SELFGATE_IR_BACKEND=callgrind` selects the previous
Valgrind commands and client-request windows.

Ordinary rows still subtract fresh N=0 from N=iterations processes. Custom
rows use the same counter through `bench/custom-rows/run.sh`; bcm and ldsw
keep their existing preparation and completion checks.

Window rows use two complete executions with the **same** N and fixture.
The event is initially disabled in both. The measured execution enables it
at the existing PCF start marker and disables it at the end marker. The
control enables then immediately disables it at the start marker, counting
zero body iterations while still executing the body and all postconditions.
Their difference, divided by N, removes fixed counter-control overhead.
Preparation and cleanup are never counted: subtracting two huge setup totals
was unstable on gcl (over 1% spread against a 0.1% limit).

Both executions must produce the original completion markers, plus exactly
one balanced PMC-window marker. The zero-counted-window control is deliberate:
changing SELFGATE_N to zero would change stpa's preparation, skip expensive
postconditions, or change Org's input size instead of its iteration count.
No fixture definitions or checks are bypassed. The Japanese Org scaling
check uses this same path. The three Dired rows exclude
descendants, matching the old parser's parent Callgrind summary across execs.
Other rows include descendants.

The extracted `ir_once` and `ir_window` definitions remain self-contained
entry points: each sources `tools/ai/selfgate/pmc-ir.sh` as needed. Intake
must retain the tree's `pmc-ir.sh`, `pmcrun.c`, and `pmc-window.el` alongside
the row files, including in a control-build mirror. Its existing window
`a=0; b=$(ir_once ... window); per=(b-a)/n` calculation stays unchanged,
because `ir_window` performs the paired subtraction internally. For PMC,
refresh should use the same environment as the gate rather than selecting
a minimum across artificial `PADLAYOUT` values. Keep that workaround only
for the legacy Callgrind backend.

For refresh-par's greedy cost model, PMC ordinary rows launch two native
processes; PMC windows launch two processes and execute the window body
twice. Thus use `(2 if window else 1) * N * Ir + 2 * startup_cost` for PMC,
while retaining the old Callgrind model for that backend. Measured per-row
wall times are a better scheduling weight for windows with heavy uncounted
preparation. These are scheduler weights, not measurement corrections.

Run the counter's black-box contract checks with
`SELFGATE_CPUS=12 bash test/lane-selfgate-pmc-test.sh` (choose an allowed CPU).
They exercise inherited exec work, a masked control window, nonzero exits,
signals, and rejection of duplicate readings without rebuilding NeLisp.

To reproduce all Ir measurements without the unrelated gates, run:

```sh
SELFGATE_CPUS=12 SELFGATE_DDSKK=/path/to/staged/ddskk \
  tools/ai/selfgate/measure-ir.sh 3 > measurements.tsv
```

This runs the gate's actual fixture/scaling block and extracted functions,
prints three independent values per row, and reports wall times on stderr.
It retains the raw control/measured totals so spread calculations need not
mistake integer truncation for counter noise. Set `SELFGATE_IR_KEEP_WORK=1`
to retain its private logs. The work directory and TMPDIR match the gate's
`.lane-tmp/selfgate.XXXXXX` layout. Refresh must use this same TMPDIR layout:
file-name workloads charge for the length and depth of their fixture paths.

Use the complete pinned artifacts, including the GUI `.elc` sidecars for
gelc. `measure-ir.sh` refuses a missing/older GUI sidecar instead of silently
refreshing a source-load baseline. Copying the pin's sidecars with fresh
mtimes is sufficient; no runtime build is needed.

Hardware retired-instruction counts and Callgrind Ir are not identical for
all x86 instructions. A controlled one-megabyte `rep movsb` added 501 retired
instructions on this host, versus 1,000,014 Callgrind references. Rows with
bulk copies can therefore move even with an unchanged binary. Keep the
stored-baseline comparison separate from same-environment backend controls;
path-dependent rows also move when changing TMPDIR from a short system path
to the required lane-local directory. Do not hide either effect with a
per-row scale factor.

An optional row list after the repeat count targets a fresh-process probe,
for example `measure-ir.sh 3 ncfib rcjb`. Fixture/scaling checks still run;
unknown names fail before measurement. The r142 comparison/raw/validation
TSVs in `bench/selfgate/` record all row values, unrounded repeat spreads,
legacy-row exceptions, and negative controls. Eight trip counts were raised
to reduce differences of large setup totals and small measured workloads.
The old full-pass wall-time reference (40–100 minutes) was supplied with the
task, not freshly measured; matched legacy controls were run in this tree.
