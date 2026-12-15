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

## Lane iteration builds

Start a lane with `tools/ai/lane-iter-build.sh --full`. This runs the formal
six-step dynamic-reader, two-pass native-row harvest, metadata gate, and
runtime/terminal dump build. It records content hashes in
`target/lane-iter-state.json`; an arbitrary copied binary is not a reuse seed.
Use the same GNU Emacs 31.1 executable and build environment on later runs.
`NELISP_BUILD_EMACS` accepts one executable path, not a shell command.
The self-gate oracle (`SELFGATE_EMACS`) must support native compilation when
checking the async native-comp fixture against GNU. It can be a separate
GNU 31.1 executable; keep the reader build executable fixed for reuse.

For an ordinary Lisp edit, run:

```sh
tools/ai/lane-iter-build.sh --check
tools/ai/lane-iter-build.sh
tools/ai/lane-selfgate.sh origin/lane/speed-base-r140 --rows ROW...
# Or par plus structural checks, with no Ir measurements:
tools/ai/lane-selfgate.sh origin/lane/speed-base-r140 --quick
```

Iteration builds keep the existing native data, skip steps 2, 4 and 5, and
run both dump bakes. A reader build runs once when a recorded reader input
changed; bake-only provider edits reuse the seed reader. The
reader build still runs when embedded Lisp changed; reusing a binary whose
prelude contains old definitions is unsafe. A no-op reader make now skips
for the dynamic variant too. `FORCE_REBUILD=1` previously made no difference
there: the recipe bypassed the stamp wrapper and always invoked Emacs.
The wrapper covers source trees, generated bytecode, toolchain identity,
build settings and the binary/companion hashes, including `.artifact.cold`.
The dump builder retains its own content-verified checkpoint checks. CI uploads
and mutation baseline restores include the newly validated companion too.
The size gate accepts a content-attributed lane binary when native-row
generation only refreshed an input timestamp; changed source or binary hashes
still fail that attribution.

The iteration driver conservatively accepts edits to existing `.el` files
under `lisp/`, `packages/` and `vendor/`. It refuses compiler/code-generator
providers (including the builder's dependency closure), native-row data,
additions/deletions, bytecode edits, all
`scripts/` changes, other build inputs, altered artifacts and changed build
settings. A refusal lists the inputs requiring `--full`. File symlink edits
are refused; source directory symlinks are unsupported. Unset make dry-run
flags and output/preload overrides (`MAKEFLAGS`, `BUILD_DIR`, `NEMACS_*`,
and similar controls); this driver uses the canonical checkout paths. Final self-gates still prohibit
vendor modifications. A build interrupted by an error never updates its
reuse state. Compiler cold-image variants (`NELISP_STANDALONE_NATIVE_COMPILER_COLD`)
require a full build. The driver serializes concurrent invocations with `flock`.

Full reader builds record loaded libraries and file-content reads through
`tools/ai/lane-reader-inputs.el`. A bake-only edit must be outside that input
set and outside the compiler provider set. The observer excludes the broad compiler-identity and cold-image cache-key
hashes, which hash Lisp trees but embed no definitions. A bake-only iteration retains the seed reader's version
and compiler-identity records; compiler sources must remain unchanged. The
mandatory final full build refreshes those records. Native code generation,
boot prelude and artifact substrate inputs are still observed.

Native rows match the recompiled FX IR, callees and arity, not merely a
function name. Matching native code reads constant operands from the live
record. Native direct-call wrappers also check the live function cell and
record ID before entering an old row; a changed cell or VM record takes
the generic call (`lisp/nelisp-cc-fxir-native.el`). A different IR stays on the FX word VM; this is not necessarily GNU
bytecode. Ordinary source-body edits, including pinned functions, can reuse
existing rows. Use a full build before evaluating performance that depends on
new native code: changed shapes can be slower on the VM until regeneration.
`tools/ai/lane-native-reuse-test.el` changes pinned `string-empty-p`
without regenerating its row: a same-shape constant edit must run native with
the new constant, and a different body must reject the old row and return the
new result on the VM. Run it under GNU, a bare reader, and a baked reader
(using an absolute load path after `nemacs-runtime-dump-reinit`).

Iteration gates always run par, bare boot and the structural checks. Requested
Ir rows keep the usual +0.3% regression limit; iteration does not require a
strict improvement. They write `bench/selfgate/iteration-receipt.txt`, which
is ignored and cannot replace the final receipt. Full gates retain the entire
Ir sweep, Japanese Org scaling and the original target-improvement rule.
Both modes retain their raw evidence directory and record artifact hashes.
A missing or empty par report fails the gate. Failed Ir processes and
non-positive instruction deltas fail too; failure-path Callgrind totals cannot
count as an improvement. Non-windowed rows retain `ir-ROW-N.log` diagnostics.
The asynchronous native-comp
completion row keeps all 39 jobs and both responsiveness checks, with a bounded
360-second completion budget on Cloud (`SELFGATE_ASYNC_COMPLETION_TIMEOUT`,
180–900 seconds). Other par rows keep their 180-second limit. Its outer timeout
includes 30 seconds for startup and reporting. The Dired timestamp fixture uses
distinct timestamps so filesystem enumeration order cannot decide its golden. Full receipts require committed
source files; iteration gates also inspect uncommitted vendor and pin edits.

The Tramp reload row prepares its required bytecode privately before measuring.
The DDSKK entry/search rows require the pinned Debian DDSKK
`17.1+0.20221030-2` sources staged outside the checkout:

```sh
export SELFGATE_DDSKK=/absolute/path/to/staged-ddskk
tools/ai/selfgate/stage-skn.sh /path/to/extracted/usr/share/ddskk
```

Keep that environment variable set for the unfiltered full gate.

A clean checkout needs GNU vendor bytecode used by lazy loads and par rows.
`mk/emacs-lib.mk` now prepares ring, cl-lib, char-fold, ange-ftp and text-mode
alongside its existing lazy bytecode prerequisites. The explicit `par-elc-load`
row compiles Org macros into a private fixture directory. Publishing that
test-only companion into `vendor/` would change lazy Org loads and add parser
overhead; the runtime retains its existing source load. The bundle generator also
stages GNU's canonical `first-change-hook` declaration before buffer hooks can
run during eager macro expansion; the complete C-variable provider retains
its existing order after the C-core units.

Before the final receipt, run `tools/ai/lane-iter-build.sh --full` and the
unfiltered `tools/ai/lane-selfgate.sh BASE_REF [TARGET_ROW...]` on the final
committed tree. The full gate remains mandatory even for tooling-only lanes.
Commit only `bench/selfgate/receipt.txt` as the last commit. Iteration evidence
is never a final receipt.

### Cloud timing reference

Seconds on this Cloud instance, GNU 31.1, four build jobs and an 8 GiB
per-process address-space bound. The initial checkout had no target build
cache. Its step 3 failed with `void-variable first-change-hook`; the table
uses the successful repaired continuation for steps 3–6. This is not a
claim that the untouched base completed the formal build.

| Formal step | Initial run / repaired continuation | Warm full seed |
|---|---:|---:|
| 1 reader | 532.923 | 143.893 |
| 2 boot rows | 8.810 | 8.578 |
| 3 bootstrap dump | 79.909 | 80.690 |
| 4 baked rows | 9.635 | 9.514 |
| 5 metadata | 6.804 | 9.016 |
| 6a final reader | 139.274 | 131.452 |
| 6b final dumps | 148.729 | 132.647 |

The warm full seed took 517.633 seconds wall time (515.790 seconds in the
recorded steps). An unchanged, unforced dynamic reader make took 0.680
seconds and reported a content-stamp hit. The metadata gate printed
`META-FIT yes`. Full per-step records and matched sample comparisons are in
`bench/selfgate/devspeed1-validation.json`.

### Matched lane samples

These serial pairs used the same checkout and toolchain. The package edit
appended a function returning 141 to `packages/emacs-lib-core/src/emacs-os-detect.el`;
the baked image called it directly. The Lisp edit appended a function returning
142 to runtime-loaded `lisp/nelisp-project-profile.el`; GNU and NeLisp both
loaded that library. A comment in `scripts/nemacs-runtime-dump-reinit.el`
was refused by iteration and checked through the full path. All sample edits
were restored.

| Sample | Iteration build (s) | Full build (s) | Full / iteration |
|---|---:|---:|---:|
| `packages/` | 142.001 | 521.502 | 3.67× |
| `lisp/` | 143.398 | 489.688 | 3.41× |
| `scripts/` | refused in 0.362 | 509.774 | full required |

Iteration can require one reader rebuild for embedded inputs; these two
measured paths reuse the reader. Per-step seconds for the matched pairs:

| Step | Package full | Package iteration | Lisp full | Lisp iteration |
|---|---:|---:|---:|---:|
| 1 reader | 155.745 | reused | 141.943 | reused |
| 2 boot rows | 8.310 | skipped | 7.919 | skipped |
| 3 bootstrap dump | 61.508 | skipped | 58.365 | skipped |
| 4 baked rows | 10.659 | skipped | 8.944 | skipped |
| 5 metadata | 8.442 | skipped | 7.818 | skipped |
| 6a reader | 136.347 | skipped | 124.715 | skipped |
| 6b dumps | 138.387 | 139.867 | 137.454 | 141.158 |

Both pairs have identical normalized par output rows, including the three
recorded base failures (461 rows, 458 GNU matches), and identical changed-function
results. `vp` is 1268–1269 Ir/call against the recorded base 1269, within 0.08%;
the GNU 31.1 bytecode reference is 299.9639 Ir/call. Fresh full-build dump hashes
differed, so the paired validation uses behaviour, par and Ir. Both no-op
iterations preserved the runtime and terminal dump hashes. Native row data
stayed byte-identical to the base and metadata remained 2,249,391 bytes.

No-op build times were 6.993 and 6.809 seconds. Each iteration gate
still ran all par rows; its per-run wall times and output hashes are in the JSON.
The final unfiltered gate records its elapsed seconds and all Ir rows in
`bench/selfgate/receipt.txt`. Compare that duration with an iteration gate on
the same artifacts; the iteration receipt remains an intermediate result.

After these measurements, input guards were expanded to cover dump-controller
helpers and the native cache’s declared compiler dependencies. This changes
classification, not the measured build commands; the two sample libraries
remain eligible under the final dependency guard. The broader AI check has
pre-existing inventory and ledger failures, with untouched-base evidence
recorded in the validation JSON.

The matched timings above precede the isolation of the explicit Org bytecode
fixture. Build commands and sample classifications are unchanged; par now
adds one private GNU compilation. Paired parser controls in the validation
JSON show why: globally preparing `org-macs.elc` added 0.365% and 0.774% Ir
to the ASCII/Org parser rows. Keeping its runtime source load reduced those
differences to 0.007% and 0.269%, within the existing 0.3% allowance.
