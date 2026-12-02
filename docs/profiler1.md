# Profile a NeLisp workload

Use a Linux standalone runtime built with the two-pass procedure in
`tools/ai/compall-gen.el`. Point the runtime at the baked dump for package
workloads.

```sh
python3 tools/dev/nelisp-profiler.py run init-profile.txt -- \
  target/nelisp-dynamic --cold-load-from build/nemacs-runtime.dump \
  --eval '(nemacs-runtime-dump-reinit)' --load /path/to/workload.el
```

The driver reads `NELISP_PROFILE` before it runs the evaluator or reinitializes
the dump. Its value is the path for a binary counter snapshot written on normal
exit or `kill-emacs`. The command above sets it to a temporary path and renders
the snapshot to `init-profile.txt` and `init-profile.txt.tsv`. Use
`python3 tools/dev/nelisp-profiler.py render snapshot report.txt` to render an
existing snapshot. The program must be able to write the snapshot path.

For an explicit region:

```elisp
(load "/path/to/nelisp/lisp/nelisp-profiler.el" nil t t)
(nelisp-profiler-start)
(unwind-protect
    (run-my-workload)
  (nelisp-profiler-stop))
(nelisp-profiler-report "/tmp/region-profile.txt")
```

The report shows up to 200 functions by self time, 200 by inclusive time and
300 caller–callee edges by inclusive time. The TSV contains every recorded
function and edge. Function rows include self time by engine and a dominant
engine. Native row availability comes from the generated row catalog adjacent
to the renderer. Use the renderer from the same build tree.

The runtime uses a monotonic wall clock. Inclusive time sums an activation's
self time and its children's inclusive times. Recursive invocations each
contribute their own inclusive time. Allocation and GC that run inside an
activation contribute to that activation's self time. Work outside recorded
activations contributes to session wall time. The clock brackets name lookup
and counter updates so their measured time stays out of function totals. The
report includes that measured overhead, which excludes the outer clock and
hook instructions. Each measured segment is adjusted by the minimum of 128
empty clock intervals measured at session start.

This implementation uses the main evaluator's activation records, including
special forms. During tree evaluation the operator's record can already be
active while the evaluator computes its arguments. In that case the operator
is the recorded caller of the argument expressions. Calls with
no usable operator name share the `[unattributed]` row. Inlined operations
without an activation contribute to the enclosing function. Tier labels
describe the last engine recorded for an activation, so a compound dispatch or
fallback can affect its classification. The runtime writes drop counts if the
fixed tables run out of space. A nonzero count of recovered activations means
some exit boundaries were inferred. Their inclusive timings are approximate.
Recording is disabled by default. The disabled
path checks the active evaluator pointer at the instrumented boundaries.

See [validation results](profiler1-validation.md) for the measured overhead and Org profiles.
