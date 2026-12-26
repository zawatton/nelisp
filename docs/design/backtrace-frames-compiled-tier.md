# Special-form frames under the compiled tier

## What GNU records

`eval_sub` records a frame for every form it evaluates whose head is a function,
a special form or a macro.  For special forms and macros the frame is
"unevaluated" (EVALD nil, the argument forms).  Byte code records only calls.
Measured with `mapbacktrace` inside a `while`, `if`, `setq` nest:

    interpreted   ((form let) (form setq) (form if) (form while) (form let) (call f))
    byte-compiled ((form let) (call f))          ; the outer `let' is the caller's

So a function which GNU loads from source shows special-form frames.

## What NeLisp does

A function is compiled for the word VM on its first call (a body with a loop) or
after a countdown.  The compiled code pushes call records only, as GNU byte code
does, although GNU would still be interpreting the function.

All 9 tests of `backtrace-tests.el` pass with `NELISP_FX_DISABLE=1` and all 9
fail with the tier on (same binary and dump).  The interpreter's frames are
therefore already right; only the tier switch differs.

## Cost, measured

Local wall-clock times (4-core Xeon VM, `float-time` around 200 runs, two
rounds each); the owner's machine decides.

| body | VM | interpreter |
|---|---|---|
| 1000 turns of `while`, `if`, 2 `setq` | 79, 85 us | 408, 410 us |
| 1000 turns calling a one-line function | 120, 125 us | 1054, 1049 us |
| `dotimes` of 2 | 0.53, 0.54 us | 4.4, 4.3 us |

Turning the tier off costs 5 to 9 times, so it is not a fix.

The difference of the first two rows, about 42 ns per turn, is one call with its
record.  A special-form record is smaller than a call (no argument vector, no
apply), but its cost has not been measured: it needs a prototype in the VM.
The first loop above would push about 3 records per turn (`if`, two `setq`),
against about 80 ns of work per turn.

## Designs

A. **Keep reflective functions interpreted.**  When a body is noted for
   compilation, refuse it if it names `backtrace-frames`, `backtrace-get-frames`,
   `backtrace-frame`, `mapbacktrace` or `backtrace` in operator position (the
   walk which already looks for loops, `nelisp--fx-loopy-p`, can answer both).
   Cost per call of every other function: none.  Cost of a refused function:
   the factor above, for functions which walk the stack and are rarely hot.
   Covers `backtrace-tests--setup-buffer`, hence the 9 tests.  Does not cover a
   debugger or an error handler which walks the stack from a frame above a
   compiled function: its `setq`/`let` frames stay missing.

B. **Record special forms in the VM.**  The compiler emits a push and a pop
   around each special form, carrying the source form.  Full GNU behaviour.
   Cost on every compiled function, plus the source forms kept alive per code
   object; the pop must also run on non-local exit.  Not justified by the
   tests alone.

C. **Deoptimise on demand.**  `backtrace-frames` cannot reconstruct the frames
   afterwards: the VM keeps no map from its pc to source forms.

Recommendation: A, with a row comparing `mapbacktrace` output of a looping
function with GNU.  B only if a real program needs frames of a function which
does not reflect on the stack itself.  Nothing in the evaluator was changed.
