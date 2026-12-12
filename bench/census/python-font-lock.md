# Python font-lock on r126

The two assignment matchers account for 80.9% of the profiled window.
GNU and NeLisp invoke every keyword the same number of times. In particular,
three calls to the multiple-assignment matcher cost more than all 43 calls
to the single-assignment matcher. Neither runtime enters jit-lock in batch.

## Workload

The self-gate rows visit an unmodified CPython 3.13 argparse.py (102,058
bytes, SHA256 536e65df75b5dae9d11d0fec05cb1faee86b41cf9fba4e7f2c3f54dbd7405488,
from Debian's /usr/lib/python3.13, license alongside the fixture).
Each process opens the file before the measured window. pyfl ends at the
beginning of line 201, pyfs at position 1501. Both check face properties
after the window. No user configuration or file-local code is used.

## Keyword census

Base 5c981d282, Linux x86-64, static reader 57561fed, GNU Emacs 31.1,
Valgrind 3.24. The unadvised windows were 13,041,983,419 and 2,556,744,083
Ir. The following separate run includes advice overhead. A boundary on
the first call of each matcher charges its searches, highlights and
anchored subsearches through the start of the next keyword. The first
interval includes defaults, unfontification, syntax and wrapper setup.
The final one includes cleanup. Shares use the sum of these intervals.

| Keyword in Python decoration order | NL calls | GNU calls | NL Ir | Share |
|---|---:|---:|---:|---:|
| Before first keyword | 1 | 1 | 1,103,587,802 | 8.39% |
| python--font-lock-f-strings | 1 | 1 | 22,583,664 | 0.17% |
| def | 8 | 8 | 285,043,530 | 2.17% |
| class | 7 | 7 | 282,538,969 | 2.15% |
| Keywords | 125 | 125 | 414,387,664 | 3.15% |
| Builtins and special attributes | 32 | 32 | 27,175,565 | 0.21% |
| Constants | 5 | 5 | 4,893,346 | 0.04% |
| Decorators | 1 | 1 | 29,287,182 | 0.22% |
| Exceptions | 3 | 3 | 27,845,762 | 0.21% |
| Assignment matcher, single | 43 | 43 | 4,969,824,261 | 37.78% |
| Assignment matcher, multiple | 3 | 3 | 5,666,363,662 | 43.08% |
| Assignment matcher, bracketed | 1 | 1 | 259,802,801 | 1.98% |
| Operators | 149 | 149 | 17,089,529 | 0.13% |
| Bytes escape matcher | 1 | 1 | 14,574,227 | 0.11% |
| String escape matcher | 1 | 1 | 29,322,101 | 0.22% |

## Advice counters

| Function | NL | GNU |
|---|---:|---:|
| font-lock-fontify-region | 1 | 1 |
| font-lock-fontify-syntactically-region | 1 | 1 |
| jit-lock-function / jit-lock-fontify-now | 0 / 0 | 0 / 0 |
| syntax-propertize | 571 | 570 |
| syntax-ppss | 570 | 568 |
| parse-partial-sexp | 675 | 673 |
| python-syntax-context | 373 | 0 |
| re-search-forward | 515 | 514 |
| match-data / set-match-data | 110 / 110 | 45 / 45 |
| put-text-property | 227 | 225 |
| add-face-text-property / add-text-properties | 0 / 0 | 0 / 0 |

These count calls visible to advice. GNU's python-syntax--context-compiler-macro
expands constant context tests. Loading a GNU-compiled python.elc in the
base NeLisp process also gives zero context calls, with unchanged syntax-ppss
counts and 64 visible save/restore pairs. The extra calls therefore do not
represent 373 additional parses. Macro expansion and bytecode opcodes can
bypass advice. The counters include saves performed by instrumentation.
A separate timed advice run spent 4.96 of 5.99 seconds inside re-search-forward,
0.36 s inside syntax-ppss, and 0.043 s in put-text-property. These inclusive
times overlap and include profiling overhead.

The activation profile (including file open) counted 1,239,137 calls to
nlre--match-list, 224,203 to nlre--posix-class-p and 223,880 to
nlre--posix-match-p. The unadvised Callgrind window charged 12.16% self Ir
to nc_4705 (nlre--match-list), 7.57% to wf_bytecode_w_fast_run, 3.52%
to wf_bytecode_execute_frame and 3.48% to wf_bytecode_w_eqw.
For the regexp lane, examine failed candidate retries in the comma-separated
target repetition and repeated POSIX membership tests. A candidate filter
must preserve capture numbering and the first valid start across whitespace
and newlines. The native class path checks for syntax propertization, so
bypassing that check unconditionally would risk incorrect matches.

## Reproduction

From the repository root, use a fresh HOME and a baked runtime.
Run GNU with the same advice file. The PCF client dumps at each MARK,
so numerically ordered parts 3 through 17 supply the table above.

```sh
ulimit -v 8388608
emacs -Q --batch -l bench/census/python-font-lock.el
export PCF_INTERVALS="$PWD/bench/census/python-font-lock.el"
setup=$(mktemp --suffix=.el)
echo '(setq gc-cons-threshold most-positive-fixnum)' > "$setup"
export PCF_SETUP="$setup"
taskset -c 0 valgrind --tool=callgrind --instr-atstart=no \
  --callgrind-out-file=/tmp/python-grind target/nelisp \
  --cold-load-from build/nemacs-runtime.dump \
  --eval "(progn (nemacs-runtime-dump-reinit) (load \"$PWD/tools/ai/word-heap-frames-ir-probe.el\" nil t t))" </dev/null
```

## Compiler selection and gate rows

The gate needs a dynamically linked reader for native loading. The r126
dynamic control (f537b44b) and candidate (fbe8d739) used
`NELISP_READER_DYNAMIC=1 make standalone-reader` and
`make -f mk/emacs-lib.mk bake-runtime-dump`. The rows below use those
binaries, the same file and unadvised PCF windows. Times are medians of
three alternating fresh-process pairs pinned to CPU 0, timed only between
the PCF boundaries. GNU ran with -Q --batch.

| Row | Base Ir | Candidate Ir | Change | Base ms / paired GNU ms | Candidate ms / paired GNU ms |
|---|---:|---:|---:|---:|---:|
| pyfl | 13,042,750,334 | 12,413,464,808 | -4.82% | 2343.01 / 15.76 | 2246.46 / 16.14 |
| pyfs | 2,556,017,123 | 2,442,270,101 | -4.45% | 431.98 / 3.18 | 408.62 / 2.99 |

The change selects five existing Lisp definitions for native compilation.
Their definitions and the regexp engine are unchanged. The activation
profile confirmed native execution of all five. To regenerate, use the
five names added to compall2-pin.txt as COMPALL_REFRESH with compall-gen.el
and the existing table as COMPALL_OUT. The offline compall2-unit check
reported META-FIT yes (2,011,913 / 2,261,797). No old row body changed.
No public behavior change was intended or observed in this workload. The
415 consecutive face spans including nil runs through position 6561
matched GNU before and after. No new semantic golden is claimed.

For a negative control, temporary copies of both fixtures ran
`(dotimes (_ 10000) (goto-char 1))` before the end request on r126.
The gate's target comparison rejected both (13,055,054,517 and
2,571,025,524 Ir). A repeated unmodified base can vary slightly below
its own baseline, so equality alone is an unreliable negative control.

The 50% goal remains unmet. The compiler change reduces cost per call
without reducing the 1,239,137 match-list calls. Even removing the entire
pre-keyword interval would save only 8.4% of the instrumented run.
