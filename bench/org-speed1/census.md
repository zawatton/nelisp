# Org parse and agenda census

The untouched base was eb40f7150. Both engines ran a byte-compiled workload
step with one unmeasured warm-up. GNU Emacs 31.1 came from the emacs-31.1 tag
(a360712c9d). NeLisp loaded its baked runtime dump and the verbatim GNU Org
bytecode. The parse workload used 20 TODO headings with a scheduled date,
body text, one subheading and one list item. The agenda workload opened five
generated files with 40 scheduled TODO headings each and ran the day agenda
for 2026-12-08. The workloads checked for 20 top-level parse nodes and 200
agenda entries.

The tables rank NeLisp instrumented self time among the 51 selected
function cells. On entry to another measured function, the probe pauses
the caller's timer. Work in inlined code, other functions, and some
function-cell dispatch remains charged to the active caller. This
instrumentation changes elapsed time substantially, so use the separate
unwrapped timings for end-to-end comparisons. Counts omit inlined calls.
Org source paths below are relative to vendor/emacs-lisp/org and the C
paths refer to the GNU mirror tag.

## Parse

| Rank | Callee and definition | NeLisp self ms | GNU self ms | NeLisp calls | GNU calls |
|---:|---|---:|---:|---:|---:|
| 1 | org-element--parse-elements (org-element.el:5278) | 217.71 | 5.86 | 121 | 121 |
| 2 | org-element-create (org-element-ast.el:723) | 122.91 | 10.58 | 221 | 221 |
| 3 | looking-at (src/search.c:347) | 71.71 | 1.84 | 1,228 | 1,228 |
| 4 | org-element--deferred-resolve-force-rec (org-element-ast.el:625) | 60.83 | 7.06 | 3,981 | 3,981 |
| 5 | org-element--headline-parse-title (org-element.el:1385) | 58.22 | 1.78 | 40 | 40 |
| 6 | org-element-type (org-element-ast.el:216) | 58.03 | 5.15 | 11,636 | 11,636 |
| 7 | re-search-forward (src/search.c:2264) | 57.50 | 1.01 | 320 | 320 |
| 8 | get-text-property (src/textprop.c:593) | 47.63 | 0.39 | 560 | 560 |
| 9 | org-element--property (org-element-ast.el:483) | 44.25 | 3.77 | 963 | 963 |
| 10 | plist-get (src/fns.c:2604) | 42.82 | 4.21 | 9,439 | 8,879 |

## Agenda

| Rank | Callee and definition | NeLisp self ms | GNU self ms | NeLisp calls | GNU calls |
|---:|---|---:|---:|---:|---:|
| 1 | org-element-cache-map (org-element.el:7982) | 608.32 | 117.15 | 10 | 10 |
| 2 | org-agenda-format-item (org-agenda.el:6925) | 404.04 | 9.02 | 200 | 200 |
| 3 | org-agenda-list (org-agenda.el:4383) | 313.11 | 12.44 | 1 | 1 |
| 4 | org-agenda-highlight-todo (org-agenda.el:7446) | 288.26 | 5.48 | 200 | 200 |
| 5 | string-match (src/search.c:442) | 273.56 | 26.50 | 3,050 | 3,054 |
| 6 | org-agenda-align-tags (org-agenda.el:9892) | 230.05 | 5.89 | 1 | 1 |
| 7 | org-element-property-raw (org-element-ast.el:408) | 228.42 | 27.29 | 8,400 | 8,400 |
| 8 | org-element--parse-to (org-element.el:6976) | 186.44 | 9.77 | 1,010 | 1,010 |
| 9 | org-element--cache-find (org-element.el:6233) | 151.97 | 11.91 | 1,210 | 1,210 |
| 10 | org-element-at-point (org-element.el:8483) | 147.02 | 6.74 | 1,810 | 1,810 |

The unwrapped three-step runs averaged 103.8 ms for NeLisp parse and
1,439.5 ms for NeLisp agenda. The corresponding GNU runs averaged 5.3 ms
and 103.1 ms. They were run separately on CPU 3, so these timings are a
local orientation measurement.

| Callee | Parse NeLisp / GNU calls | Agenda NeLisp / GNU calls |
|---|---:|---:|
| org-element--deferred-resolve-force-rec (org-element-ast.el:625) | 3,981 / 3,981 | 0 / 0 |
| org-element--deferred-resolve-rec (org-element-ast.el:633) | 0 / 0 | 0 / 0 |
| throw (src/eval.c:1464) | 4,881 / 4,001 | 2,412 / 1,617 |
| get-text-property (src/textprop.c:593) | 560 / 560 | 8,881 / 3,595 |
| text-properties-at (src/textprop.c:558) | 320 / 320 | 600 / 400 |

The Org deferred value is an org-element-deferred vector
(org-element-ast.el:259). The defsubst resolver and its force helper
(org-element-ast.el:295 and :311) are inlined at these call sites. The
3,981 force-rec callbacks each establish two catch scopes, even when the
property value is already concrete. Callgrind independently counted
4,881 NeLisp throw publications and 4,001 GNU Fthrow calls per parse.

## Native instruction cross-check

Each count covers one completed workload. The NeLisp base used 382.5 million
instructions per parse and 6,164.8 million per agenda. GNU used 46.6
million and 818.2 million, respectively. The timed tables attribute
work to Lisp calls. Callgrind exposes the native operations below
those calls.

| Runtime path | NeLisp self Ir / calls | GNU self Ir / calls |
|---|---:|---:|
| Parse bytecode executor (scripts/nelisp-standalone-build.el:29081 and :31232, GNU src/bytecode.c:481) | 69,242,112 / 35,035 | 21,845,472 / 946 recursive entries |
| Parse throw entry (scripts/nelisp-standalone-build.el:49981, GNU src/eval.c:1464) | 141,549 / 4,881 | 155,139 / 4,001 |
| Agenda regex matcher (scripts/nelisp-standalone-build.el:79115, GNU src/regex-emacs.c:4072) | 764,750,438 / 57,982 | 446,441,888 / 59,100 |
| Agenda property lookup (scripts/nelisp-stdlib-prelude.el:13840 and :13846, GNU src/intervals.c:1712) | 326,276,505 / 153,957 | 20,239,711 / 42,780 |

The lookup row adds the two named NeLisp helpers. Some lookup calls
come from property mutations and interval scans. The native throw
entry counted 2,422 calls in agenda versus 1,617 on GNU. Function-cell
instrumentation counted 2,412 on NeLisp agenda, so use the native entry
count when quantifying all throw dispatches.

## Runtime follow-ups in order

1. Reduce bytecode nonlocal-exit work. The bytecode interpreter is the
   largest native instruction consumer in parse. Its exit path also
   crosses the last legacy tag-view conversions on every mismatched
   catch, including the inner retry catch in the deferred callback.
   Reuse the bytecode word EQ path for catch-tag matching and walk the
   active chain directly. GNU Fthrow uses EQ on each candidate in
   src/eval.c:1464. The base misses positioned-symbol matches when
   symbols-with-pos-enabled is t in both interpreted and compiled code.
2. Reduce call and frame overhead for Org callbacks and AST allocation.
   The next executor, m5_fx_run_body, accounts for 31.3 million self
   instructions per parse. The resolved-subr gateway and activation
   registration contribute another 18.2 million. Profile the existing
   direct tagged-argument path for the cons/vector and property operations
   used by org-element-create. Preserve function-cell, GC, and debugger
   behavior when extending the cases that use it.
3. Reduce buffer and string matching costs. Looking-at ranks third among
   the measured parse callees and string-match ranks fifth in agenda.
   Isolate the recurring search regexps and quantify matcher work and
   buffer or string handoff in the existing search primitives. Optimize
   the confirmed common path and retain narrowing, case tables, and
   match-data behavior.

Text-property reads warrant a separate follow-up. Agenda calls
get-text-property 2.47 times as often on NeLisp. The 238.2 million self instruction
count for the property-list walker identifies an existing primitive
path to tighten. Trace its callers, then use the existing tagged
property-list scan when the comparator is EQ and preserve category,
alias, and default fallback in the owner. GNU handles all three in
src/intervals.c:1712.

## Reproduce the function-cell census

Run from the repository root with a fresh scratch directory and HOME.
Create the persist directory inside the scratch directory. Set
ORG_SPEED_WORKLOAD to parse or agenda. The scripts set the fixtures and
check the workload results. Set ORG_SPEED_N to the number of measured
steps after the warm-up. Unset ORG_SPEED_PROFILE for elapsed timings.

    export ORG_SPEED_DIR="$(mktemp -d)"
    export HOME="$ORG_SPEED_DIR/home" TZ=UTC
    mkdir -p "$HOME" "$ORG_SPEED_DIR/persist"
    export ORG_SPEED_WORKLOAD=parse ORG_SPEED_N=1
    export ORG_SPEED_PROFILE="$PWD/bench/org-speed1/exclusive.el"
    emacs-31.1 -Q --batch -l bench/org-speed1/workloads.el --eval '(org-speed-main)'
    (ulimit -v 8388608
     timeout 120s target/nelisp --cold-load-from build/nemacs-runtime.dump \
       --eval "(progn (nemacs-runtime-dump-reinit)
                      (load \"$PWD/bench/org-speed1/workloads.el\" nil t t)
                      (org-speed-main)
                      (kill-emacs 0))")

The native instruction cross-check runs the same workload without
function-cell instrumentation under Callgrind 3.24.0. Subtract the
capture with ORG_SPEED_N=0 from the positive-count capture and divide
self instructions and call counts by the positive count. The parse
capture used 3 NeLisp and 25 GNU steps. The agenda capture used 1 NeLisp
and 4 GNU steps.

## First change observed

The checked oep step took 381,886,973 instructions on the base and
379,524,101 on the rebuilt candidate, down 0.62% in the focused
Callgrind pair. The counts subtract the zero-step run from the
five-step run. In three alternating runs of ten parses, the median
elapsed time per parse was 106.4 ms on the base and 102.3 ms on the
candidate. Their ranges overlapped.

The new catch-tag parity row differs from GNU on the untouched
dump for positioned symbols with position handling enabled. The rebuilt
candidate matched all five golden output lines. The existing exit,
specpdl, FX opcode, bytecode buffer-scope and bytecode call-return rows
also matched. The candidate agenda still produced all 200 entries.
