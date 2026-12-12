# Comment commands on the first 3,000 lines of subr.el

The fixture uses the vendored GNU source in Emacs Lisp mode. The
NeLisp candidate is `3c337c338`, which has the r116 integration
and quoted-line checkpoint reuse. The GNU oracle is Emacs 31.1.
The commands produce the same bytes on both engines. The commented
output SHA-256 is
`bc6bfa3cdabe0ce2a1632f319d58c164fa1c2696e37bb039cf3c183b39ee6181`.
The uncommented output SHA-256 is
`04f742e5880fe21b062a5ab37f39f42fb944cacd26b38305f6f0f9ba153dba23`.

## Commenting

The fresh-process wall run took 3.94 s on NeLisp and 12.85 ms on
GNU. `comment-region-internal`
(`vendor/emacs-lisp/newcomment.el:1133`) makes two line passes with
a blank-line `looking-at` test. In the phase trace both engines
make 6,001 `looking-at` calls. They account for 5.53 s of the
6.77 s traced NeLisp run. The trace attributes 0.30 s to native
insertions, 0.11 s to `move-to-column`, and 0.06 s to
`current-indentation`. It records zero partial parses.

## Uncommenting

The fresh-process wall run took 7.92 s on NeLisp and 266 ms on
GNU. On NeLisp, `comment-search-forward` accounted for 3.96 s of
the 9.67 s traced run. The parser made 3,687 public calls, and the
4,168 actual parser intervals advanced 1,201,025 characters. The
GNU trace made 3,675 public parse calls and advanced 2,461,215
characters through its C parser.

`uncomment-region-default-1` at `vendor/emacs-lisp/newcomment.el:932`
narrows to each comment and invokes `skip-syntax-backward` on
line 964. Despite that narrow bound,
`emacs-syntax-table--skip-syntaxes` at
`packages/emacs-lib-core/src/emacs-syntax-table.el:1494` requests
the full buffer string. After the preceding edit it builds a new
snapshot even for a short scan. Attributed calls to
`nelisp--gb-substring` show 2,654 copies totaling 332,797,003
characters beneath that primitive, compared with 136,503 copied
characters across all other attributed calls in the same run.

A bounded snapshot prototype preserved the output but increased the
400-line Callgrind row from 1,391,243,689 to 2,501,991,010 instructions.
The existing full snapshot also serves the later regexp search.
In an instrumented repeat on the same fixture, the number of
`nlre--re-search-forward-lisp` calls rose from 1 to 342 and
`nlre--match-list` calls rose from 15,431 to 51,784. This ties the
copy reduction to a change in the regexp search path. The production
scanner is unchanged.

## Reproduction

Run the commented and uncommented cases in separate fresh processes
with a scratch HOME and the same CPU affinity. From the repository
root, set `SYNTAX_CENSUS_COMMENT_CASE` to `comment-region` or
`uncomment-region` and load `syntax-entry1-comment-trace.el`. Restore
the ordinary runtime dump and call `nemacs-runtime-dump-reinit`
first on NeLisp. The driver prints inclusive phase times and copy
counts. Measure wall acceptance in separate runs without advice.
