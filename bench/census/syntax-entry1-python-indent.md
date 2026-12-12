# Python indentation on r116

The trace indents the first 1,500 lines of CPython v3.13.1
[`Lib/argparse.py`](https://raw.githubusercontent.com/python/cpython/v3.13.1/Lib/argparse.py).
The complete input has SHA-256
`a21e8ced677ee3710d7361c39e903819c702668a37f022c0feafb7275f53dead`.
The compared NeLisp builds are untouched r116 (`4191d369e`) and the
r116 syntax lane (`d73bb9b64`). GNU is Emacs 31.1 with native compilation
disabled. All three produce the same 53,374 bytes with SHA-256
`3ea7620964d68800aae908a6c72ebc43fc604c3c47dc063e02a59e613edbae33`.

| Counter | Untouched r116 | r116 syntax lane | GNU 31.1 |
| --- | ---: | ---: | ---: |
| `syntax-ppss` calls | 14,706 | 14,706 | 14,709 |
| `parse-partial-sexp` calls | 14,706 | 14,706 | 14,710 |
| Median / mean / p95 parse calls per line | 1 / 9.8 / 82 | 1 / 9.8 / 82 | 1 / 9.8 / 82 |
| Parse requests starting at point-min | 2,578 | 2,578 | 2,579 |
| Total parse request span | 12,864,460 | 12,864,460 | 12,231,339 |
| Actual parser characters advanced | 12,864,460 | 570,657 | 12,231,339 |
| Median / mean / p95 characters advanced per line | 1,413 / 8,576 / 30,256 | 44 / 380 / 2,043 | 1,390 / 8,154 / 30,265 |
| `syntax-ppss-flush-cache` calls | 152 | 152 | 102 |
| Flush calls inside `syntax-propertize` | 112 | 112 | 62 |
| Backward `forward-comment` calls | 1,077 | 1,077 | 1,077 |

The lane's internal parse checkpoints handle the same request spans as
untouched r116 while advancing 95.6% fewer characters. Most parse requests
start from a later position supplied by the Lisp cache. In
`vendor/emacs-lisp/emacs-lisp/syntax.el:606`, `syntax-ppss` selects
the per-buffer wide or narrow cache and its last entry via
`syntax-ppss--data` (line 595). The short-distance path at line 622
can continue from an earlier cached state without replacing that state.
This accounts for repeated requests within a block on both engines.
For example, line 159 requests 190,851 characters on both NeLisp builds.
The lane advances 9,656 of those. It handles the same flush sequence as
untouched r116. The Python indentation loop at
`vendor/emacs-lisp/progmodes/python.el:1991` drives all three traces.

There is another full-prefix scan in backward comment motion.
`python-util-forward-comment` at
`vendor/emacs-lisp/progmodes/python.el:6816` uses a count of -99999.
On r116, `emacs-syntax-table-forward-comment` uses `cursor lo` and
loops to `right` at
`packages/emacs-lib-core/src/emacs-syntax-table.el:860–867`, reading
`emacs-syntax-table--entry-at` to test each candidate. The 1,077 calls
begin a combined 23.6 million characters from point-min. On the lane,
`emacs-syntax-table--backward-comment-1` in the same file starts near
point and scans backward. The trace records zero calls to
`emacs-syntax-table--backward-comment-complex`.

The lane still restarts one forward comment memo.
`emacs-syntax-table--line-comment-before` at line 1092 uses
`nelisp--syntax-comment-before` in
`scripts/nelisp-stdlib-prelude.el:6126` when the candidate line has
ambiguous quotes. Its memo invalidation at line 6174 keys on the text
identity and syntax-property tick. Indentation triggers four memo
rebuilds, on lines 143, 430, 535 and 1442. These advance 4,937,
15,538, 19,996 and 51,041 characters, or 91,512 in total, on top of
the 570,657 counted in the parser. The longest memo traversal starts
at point-min and reaches line 1442.

## Reproduction

Set `SYNTAX_CENSUS_FIXTURE` to the complete public fixture. Start
from the repository root with a scratch HOME. Load
`bench/census/syntax-entry1-python-trace.el` in a fresh GNU 31.1
`-Q --batch` process. For NeLisp, load the same file after restoring
the runtime dump and calling `nemacs-runtime-dump-reinit`. The
script instruments a byte-compiled copy of the vendored loop in the
trace process, then emits call and position events grouped by
indentation iteration. It records each native NeLisp parse interval,
including actual advances after checkpoint reuse. For GNU the C
primitive's point movement gives the advance for these calls.

Run `python3 bench/census/syntax-entry1-python-trace.py TRACE` for each
NeLisp trace and add `--gnu` for GNU. Standard output is a per-line
TSV. Standard error gives totals and the output hash. Capture elapsed
time in separate processes with advice disabled.

### Wall time

For an elapsed-time run, load `bench/census/syntax-entry1-python-wall.el`
in a fresh process on the same CPU and with a scratch HOME. Set
`SYNTAX_CENSUS_WALL_CASE` to `indent`, `ppss-max`, `ppss-20`, or
`fontify-jp`. The Python rows use `SYNTAX_CENSUS_FIXTURE`. Indentation
uses the first 1,500 lines, and the cold parse rows use the full file.
The fontification row uses the driver's generated Japanese Emacs Lisp
fixture. The driver prints elapsed seconds, the text digest, and
either the parse state or a digest of the face intervals. The intervals
are collected after the timer stops.

### Short scans in small buffers

The stripped 400-line `subr.el` gate fixture begins with 14,669
characters. After an edit the parser can read a small region or
supply the whole-buffer snapshot used by subsequent searches.
In an instrumented run, supplying the snapshot for buffers up to
32,768 characters reduced calls to `nlre--re-search-forward-lisp`
from 181 to 1 and calls to `nlre--match-list` from 6,931 to 1,206.

The baked stripped-indent row measured 2,071,607,754 instructions
with the original 4,096-character cutoff and 1,854,346,399 with the
larger cutoff. Untouched r116 measured 2,031,008,561. The revised
paging golden still reaches delimiters across pages in larger
buffers. A separate golden compares all match-data slots under
both case-fold settings and after editing the text. Forcing the
pre-edit snapshot to carry the new version made the after-edit
search return the second capture group where GNU returns the first.

Expanding the cutoff only for comment-stop parse requests changed
stripped indentation by less than 0.01% in the same bytecode experiment.
The baked 8,000-character `ind` row moved from 374,154,906 with
the quoted-comment change to 389,273,849 with the broader cutoff.
Untouched r116 measured 417,721,027 instructions on that row.
