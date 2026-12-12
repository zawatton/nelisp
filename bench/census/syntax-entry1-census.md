# Syntax entry and indentation census on r105

NeLisp `5baa1da7e03c875db726dbdc259444edcc8bffd2` was built with
`make standalone-reader` and baked with `make -f mk/emacs-lib.mk bake-runtime-dump`.
The reader SHA-1 was `124a196e7f0d2ee9201288654839f712745e283a` and the
dump SHA-1 was `dfb6e6eea59a025bcb5ddac7b6640599197cf740`. This is a
local r105 bake. The reference is GNU Emacs 31.1, release
`a360712c9d272d950d8d8255ef74570f7e90b7d9`, with native compilation
disabled for the instruction census.

## Lookup and scan paths

All locations refer to r105 or the GNU release above.

| Operation | NeLisp path | GNU path |
| --- | --- | --- |
| `char-syntax` | A compiled caller executes opcode 122, resolved by `wf_bytecode_buffer_u4c` at `scripts/nelisp-standalone-build.el:25384`. It calls the frozen provider at `scripts/nelisp-stdlib-prelude.el:32658`, then the prelude `char-syntax` at line 18182. That looks in `nelisp--syntax-buffer-tables` and falls back to the standard table. The direct editor definition at `packages/emacs-lib-core/src/emacs-syntax-table.el:909` reads the live buffer-local slot and uses the owned table's native `aref` bridge. | `Fchar_syntax` at `src/syntax.c:1098` uses the current buffer's table directly. |
| `syntax-after` | The Lisp prelude definition at `scripts/nelisp-stdlib-prelude.el:18224` checks the bounds, consults `get-char-property` when enabled, then calls `syntax-table` at `emacs-syntax-table.el:997` and `aref`. Table selection at line 273 checks whether the buffer-local cell is bound and retrieves it by symbol. | The Lisp implementation at `lisp/subr.el:6555` uses `get-char-property` and GNU's `syntax-table` and `aref`. |
| `scan-lists` | The baked prelude entry at line 18623 selects the scan bounds and syntax properties, uses the inherited ASCII descriptor cache at line 5846, then calls the cores `nelisp--cc03-scan-lists-forward` at line 6097 and `nelisp--cc03-scan-lists-backward` at line 6138. | `Fscan_lists` at `src/syntax.c:3044` calls `scan_lists` at line 2655. |
| `scan-sexps` | The baked prelude entry at line 18738 prepares the same table and properties and calls `nelisp--cc03-scan-sexp` at line 6179. Balanced lists use the same cores as `scan-lists`. | `Fscan_sexps` at `src/syntax.c:3072` calls `scan_lists` at line 2655 with the sexp flag. |
| `parse-partial-sexp` | The editor entry at `emacs-syntax-table.el:1039` calls `emacs-syntax-table-parse-partial-sexp` at line 632. It builds a continuation and invokes `emacs-syntax-table--parse-interval` at line 502. The ASCII codes are cached at line 424. | `Fparse_partial_sexp` at `src/syntax.c:3562` calls `scan_sexps_forward` at line 3174. |
| `forward-comment` | `emacs-syntax-table-forward-comment` at `emacs-syntax-table.el:825` calls `nelisp--forward-comment-1` at `scripts/nelisp-stdlib-prelude.el:18767` for forward native-buffer scans. The backward branch at line 853 scans from the accessible beginning on each attempt and reads entries at line 757. | `Fforward_comment` at `src/syntax.c:2431` uses `forw_comment` at line 2307 and `back_comment` at line 695. The backward search begins at the current point. |

GNU's positional scanners use `SYNTAX_ENTRY` at `src/syntax.c:33` and
`syntax_property_entry` at `src/syntax.h:90`. The buffer or text-property
table is resolved with `CHAR_TABLE_REF` at `src/lisp.h:2151`, whose inline
ASCII branch is `CHAR_TABLE_REF_ASCII` at line 2133. GNU updates the
property table at interval boundaries in `src/syntax.c:410`. The
NeLisp owned-table bridge already has its own ASCII entry slots in
`scripts/nelisp-standalone-build.el:40095`. In both systems the vendored
`syntax-ppss` at `lisp/emacs-lisp/syntax.el:606` maintains a last state and
sparse checkpoints per buffer, with edit invalidation at line 544.

## Exclusive instructions

`syntax-entry1-ir.tsv` lists the largest exclusive functions for each
workload. The short scanner fixture contains a list, string, nested
expression, and comment. Single-call totals include the enclosing
byte-compiled step and its buffer selection.

| Workload | GNU Ir per step | NeLisp Ir per step |
| --- | ---: | ---: |
| `char-syntax` with `char-after` | 14,356 | 38,751 |
| `syntax-after` | 13,326 | 61,212 |
| `scan-lists` | 30,106 | 1,927,230 |
| `scan-sexps` | 30,121 | 1,904,685 |
| `parse-partial-sexp` | 31,152 | 427,327 |
| `forward-comment 1` | 17,202 | 330,044 |
| `forward-comment -1` | 19,051 | 1,163,507 |
| Lisp indentation | 7,075,527 | 422,009,596 |

The shared character-to-byte conversion `nl_gb_c2b`
(`lisp/nelisp-cc-fx-call-primitives.el:168`) accounts for 11,954 exclusive
Ir on each random-position lookup row. The prelude's `char-syntax` core
(`nc_4122`) accounts for 679 more. The standalone evaluator
`m5_fx_run_body` accounts for 4,891 on `char-syntax` and 10,996 on
`syntax-after`. The baked partial-parser interval `nc_4252` accounts
for 40,516 on the partial-parse row. GNU's shared `scan_lists` core
accounts for 12,991 and 12,993 exclusive Ir on its list and sexp rows.
Its forward and backward comment cores account for 862 and 1,936 on
the respective comment rows.

## Indentation trace

The 8,000-character Lisp fixture makes 297 partial parse calls on each
runtime, three starting at the accessible beginning. GNU advances
13,971 characters total and NeLisp advances 13,976. Both have a maximum
single advance of 5,584. This path already uses the running state in
`lisp-indent-calc-next` (`vendor/emacs-lisp/emacs-lisp/lisp-mode.el:897`).

NeLisp made 777 public table calls, 1,074 calls to the active table getter,
858 generic char-table reads, 1,342 scanner class lookups, and 371 scanner
flag lookups. The partial parser ran 291 syntax intervals, each with
cached ASCII codes and no per-character call to
`emacs-syntax-table--entry-at`. There were zero backward comment calls.

The Python trace shows two sources of repeated work. On 80 lines GNU
and NeLisp each make 903 partial-parse calls, 898 from the accessible
beginning, spanning 665,690 characters. The quick branch of the GNU
Lisp cache deliberately keeps the previous checkpoint. NeLisp also
rescans from the accessible beginning on every backward comment call.

| Synthetic Python lines | Backward comment calls | Comment-start tests | `--entry-at` calls | Characters parsed |
| ---: | ---: | ---: | ---: | ---: |
| 40 | 36 | 6,626 | 27,406 | 152,210 |
| 80 | 72 | 28,084 | 116,300 | 665,690 |

In the 80-line trace, NeLisp runs 14,502 partial-parser intervals and
119,900 active-table lookups. The trace uses function wrappers in a
separate process from Callgrind. The table reports observed calls.
GNU's inline C lookups have no Lisp call count.

## Behavior differences

At iteration 77, buffer position 9764 in `subr.el` is a newline. The
compiled NeLisp call returns 32 (space). GNU, NeLisp's direct call, and
`syntax-after` report comment end. Among the first occurrences of the
90 distinct characters sampled in 20,000 steps, the compiled path also
differs for punctuation and expression prefixes, starting with the
semicolon at position 1. The compiled provider is still reading the
prelude's table registry after editor mode selection has started using
buffer-local table cells.

Lisp indentation differs on lines 197–199. At position 7581,
GNU's `backward-prefix-chars` moves to the apostrophe at 7580. NeLisp
stays at 7581 because the prelude's motion at line 18328 also reads
the earlier syntax table registry. The first indentation is column 20
instead of 19 and the next two are column 27 instead of 25. GNU's output
is 7,968 bytes and NeLisp's is 7,973 bytes.

## Reproduction

Use a scratch HOME and pin both engines to the same CPU. Load
`bench/census/syntax-entry1-probe.el` and call `syntax-census-run`. Use
`nemacs-runtime-dump-reinit` before loading it under NeLisp. The
`SYNTAX_CENSUS_CASE` and `SYNTAX_CENSUS_N` settings are documented in the
driver. Run Callgrind with `--compress-strings=no --compress-pos=no`
and save profiles as `gnu-ROW-N` and `nelisp-ROW-N`. The report subtracts
the zero-trip profile from the repeated profile and divides by N. Use
`python3 bench/census/syntax-entry1-ir.py PROFILE_DIRECTORY` from the repo
root to regenerate the per-function table. Lisp functions executed in a
shared evaluator have their exclusive Ir charged to that evaluator.

## Follow-up: indentation that changes text

The published lane (`fc6b142f1`) already reuses checkpoints within a
single text snapshot. It still discards every checkpoint on a text edit.
To distinguish editing from repeated lookups in an already-indented
buffer, the synthetic Python fixture contains one continuation per
function that needs six additional spaces. For 192 lines both engines
request 927 partial parses from the accessible beginning. The table
counts characters actually scanned by the NeLisp parser interval, after
the existing snapshot cache has answered each request.

| Python lines | Text tick delta | Same-snapshot cache | Retain unchanged prefix |
| ---: | ---: | ---: | ---: |
| 24 | 24 | 5,253 | 4,053 |
| 48 | 48 | 11,165 | 4,901 |
| 96 | 96 | 33,645 | 6,597 |
| 192 | 192 | 121,229 | 9,989 |
| 384 | 384 | 243,466 | 20,014 |

The prefix-retention column uses a source-loaded implementation on the
same reader and dump. The plain-text snapshots establish which prefix is
unchanged without observing modification hooks. The Lisp fixture still
has just three requests starting at the accessible beginning, so
retaining checkpoints across edits does not address its main cost.

Use `SYNTAX_CENSUS_CASE=python-edits-trace` and set `SYNTAX_CENSUS_N`
to the number of six-line functions. The `--parse-interval` row counts
actual scanned characters. The separate `pind-edit` instruction row
checks the resulting bytes against the GNU 31.1 fixture checksum.

On the original Python fixture with docstrings, the published reader
also rebuilds the backward comment memo during `scan-sexps` after
propertization changes the buffer tick. At 400 lines, 80 backward sexp
calls cause 16 memo rebuilds that scan 66,880 characters in total. The
rebuilds are inside `nelisp--syntax-comment-before`
(`scripts/nelisp-stdlib-prelude.el:6018`). Sharing the existing bounded
backward comment scan eliminates the rebuilds on this trace. Complex
delimiters still take the original memo path. The prototype produced
byte-identical output on the 2,000-line Python fixture and matched GNU
on 1,340 backward sexp probes in Lisp and Python mode.

## Follow-up: stripped Lisp indentation, comments and Python fontification

The GNU 31.1 macro audit loads the core libraries listed in
`test/par-syntax-entry-macro-indent.el` and compares the indentation
property of all 181 macros in the resulting GNU list. The r109 runtime
lost 15 properties. Its output for the stripped 3,000-line `subr.el`
slice was 115,478 bytes. Restoring the properties gives GNU's 115,434
bytes, with the same SHA-256 on GNU's bytecode-only and native-comp builds.

The command traces below use the published r108 syntax reader
(`e6cc5a328`). Both Lisp operations act on the first 3,000 lines of
`vendor/emacs-lisp/subr.el`. The Python replay uses CPython v3.13.1's
`Lib/argparse.py` (101,648 bytes, SHA-256
`a21e8ced677ee3710d7361c39e903819c702668a37f022c0feafb7275f53dead`).

* `comment-region-internal` (`vendor/emacs-lisp/newcomment.el:1133`)
  made 6,001 `looking-at` calls and zero calls to `syntax-ppss` or
  `parse-partial-sexp`. It checks blanks twice while the region is
  narrowed. The reduced 400-line Callgrind run attributed 25.2 million
  exclusive instructions to `nlre--match-atom1` and 15.7 million to
  `nlre--match-list` (`lisp/nelisp-stdlib-regexp.el:2431` and `:2524`).
* `uncomment-region-default-1` (`vendor/emacs-lisp/newcomment.el:932`)
  made 2,654 calls to `comment-search-forward` and the same number
  to `forward-comment`. The parser advanced through 3,183,489
  characters in its interval loop. Of 3,687 public partial parse calls,
  37 started at the accessible beginning. Traced gap-substring calls
  returned 332,931,458 characters during the edits.
* Five 1,500-character fontification chunks made 829 partial parses.
  The parser's interval loop advanced 354,391 characters and the
  `syntax-ppss` trace recorded 704 calls. On the 18,000-character
  profile fixture, `nlre--match-list` used 1.42 billion exclusive
  instructions and `m5_fx_run_body` used 0.90 billion. The full
  fixture had the same 335 face spans in GNU and NeLisp.

The five additional instruction rows use 400 Lisp lines and a smaller
generated Python file with classes, docstrings, comments and f-strings.
They cover left-aligned indentation, commenting, uncommenting, spaced
fontification and a cold `syntax-ppss` independently. Uncommenting is
prepared before the measured byte-compiled step.

The cold Python row prepares an unparsed buffer and collects fixture
allocations before measuring `syntax-ppss`. The initial version also
measured mode activation and insertion. That combined step used 211.0
million instructions on untouched r109 and 420.8 million on the first
scanner candidate. Tracing the isolated command showed 32,404 characters
advanced on each runtime before the small-buffer cache change. That
change reduced the trace to 6,164 characters on the same fixture.

## Follow-up: comment and fontification costs, and scanner Ir per character

The following measurements use the published `d38a4686d` runtime and
GNU Emacs 31.1. The comment fixture is the original first 3,000 lines
of `subr.el`. Timing wrappers add dispatch overhead, so compare the
subtotals within each run. Nested totals overlap.

| Comment path | Calls | NeLisp seconds | GNU seconds |
| --- | ---: | ---: | ---: |
| Full traced command | 1 | 4.596 | 0.0630 |
| `comment-region-internal` | 1 | 4.576 | 0.0629 |
| `looking-at` | 6,001 | 3.949 | 0.0187 |
| `nlre--window-search` | 6,002 | 3.696 | — |
| `nlre--match-at` | 24,107 | 1.309 | — |
| `move-to-column` | 2,654 | 0.082 | 0.0034 |
| `current-indentation` | 2,654 | 0.039 | 0.0018 |
| `comment-normalize-vars` | 1 | 0.0008 | 0.000008 |

`comment-region-internal` checks `[ \t]*$` in both passes over the
narrowed region (`vendor/emacs-lisp/newcomment.el:1180` and `:1210`).
`nlre--nat-looking-at-program` declines the large narrowed subject
(`lisp/nelisp-stdlib-regexp.el:3930`). The Lisp fallback widens its window
after a miss (`:4586`), invoking the matcher four times per check on
average. GNU `looking_at_1` sends both visible gap segments directly to
`re_match_2` (`src/search.c:264`, `:293–320`). A diagnostic confined to the
blank-line check reduced the command to 0.602 s with the same output
SHA-256 (`bc6bfa3cdabe0ce2a1632f319d58c164fa1c2696e37bb039cf3c183b39ee6181`).
On the 400-line fixture it removed 612.7 million Ir from 931.9 million
Ir, including both matching and discarded windows. The diagnostic
preserves the output bytes for this fixture and serves as a measurement
of the matcher cost. The relevant paths belong to regexp-parity1.

For the inner loops, `lists-long` and `partial-long` in
`syntax-entry1-probe.el` scan the same balanced expression from its
first character through its end, with a gap near the middle. The
`SYNTAX_CENSUS_UTF8` variant includes multibyte atoms, strings and
comments. Both results agree between runtimes. Callgrind subtracts the
zero-step run from ten byte-compiled calls. The denominator is ten scans
of 35,002 ASCII or 20,302 multibyte-fixture characters. `partial-long`
uses an unreachable target depth so every call advances through the
entire expression independently of the checkpoint cache.

| Scanner | Text | GNU Ir/char | NeLisp Ir/char |
| --- | --- | ---: | ---: |
| `scan-lists` | ASCII | 175 | 5,683 |
| `scan-lists` | Multibyte | 289 | 16,665 |
| `parse-partial-sexp` | ASCII | 203 | 1,177 |
| `parse-partial-sexp` | Multibyte | 331 | 10,799 |

GNU fetches each character by byte position and reads its syntax
descriptor in `scan_lists` (`src/syntax.c:2655`, loop at `:2684`) and
`scan_sexps_forward` (`:3174`). On NeLisp, the multibyte list run spends
146.8 million exclusive Ir in `nelisp--pps-advance`, 132.3 million in
`nelisp--syntax-class`, and 131.7 million in
`nelisp--cc03-scan-lists-forward` (`scripts/nelisp-stdlib-prelude.el:18644`,
`:6011`, and `:6205`). The same profile spends 66.9 million Ir just
locating multibyte offsets in `nl_str_aref_byte_off`
(`scripts/nelisp-standalone-build.el:36257`). Character access and table
dispatch also run in their callers. `emacs-syntax-table--parse-interval`
and `emacs-syntax-table--parse-ascii-run` read characters by index from a
string or an extracted page (`packages/emacs-lib-core/src/emacs-syntax-table.el:525`
and `:510`). On the published full stripped 3,000-line indent run the
parser advanced 1,299,703 characters for 2,036 indented lines, about
638 per line. The 8,000-character fixture advanced 13,943 characters.

| Five Python fontification chunks | NeLisp seconds | GNU seconds |
| --- | ---: | ---: |
| Full traced command | 2.412 | 0.0419 |
| Syntactic fontification | 0.412 | 0.0278 |
| Keyword fontification | 1.995 | 0.0140 |
| Unfontification | 0.001 | <0.001 |

The same CPython fixture used in the previous census makes 696 calls
to `re-search-forward` on each runtime. They took 1.897 s on NeLisp and
0.012 s on GNU across all fontification phases. The syntactic phase
includes most of the 704 NeLisp `syntax-ppss` calls, which took 0.237 s
total, including 0.219 s across 829 `parse-partial-sexp` calls. The
phase split is between `font-lock-fontify-syntactically-region` and
`font-lock-fontify-keywords-region`, both invoked by
`font-lock-default-fontify-region` in `vendor/emacs-lisp/font-lock.el`.

### Fast-path state controls

`test/par-syntax-fast-path-state.el` alternates two buffers with
different local syntax tables and case-fold settings. It records the
full match data, including holes for unmatched groups and marker
ownership, around repeated scans. It also mutates a cached non-ASCII
descriptor through its live cons and then replaces the entry in the
parent table. GNU Emacs 31.1's bytecode-only and native-comp builds
produce the same 31 rows.

Three independent fault injections against `d38a4686d` each finish the
test and produce different rows from GNU. Forcing
`emacs-syntax-table--parse-descriptors-unchanged-p` to return true keeps
the word checkpoint after the descriptor changes to comment start.
Returning the first vector from `nelisp--syntax-scan-ascii` in both
buffers moves the sensitive buffer's list and sexp endpoints to 232
instead of 231. Retaining the first successful search's registers
loses the alternate group's positions and reports markers from the
folded buffer in the sensitive buffer.

### Forward plain comments

The 400-line uncomment gate made 342 calls to
`nelisp--forward-comment-1` at `scripts/nelisp-stdlib-prelude.el:18939`.
The ASCII run path advanced 15,033 characters in 447 batches after
it entered an ordinary comment. Untouched r116 measured
1,353,071,218 instructions on this row. The r116 quote-checkpoint
candidate measured 1,371,430,286, and adding the ASCII run brought
it to 1,367,083,586.

The run is bounded by the active syntax-property interval. A GNU
31.1 golden covers a changed table, a replacement table, a non-ASCII
comment end, a property supplying an earlier comment end, and
preservation of the match data. The bytecode-only and native-comp
builds produced the same output. Returning the pre-change ASCII
entries in the baked NeLisp candidate let the run pass the new
comment end at position 192 and continue to the newline.

### Syntax properties during comment-stop scans

`comment-search-forward` at `vendor/emacs-lisp/newcomment.el:485`
calls `parse-partial-sexp` with COMMENTSTOP. The 400-line uncomment
fixture makes 342 of these requests. The parser checks for syntax
properties before the first interval and again when the propertizer
advances. That gives 684 calls to `nelisp-syntax-table-properties-p`
inside the requests. Reading the properties in the intervals visited
brings the count to 342 because the propertizer still refreshes its
lookup state. COMMENTSTOP scans bypass the parser checkpoint cache.

The GNU 31.1 golden covers a narrowed buffer, a property introducing
an earlier comment start, a silent property removal, a replacement
syntax table, and the full match data. Disabling the local property
lookup caused the parser to stop at the later literal semicolon.
The baked uncomment row dropped from 1,366,726,801 instructions
with the snapshot and forward-comment changes to 1,352,490,298.
Untouched r116 measured 1,353,071,218 on the same row.
