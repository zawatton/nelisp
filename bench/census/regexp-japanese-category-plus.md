# Japanese category runs in buffer searches

Measured on the released regexp branch at `11996b8c4`, using the frozen
runtime built from `2081ece03` and the bytecode-only GNU Emacs 31.1. The
fixture repeats `selfgate-rjp-prose` 210 times. A byte-compiled step finds
3,150 `\cj+` matches in 557,550 bytes and ends with registers
`(187892 187950)`. All measurements are Callgrind N=1 minus N=0 instruction
counts. Both processes construct the buffer and byte-compile the step,
so the subtraction removes fixture setup and the initial runtime load.

| Engine | Instructions per pass | Instructions per match |
| --- | ---: | ---: |
| NeLisp | 2,265,347,979 | 719,158 |
| GNU Emacs 31.1 | 135,178,251 | 42,914 |

NeLisp's plain and class native buffer program lookups decline `\cj+`.
`nlre--re-search-forward-lisp` in `lisp/nelisp-stdlib-regexp.el:4926`
checks the bound, then takes `nlre--category-buffer-plus-cached` at
`lisp/nelisp-stdlib-regexp.el:4815` over long remaining spans. The latter
reuses a string snapshot and caches category set objects by character.
It still tests the applicable bit for every character. The final short
span uses `nlre--category-buffer-plus` at line 4790.

A separate warmed replay recorded the following instruction differences.
It supplied GNU's exact start positions to bypass the search for the
first member, then also supplied the end positions to bypass the run
scan. To measure publication it kept both positions and omitted only
publication on the long route. The tail, buffers, point changes and
match count remained in the probes. The pure driver probe ran the same
byte-compiled counting loop without calling the search entry point.
These are estimates from paired probes whose setup differs from the
cold production entry above.

| Portion of the warmed search | Instructions per match |
| --- | ---: |
| Find the first member of the run | 4,626 |
| Test membership through the rest of the run | 402,422 |
| Publish the match registers | 4,028 |
| Search entry, point movement and the remaining short-span scan | 88,859 |
| Byte-compiled counting loop | 324 |

The full warmed probe cost 499,068 Ir per match. The category run scan
accounted for about 81% of that total. The fixture has 184,800 matched
characters and only 3,149 characters between the matches, so the first
member search has little work compared with the run itself.

The production profile's leading exclusive NeLisp costs were
`wf_bytecode_w_fast_run` (229.88M Ir,
`scripts/nelisp-standalone-build.el:28984`), `nl_alloc_symbol_cached`
(136.46M Ir, `lisp/nelisp-cc-nlstr-direct-ops.el:706`),
`nl_string_read64` (121.32M Ir, `lisp/nelisp-cc-string-blocks.el:202`),
`wf_bytecode_vector_primitive` (70.61M Ir,
`scripts/nelisp-standalone-build.el:25038`) and `bf_aref_checked_w`
(69.49M Ir, `scripts/nelisp-standalone-build.el:39039`).
`bf_aref_checked_w` made 191,100 more calls to `nl_bv_bit_get`
(`lisp/nelisp-cc-nlboolvector-alloc.el:118`) than the N=0 process.

GNU spends most of its instructions inside the category lookup and the
matching loop. Its `sub_char_table_ref` and `char_table_ref` bodies
(`src/chartab.c:211,226`) take 77.10M exclusive Ir with inline locations
included. `char_category_set` (`src/category.c:280`) takes 16.02M Ir,
`re_match_2_internal` (`src/regex-emacs.c:4421`) takes 16.71M Ir, and
`compile_pattern` (`src/search.c:219`) takes 2.36M Ir. The largest
`re_search_2` location (`src/regex-emacs.c:3328`) accounts for 0.60M Ir.
