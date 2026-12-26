# cxspeed5 handoff

## Progress

- Speed census: 0 measured, 0 equal, 0 fixed, 40 operation groups left. The groups are 24 combinations of all-completions/try-completion/test-completion across lists, alists, obarrays, and hash tables at 100 and 20,000 entries; 5 completion styles; 3 completing-read table shapes; minibuffer-complete; completion-at-point; dabbrev-expand; hippie-expand; abbrev-expand; sort by length; sort by history; read-file-name-internal. Required short/long/multibyte and buffer-size shapes are also outstanding.
- Correctness comparisons: 9 rows / 217 data rows compared; 8 rows match and one row differs (`par-sort-predicate`, 2/137 outputs differ). Matching rows: `par-completion-styles` (14), `par-completion-list-dispatch` (1), `par-completion-empty-cells` (5), `par-completion-file-table` (6), `par-completion-ignore-case` (7), `par-completion-prefix-scan` (2), `par-file-completion-batches` (2), `par-sort-walk` (43).
- Fixes: 0. The two `par-sort-predicate` differences are in the compiled predicate output; the source includes multibyte strings and `string<`/`string>` cases. This is an observed compatibility mismatch, not a measured speed difference, and remains unfixed.

## Blocker and next step

`tools/ai/native-profile.py` was attempted more than twice. It exits because neither `valgrind` nor `perf` exists in the environment. An `apt-get download valgrind` attempt also failed because the configured package indexes have no candidate; this account is uid 1000 and cannot install system packages. GNU Emacs 31.1 and `target/nelisp` are present, but no allowed instruction-count backend is available. Do not infer a performance fix without the required profile evidence.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

Next: first provision `perf` or `valgrind` for this environment. Then resume census item 1 with empty-loop-subtracted profiles and GNU/runtime results. Profile the largest measured ratio, read the GNU source and runtime owner, make one evidence-backed performance change, add all-shape/error comparison coverage, run its selfgate row, commit and push, then repeat. Investigate `par-sort-predicate` separately as an observed correctness mismatch.
