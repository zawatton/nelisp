# cxspeed5 handoff

## Progress

- Speed census: 0 measured, 0 equal, 0 fixed, 40 operation groups left. The groups are 24 combinations of all-completions/try-completion/test-completion across lists, alists, obarrays, and hash tables at 100 and 20,000 entries; 5 completion styles; 3 completing-read table shapes; minibuffer-complete; completion-at-point; dabbrev-expand; hippie-expand; abbrev-expand; sort by length; sort by history; read-file-name-internal. Required short/long/multibyte and buffer-size shapes are also outstanding.
- Correctness comparisons: 2 rows / 15 data rows compared, all match: `par-completion-styles` (14/14), `par-completion-list-dispatch` (1/1). No code changed.
- Fixes: 0.

## Blocker and next step

`tools/ai/native-profile.py` was attempted more than twice. It exits because neither `valgrind` nor `perf` exists in the environment. An `apt-get download valgrind` attempt also failed because the configured package indexes have no candidate; this account is uid 1000 and cannot install system packages. GNU Emacs 31.1 and `target/nelisp` are present, but no allowed instruction-count backend is available. Do not infer a performance fix without the required profile evidence.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

Next: provision `perf` or `valgrind` for this environment, then resume census item 1 with empty-loop-subtracted profiles and GNU/runtime results. Profile the largest measured ratio, read the GNU source and runtime owner, make one evidence-backed change, add all-shape/error comparison coverage, run its selfgate row, commit and push, then repeat.
