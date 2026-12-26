# cxspeed5 handoff

## Progress

- Speed census: 0 measured, 0 equal, 0 fixed, 40 operation groups left. The groups are 24 combinations of all-completions/try-completion/test-completion across lists, alists, obarrays, and hash tables at 100 and 20,000 entries; 5 completion styles; 3 completing-read table shapes; minibuffer-complete; completion-at-point; dabbrev-expand; hippie-expand; abbrev-expand; sort by length; sort by history; read-file-name-internal. Required short/long/multibyte and buffer-size shapes are also outstanding.
- Correctness comparisons: 20 rows / 944 data rows compared; 18 rows match. Two rows differ: `par-sort-predicate` (2/137 outputs) and `par-file-names2` (5/419 outputs). The other 18 rows all match.
- Fixes: 0. `par-sort-predicate` differences occur in compiled-predicate outputs; test source includes multibyte strings and `string<`/`string>` cases. `par-file-names2` differences include `~user` substitution and host-dependent `system-users`/`system-groups` and auto-save path outputs. These are observed compatibility mismatches, not measured speed differences, and remain unfixed.

## Blocker and next step

`tools/ai/native-profile.py` was attempted more than twice. It exits because neither `valgrind` nor `perf` exists in the environment. An `apt-get download valgrind` attempt failed because the configured package indexes have no candidate. This account is uid 1000; `sudo` is not installed, so there is no guest-permitted package install path. GNU Emacs 31.1 and `target/nelisp` are present, but no allowed instruction-count backend is available. Do not infer a performance fix without the required profile evidence.

Anvil initially failed because batch Emacs tried to create `/home/agent/.emacs.d` on a read-only filesystem. Setting `HOME=/tmp/cxspeed5-home` fixes it. `defs-index-rebuild` succeeded (1,547 files, 33,684 definitions).

Owner decision required before further speed work: provide `perf` or `valgrind` in the task guest (or authorize an equivalent instruction-count backend). No such backend is installed and this guest has no permitted package-install path. After that decision, resume census item 1 with empty-loop-subtracted profiles and GNU/runtime results. Profile the largest measured ratio, read the GNU source and runtime owner, make one evidence-backed performance change, add all-shape/error comparison coverage, run its selfgate row, commit and push, then repeat. Investigate the two observed correctness mismatches separately after measurement tooling is available.
