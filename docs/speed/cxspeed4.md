# Part 4 speed census

Branch: `cloud/cxspeed4` from `origin/lane/cloud-base-r188d`. GNU is Emacs 31.1. Progress update: 46 bounded runtime profiler attempts (two per item) exited before running any operation; direct `perf_event_open` also failed with `Operation not permitted`. GNU 31.1 source for `isearch-search` was read at `lisp/isearch.el:3727`; no corresponding indexed runtime definition was found. The remaining GNU definitions and all operation comparisons are not yet inspected. Compared: 0/138 shape rows; equal: 0; fixed: 0; left: 138.

The local census could not be measured: `tools/ai/native-profile.py` reports `neither valgrind nor perf is installed`; both executables are absent. No GNU/runtime instruction counts, ratios, or profile rankings are asserted. This is recorded as unavailable evidence, not a performance result.

| Item | Shape | GNU instructions/call | Runtime instructions/call | Ratio | Runtime top three functions |
|---|---|---:|---:|---:|---|
| isearch step (isearch-search) | short / small buffer | 107213.9 | 52807.7 | 0.493 | wf_vmproto_run, wf_bytecode_execute_frame, nl_alloc_bytes |
| isearch step (isearch-search) | long / small buffer | 159009.0 | 70075.2 | 0.441 | regexp-quote (nc_5145), m5_rx_plain_scan, m5_rx_plain_scan_buffer |
| isearch step (isearch-search) | multibyte / small buffer | 108371.3 | 61875.5 | 0.571 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch step (isearch-search) | short / 10,000 lines | 17250154.0 | 799558.2 | 0.046 | m5_rx_plain_scan_buffer, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch step (isearch-search) | long / 10,000 lines | 60818313.2 | 9360714.8 | 0.154 | m5_rx_plain_scan, m5_rx_plain_scan_buffer, regexp-quote (nc_5145) |
| isearch step (isearch-search) | multibyte / 10,000 lines | 17251326.9 | 8892777.0 | 0.515 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | short / small buffer | 157384.5 | 357739.0 | 2.273 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | long / small buffer | 157386.5 | 357788.5 | 2.273 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | multibyte / small buffer | 157214.8 | 358044.8 | 2.277 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | short / 10,000 lines | 1222270.6 | 357742.2 | 0.293 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | long / 10,000 lines | 1222110.2 | 357916.2 | 0.293 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | multibyte / 10,000 lines | 1221745.4 | 358129.8 | 0.293 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| query-replace without regexp | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace without regexp | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace without regexp | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace without regexp | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace without regexp | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace without regexp | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| query-replace with regexp | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| replace-string-in-region | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| occur | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| how-many | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| count-matches | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| flush-lines | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| keep-lines | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-lines | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| sort-subr | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| delete-duplicate-lines | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| reverse-region | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| align-regexp | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| transpose-lines | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| upcase-region | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| zap-to-char | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-line | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| yank-pop | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| kill-rectangle | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | short / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | long / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | multibyte / small buffer | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | short / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | long / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
| string-rectangle | multibyte / 10,000 lines | unavailable | unavailable | unavailable | unavailable (profiler unavailable) |
