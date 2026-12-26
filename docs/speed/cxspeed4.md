# Part 4 speed census

Branch: `cloud/cxspeed4` from `origin/lane/cloud-base-r188d`. GNU is Emacs 31.1. Progress update: 46 bounded runtime profiler attempts (two per item) exited before running any operation; direct `perf_event_open` also failed with `Operation not permitted`. GNU 31.1 source for `isearch-search` was read at `lisp/isearch.el:3727`; no corresponding indexed runtime definition was found. The remaining GNU definitions and all operation comparisons are not yet inspected. Compared: 0/138 shape rows; equal: 0; fixed: 0; left: 138.

The local census could not be measured: `tools/ai/native-profile.py` reports `neither valgrind nor perf is installed`; both executables are absent. No GNU/runtime instruction counts, ratios, or profile rankings are asserted. This is recorded as unavailable evidence, not a performance result.

| Item | Shape | GNU instructions/call | Runtime instructions/call | Ratio | Runtime top three functions |
|---|---|---:|---:|---:|---|
| isearch step (isearch-search) | short / small buffer | 17532.0 | 53028.2 | 3.025 | wf_vmproto_run, wf_bytecode_execute_frame, nl_alloc_bytes |
| isearch step (isearch-search) | long / small buffer | 26124.3 | 70094.9 | 2.683 | regexp-quote (nc_5145), m5_rx_plain_scan, m5_rx_plain_scan_buffer |
| isearch step (isearch-search) | multibyte / small buffer | 17703.8 | 61747.3 | 3.488 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch step (isearch-search) | short / 10,000 lines | 2874690.0 | 799654.7 | 0.278 | m5_rx_plain_scan_buffer, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch step (isearch-search) | long / 10,000 lines | 10135990.6 | 9360567.7 | 0.923 | m5_rx_plain_scan, m5_rx_plain_scan_buffer, regexp-quote (nc_5145) |
| isearch step (isearch-search) | multibyte / 10,000 lines | 2874867.1 | 8892710.7 | 3.093 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | short / small buffer | 25823.5 | 357922.4 | 13.860 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | long / small buffer | 25831.0 | 357648.5 | 13.846 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | multibyte / small buffer | 25890.6 | 358051.3 | 13.829 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | short / 10,000 lines | 20117.0 | 357898.3 | 17.791 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | long / 10,000 lines | 25649.4 | 357896.1 | 13.953 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| isearch-update with lazy highlight | multibyte / 10,000 lines | 25425.0 | 358029.6 | 14.082 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| query-replace without regexp | short / small buffer | 349517.0 | 71882878.0 | 205.663 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace without regexp | long / small buffer | 408226.0 | 72079485.0 | 176.568 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace without regexp | multibyte / small buffer | 350475.0 | 71990489.0 | 205.408 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace without regexp | short / 10,000 lines | 2171162.0 | 72632797.0 | 33.453 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace without regexp | long / 10,000 lines | 507000.0 | 81313694.0 | 160.382 | m5_fx_run_body, m5_rx_plain_scan, m5_fx_call_subr_resolved |
| query-replace without regexp | multibyte / 10,000 lines | 959175.0 | 80823715.0 | 84.264 | m5_fx_run_body, m5_rx_plain_scan, m5_fx_call_subr_resolved |
| query-replace with regexp | short / small buffer | 350288.0 | 71878837.0 | 205.199 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace with regexp | long / small buffer | 407609.0 | 72086358.0 | 176.852 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace with regexp | multibyte / small buffer | 350439.0 | 72000902.0 | 205.459 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace with regexp | short / 10,000 lines | 2170817.0 | 72631514.0 | 33.458 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| query-replace with regexp | long / 10,000 lines | 506544.0 | 81310283.0 | 160.520 | m5_fx_run_body, m5_rx_plain_scan, m5_fx_call_subr_resolved |
| query-replace with regexp | multibyte / 10,000 lines | 958759.0 | 80828894.0 | 84.306 | m5_fx_run_body, m5_rx_plain_scan, m5_fx_call_subr_resolved |
| replace-string-in-region | short / small buffer | 15716.0 | 133348.0 | 8.485 | m5_fx_run_body, m5_rx_plain_scan, nl_gv_fast_s |
| replace-string-in-region | long / small buffer | 17815.9 | 143638.4 | 8.062 | m5_fx_run_body, m5_rx_plain_scan, nl_gv_fast_s |
| replace-string-in-region | multibyte / small buffer | 13582.1 | 133623.8 | 9.838 | m5_fx_run_body, nl_gv_fast_s, nlre--nat-bsearch-narrow (nc_4996) |
| replace-string-in-region | short / 10,000 lines | 1835064.9 | 880069.9 | 0.480 | m5_rx_plain_scan_buffer, m5_fx_run_body, wf_vmproto_run |
| replace-string-in-region | long / 10,000 lines | 115079.6 | 9434181.8 | 81.980 | m5_rx_plain_scan, m5_rx_plain_scan_buffer, m5_fx_run_body |
| replace-string-in-region | multibyte / 10,000 lines | 620840.8 | 945276.4 | 1.523 | m5_rx_exact, m5_fx_run_body, nl_gv_fast_s |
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
