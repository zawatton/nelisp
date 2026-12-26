# Part 4 speed census

Branch: `cloud/cxspeed4` from `origin/lane/cloud-base-r188d`. GNU is Emacs 31.1. Valgrind 3.24 was extracted to `/tmp`; all rows below use local Callgrind instruction counts with an empty loop subtracted. The GNU harness uses a matching warm body in both measured and empty runs. Compared: 138/138 census shape rows; at or below GNU: 6; active speed fixes: 3; still above GNU: 132. Local counts are evidence only.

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
| occur | short / small buffer | 4763308.4 | 9973456.0 | 2.094 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| occur | long / small buffer | 4810597.7 | 10051276.0 | 2.089 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| occur | multibyte / small buffer | 4762099.9 | 10071490.3 | 2.115 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| occur | short / 10,000 lines | 23666459.8 | 104581503.5 | 4.419 | m5_fx_run_body, nc_enter, nl_directcall_invoke_id |
| occur | long / 10,000 lines | 23241969.7 | 115951058.4 | 4.989 | m5_fx_run_body, m5_rx_plain_scan, nc_enter |
| occur | multibyte / 10,000 lines | 24809091.8 | 117992675.6 | 4.756 | m5_fx_run_body, m5_rx_plain_scan, nc_enter |
| how-many | short / small buffer | 8759.0 | 46816.1 | 5.345 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| how-many | long / small buffer | 14461.0 | 57367.7 | 3.967 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| how-many | multibyte / small buffer | 9825.1 | 56177.0 | 5.718 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| how-many | short / 10,000 lines | 1117609.1 | 845857.8 | 0.757 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| how-many | long / 10,000 lines | 572600.8 | 9600675.2 | 16.767 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| how-many | multibyte / 10,000 lines | 2056298.7 | 9931139.9 | 4.830 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | short / small buffer | 9003.4 | 50583.1 | 5.618 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | long / small buffer | 14611.1 | 60332.5 | 4.129 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | multibyte / small buffer | 10000.0 | 59250.9 | 5.925 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | short / 10,000 lines | 1117800.0 | 969857.4 | 0.868 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | long / 10,000 lines | 572818.3 | 9725101.5 | 16.978 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| count-matches | multibyte / 10,000 lines | 2056511.4 | 10055113.8 | 4.889 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | short / small buffer | 90788.2 | 1052425.7 | 11.592 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | long / small buffer | 153477.4 | 1251240.7 | 8.153 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | multibyte / small buffer | 92462.8 | 1069493.0 | 11.567 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | short / 10,000 lines | 64253819.7 | 462847421.5 | 7.203 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | long / 10,000 lines | 64788629.4 | 475003167.0 | 7.332 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| flush-lines | multibyte / 10,000 lines | 63094192.4 | 471860586.7 | 7.479 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | short / small buffer | 93766.7 | 1225510.4 | 13.070 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | long / small buffer | 156403.2 | 1421910.2 | 9.091 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | multibyte / small buffer | 95730.3 | 1243366.1 | 12.988 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | short / 10,000 lines | 64234972.9 | 469171585.1 | 7.304 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | long / 10,000 lines | 64770114.0 | 480832216.7 | 7.424 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| keep-lines | multibyte / 10,000 lines | 63090726.7 | 480868311.8 | 7.622 | m5_rx_plain_scan, wf_vmproto_run, wf_bytecode_execute_frame |
| sort-lines | short / small buffer | 411694.7 | 3530053.8 | 8.574 | emacs-edit-sort-lines-direct, sort, string< |
| sort-lines | long / small buffer | 416603.6 | 3543097.8 | 8.505 | emacs-edit-sort-lines-direct, sort, string< |
| sort-lines | multibyte / small buffer | 435830.6 | 3594738.4 | 8.248 | emacs-edit-sort-lines-direct, sort, string< |
| sort-lines | short / 10,000 lines | 447657592.0 | 1919147568.0 | 4.287 | emacs-edit-sort-lines-direct, sort, string< |
| sort-lines | long / 10,000 lines | 453245035.0 | 1928615623.0 | 4.255 | emacs-edit-sort-lines-direct, sort, string< |
| sort-lines | multibyte / 10,000 lines | 1747975542.0 | 18817665735.0 | 10.765 | emacs-edit-sort-lines-direct, sort, string< |
| sort-subr | short / small buffer | 5025.0 | 20425247.0 | 4064.726 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| sort-subr | long / small buffer | 9727.0 | 20437453.0 | 2101.105 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| sort-subr | multibyte / small buffer | 36345.0 | 20477206.0 | 563.412 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| sort-subr | short / 10,000 lines | 458885081.0 | 1937912941.0 | 4.223 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| sort-subr | long / 10,000 lines | 464469944.0 | 1947360425.0 | 4.193 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| sort-subr | multibyte / 10,000 lines | 1758719576.0 | 18836426942.0 | 10.710 | wf_vmproto_run, wf_bytecode_execute_frame, nl_directcall_invoke_id |
| delete-duplicate-lines | short / small buffer | 157897.0 | 3694914.5 | 23.401 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| delete-duplicate-lines | long / small buffer | 162986.7 | 3728401.6 | 22.875 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| delete-duplicate-lines | multibyte / small buffer | 163838.1 | 3710807.0 | 22.649 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| delete-duplicate-lines | short / 10,000 lines | 294424002.0 | 1769978255.0 | 6.012 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| delete-duplicate-lines | long / 10,000 lines | 299067984.0 | 1794999030.0 | 6.002 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| delete-duplicate-lines | multibyte / 10,000 lines | 300304380.0 | 1789376341.0 | 5.959 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_n4_push_words |
| reverse-region | short / small buffer | 214082.9 | 5156266.8 | 24.085 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| reverse-region | long / small buffer | 218663.1 | 5206320.9 | 23.810 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| reverse-region | multibyte / small buffer | 221197.4 | 5163494.5 | 23.343 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| reverse-region | short / 10,000 lines | 294786874.0 | 3208992537.0 | 10.886 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| reverse-region | long / 10,000 lines | 299111092.0 | 3252101858.0 | 10.873 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| reverse-region | multibyte / 10,000 lines | 301220403.0 | 3212825042.0 | 10.666 | m5_fx_run_body, wf_vmproto_run, wf_bytecode_execute_frame |
| align-regexp | short / small buffer | 189257.5 | 1941925.4 | 10.261 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| align-regexp | long / small buffer | 205202.5 | 1946078.3 | 9.484 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| align-regexp | multibyte / small buffer | 189136.4 | 1939991.4 | 10.257 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| align-regexp | short / 10,000 lines | 71819520.0 | 456651305.0 | 6.358 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| align-regexp | long / 10,000 lines | 87839968.0 | 459624256.0 | 5.233 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| align-regexp | multibyte / 10,000 lines | 71036487.0 | 455784284.0 | 6.416 | nl_word_data, m5_fx_run_body, nl_string_read64 |
| transpose-lines | short / small buffer | 82373.3 | 1519468.8 | 18.446 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| transpose-lines | long / small buffer | 87003.0 | 1535848.6 | 17.653 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| transpose-lines | multibyte / small buffer | 83141.1 | 1521742.1 | 18.303 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| transpose-lines | short / 10,000 lines | 57905836.0 | 451625347.0 | 7.799 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| transpose-lines | long / 10,000 lines | 62717765.0 | 454578184.0 | 7.248 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| transpose-lines | multibyte / 10,000 lines | 57186468.0 | 451245653.0 | 7.891 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| upcase-region | short / small buffer | 83287.1 | 1308324.4 | 15.709 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| upcase-region | long / small buffer | 164746.1 | 2858648.0 | 17.352 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| upcase-region | multibyte / small buffer | 93619.0 | 8439053.2 | 90.143 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| upcase-region | short / 10,000 lines | 87196526.0 | 969308365.0 | 11.116 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| upcase-region | long / 10,000 lines | 168983201.0 | 2504726075.0 | 14.822 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| upcase-region | multibyte / 10,000 lines | 97546851.0 | 7936972593.0 | 81.366 | m5_fx_run_body, m5_fx_call_subr_resolved, m5_fx_primitive_run |
| zap-to-char | short / small buffer | 67436.0 | 903818.4 | 13.403 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| zap-to-char | long / small buffer | 73731.9 | 923482.7 | 12.525 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| zap-to-char | multibyte / small buffer | 67015.1 | 904617.7 | 13.499 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| zap-to-char | short / 10,000 lines | 58085266.0 | 443491447.0 | 7.635 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| zap-to-char | long / 10,000 lines | 62882460.0 | 444960072.0 | 7.076 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| zap-to-char | multibyte / 10,000 lines | 57194270.0 | 442869485.0 | 7.743 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | short / small buffer | 69880.5 | 967300.8 | 13.842 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | long / small buffer | 76006.9 | 987255.3 | 12.989 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | multibyte / small buffer | 68752.0 | 968204.2 | 14.083 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | short / 10,000 lines | 58977410.0 | 443710997.0 | 7.523 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | long / 10,000 lines | 63751890.0 | 446837079.0 | 7.009 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| kill-line | multibyte / 10,000 lines | 57216903.0 | 443463768.0 | 7.751 | m5_fx_run_body, wf_vmproto_run, nc_enter |
| yank | short / small buffer | 37129.6 | 1119046.6 | 30.139 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank | long / small buffer | 41727.8 | 1127575.8 | 27.022 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank | multibyte / small buffer | 36812.9 | 1119307.9 | 30.405 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank | short / 10,000 lines | 5867775.9 | 16133179.1 | 2.749 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank | long / 10,000 lines | 14800819.4 | 18165027.2 | 1.227 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank | multibyte / 10,000 lines | 9877321.3 | 17227255.1 | 1.744 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | short / small buffer | 62879.3 | 1511390.9 | 24.036 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | long / small buffer | 72131.5 | 1528281.2 | 21.187 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | multibyte / small buffer | 62293.1 | 1511649.8 | 24.267 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | short / 10,000 lines | 6253212.0 | 16585028.4 | 2.652 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | long / 10,000 lines | 24497982.8 | 20155430.9 | 0.823 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| yank-pop | multibyte / 10,000 lines | 9898372.2 | 17668886.0 | 1.785 | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| kill-rectangle | short / small buffer | 416532.8 | 3578821.5 | 8.592 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| kill-rectangle | long / small buffer | 544384.3 | 4077943.9 | 7.491 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| kill-rectangle | multibyte / small buffer | 446862.4 | 3936853.9 | 8.810 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| kill-rectangle | short / 10,000 lines | 321187674.1 | 2910385445.8 | 9.061 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| kill-rectangle | long / 10,000 lines | 532390178.0 | 3336376370.0 | 6.267 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| kill-rectangle | multibyte / 10,000 lines | 430893509.0 | 3193582925.0 | 7.412 | wf_vmproto_run, m5_fx_run_body, nl_n4_push_words |
| string-rectangle | short / small buffer | 461544.2 | 3686731.8 | 7.988 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |
| string-rectangle | long / small buffer | 605740.1 | 4194831.0 | 6.925 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |
| string-rectangle | multibyte / small buffer | 489686.6 | 4039964.3 | 8.250 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |
| string-rectangle | short / 10,000 lines | 407592310.0 | 2956726654.0 | 7.254 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |
| string-rectangle | long / 10,000 lines | 550699833.0 | 3453048407.0 | 6.270 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |
| string-rectangle | multibyte / 10,000 lines | 430914965.0 | 3304711353.0 | 7.669 | m5_fx_run_body, wf_vmproto_run, nl_n4_push_words |

### Post-census source probe

The ASCII fast path in `emacs-cc-case--region` reduced local wall time from 0.052 s to 0.049 s across eight 10,000-byte `upcase-region` calls on the same runtime. This is a timing observation, not an instruction-count replacement for the census row: Callgrind was unavailable in the refreshed environment. See `handoff-cxspeed4.md` for the exact tool failures and comparison coverage.

A second post-census probe changed `emacs-query-replace--search` to search the accessible buffer directly. For 100 matches across 10,000 lines, local wall time fell from 0.008 s to 0.003 s. The existing census still records the before instructions because Callgrind is unavailable; the runtime has an equality row for literal and regexp cases in `test/par-query-replace-search.el`.

### After source optimization

| item | shape | runtime before (instructions/call) | runtime after | reduction | top three before | top three after |
| --- | --- | ---: | ---: | ---: | --- | --- |
| upcase-region | multibyte, 10,000 lines (`é` per line) | 10,441,481,399 | 155,289,973 | 67.2x | nl_capture_filter_contains, nelisp_frame_stack_find_kind_descend_m, nelisp_frame_stack_find_in_frame_m | m5_fx_run_body, nelisp--case-string-fast, nl_directcall_invoke_id |
| downcase-region | multibyte, 10,000 lines (`ΟΣ` per line) | 16,599,567,443 | 1,043,233,194 | 15.9x | nl_capture_filter_contains, nelisp_frame_stack_find_kind_descend_m, nelisp_frame_stack_find_in_frame_m | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |
| replace-string-in-region | long literal, 10,000 lines (100 matches) | 21,242,168 | 15,696,703 | 1.35x | wf_vmproto_run, nc_enter, nl_gv_fast_s | m5_fx_run_body, m5_fx_call_subr_resolved, nl_directcall_invoke_id |

The focused Callgrind pair uses the same 10,000-line input and empty-loop subtraction. GNU Emacs 31.1's census row remains the comparison in the main table; this local profile reduced the runtime cost but it is still above GNU. The native Lisp path already batched ASCII; this change extends its single-splice path to long multibyte uppercase and lowercase regions when the converted output keeps the same character count. Short inputs and width-changing mappings such as `ß` to `SS` retain the prior path.

### Follow-up literal replacement profile

| item | shape | runtime before (instructions/call) | runtime after | reduction | top three before | top three after |
| --- | --- | ---: | ---: | ---: | --- | --- |
| replace-string-in-region | long literal, 10,000 lines (100 matches) | 17,356,028 | 16,999,201 | 1.021x | m5_rx_g_plain_scan, m5_rx_g_plain_scan_buffer, nl_capture_filter_contains | m5_rx_g_plain_scan, m5_rx_g_plain_scan_buffer, nl_capture_filter_contains |

The same replacement loop now saves the final match data once after the loop instead of resetting it after every match. `par-replace-string-region-fast` still matches GNU in all 11 rows, including match-data and read-only errors. The focused Callgrind runs used the same 10,000-line, 100-match literal input with an empty loop subtracted; this is a small additional reduction beyond the earlier table row.


### Transpose-lines follow-up

Added `test/par-transpose-lines-fast.el` with 9 GNU comparison rows for three text widths, small and 10,000-line buffers, and no-previous/too-far/read-only errors. All 9 match GNU. `transpose-subr-1` was inspected in GNU `lisp/simple.el`. A `transpose-regions` fast path had different marker boundary results in six rows; guarding it with a runtime marker-table probe fell back to GNU's original edit sequence in the measured 10,000-line case. The guarded candidate measured 3,857,785 instructions/op versus baseline 3,256,714 on the same setup (18.4% slower), so it was removed. Revisit with a marker-aware native transpose design; do not add the probe by itself.


### String ordering probe

Added `test/par-string-less-fast.el` with 15 ordered, multibyte, prefix, empty, property, and invalid-argument comparisons; all match GNU. Reading `string<` showed its package definition is only a fallback under `unless (fboundp 'string<)`. Callgrind on direct calls was 3,378 instructions/op before and 3,376 after loading the fallback definition, within noise; the candidate was removed. The large `sort-lines` gap therefore needs work in its active sort-lines/sort owner, not this fallback.
