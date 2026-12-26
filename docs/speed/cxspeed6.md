# cxspeed6 census

Callgrind instruction counts are local evidence, with the empty loop subtracted. Ratio is runtime/GNU. Runtime profile functions are the three highest reported rows. Pending rows have not been measured.

| Item | Shape | GNU Ir/op | Runtime before | Ratio before | Runtime after | Ratio after | Top three functions before | Top three functions after |
|---|---|---:|---:|---:|---:|---:|---|---|
| file-attributes | short ASCII path | 22932.5 | 22255.9 | 0.97 | 22250.1 | 0.97 | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p |
| file-attributes | long ASCII path, 137 chars | 26867.4 | 23755.8 | 0.88 | 23750.1 | 0.88 | wf_eqd_cons, wf_eqd, nl_expand_clean_file_name_or_test_w | wf_eqd_cons, wf_eqd, nl_expand_clean_file_name_or_test_w |
| file-attributes | multibyte absolute path, unibyte default directory | 26660.0 | 130396.9 | 4.89 | 98408.3 | 3.69 | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p |
| expand-file-name | multibyte absolute path, unibyte base | 16771.1 | 102806.5 | 6.13 | 69316.8 | 4.13 | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p | wf_eqd_cons, wf_eqd, nelisp--non-remote-file-name-p |
| directory-files | 500 entries, sorted | 1,283,644 | 2,749,865 | 2.14x | — | — | `nl_readdir_sort_merge_w`, `m5_string_order_words`, `nl_bi_strptr` | open: sort and dispatch |
| directory-files | 5,000 entries, sorted | 25,358,120 | 36,418,108 | 1.44x | — | — | `nl_readdir_sort_merge_w`, `m5_string_order_words`, `nl_bi_strptr` | open: sort |
| directory-files-and-attributes | 500 entries | 2,186,304 | 23,186,304 | 10.61x | 8,432,763 | 3.86x | `wf_eqd_cons`, `wf_eqd`, `nelisp--non-remote-file-name-p` | `wf_bytecode_w_local_cell`, `wf_bytecode_w_fast_run`, `nl_readdir_sort_merge_w` |
| file-name-all-completions | 500 entries, empty prefix | 1,228,726 | 2,650,508 | 2.16x | — | — | `wf_vmproto_run`, `nl_string_new`, `wf_vl_gen` | open: raw prefix filtering and dirent type support |
| file-name-all-completions | 500 files, prefix `f0004` (100 matches) | 212,863 | 1,867,185 | 8.77x | — | — | `wf_vmproto_run`, `nl_string_new`, `bf_compare_strings_bound` | open: per-entry prefix comparison, raw scanner, type lookup |
| file-truename | short ASCII path | 163,420 | 64,640 | 0.40x | — | — | runtime top3: `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `wf_eqd_cons` | — |
| abbreviate-file-name | short path outside home | 28,195 | 67,643 | 2.40x | 19,160 | 0.68x | `wf_eqd_cons`, `wf_eqd`, `nelisp--non-remote-file-name-p` | `wf_bytecode_w_fast_run`, `wf_eqd_cons`, `wf_eqd` |
| locate-file | missing name in one local search directory | 22,183 | 111,029 | 5.01x | — | — | `m5_fx_run_body`, `emacs-load--lookup-handlers-p`, `nl_n4_push_words` | open: canonical candidate expansion and per-entry checks |
| insert-directory, ls-lisp | 500 files | 1,166,780 | 41,025,727 | 35.16x | — | — | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | open: Lisp formatting and per-entry metadata |
| insert-directory, ls | 500 files | 1,375,012 | 4,066,943 | 2.96x | — | — | `m5_fx_run_body`, `nl_directcall_invoke_id`, `nc_call` | open: process/read and output conversion |
| dired | 500 files, ls-lisp | 71,986 | 87,978,002 | 1,222.2x | — | — | `m5_rx_g_plain_run`, `nl_bi_strptr`, `nl_string_read64` | open: per-line regexp/property work |
| dired | 5,000 files | — | failed (>31B Ir, stack overflow twice) | — | — | — | profile failed; see handoff | — |
| dired-mark-files-regexp | 500 files, matching regexp | 75,102 | failed (callgrind segfault twice) | — | — | — | runtime profile unavailable | — |
| wdired | enter wdired on 500-file ls-lisp Dired buffer | 9,459,429 | 54,604,948 | 5.77x | — | — | `nelisp--tp-build-range`, `nc_boxed_subr_call`, `nc_call` | open: bulk text-property range conversion |
| write-region | small buffer | pending | pending | pending | pending | pending | pending | pending |
| insert-file-contents | UTF-8 | pending | pending | pending | pending | pending | pending | pending |
| insert-file-contents | Latin-1 explicit, 1 MB | 105,126,971 | timed out (>10 min; 100 KB also timed out) | — | — | — | runtime profile unavailable | — |
| insert-file-contents | Latin-1 explicit, 1 KB | 1,062,559 | 184,711,930 | 173.9x | — | — | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | open: generic Lisp decode and VM call overhead |
| insert-file-contents | Latin-1 explicit, 10 KB | 2,006,930 | 448,555,838 | 223.6x | — | — | `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | open: generic Lisp decode and VM call overhead |
| insert-file-contents | CRLF, 1 MB, auto EOL | 25,515,319 | 397,337,078 → 195,543,988 | 15.57 → 7.66 | m5_rx_plain_run / m5_rx_plain_scan / m5_fx_run_body → m5_fx_run_body / m5_string_search_chars / m5_fx_call_subr_resolved | 1 MB CRLF file | files--detect-eol direct LF scan removes regex cost; still >GNU due Lisp decode/replace overhead | par-file-io 174/174 |
| insert-file-contents | 10 MB ASCII, 100-byte lines, default coding | 146,914,422 | 169,509,725 | 1.15x | — | — | `m5_string_search_chars`, `nl_alloc_str_w`, `nl_gb_put` | open: repeated full-string detection scans |
| insert-file-contents | 1 MB ASCII, explicit UTF-8 | 11,055,591 | 290,774,031 | 26.30x | 11,840,994 | 1.07x | `m5_push_str_bytes`, `nl_bi_strptr`, `nl_string_read64` | `nl_alloc_str_w`, `nl_gb_put`, `nl_gb_insert_run` |
| insert-file-contents | 10 MB ASCII, explicit UTF-8 | 101,900,230 | >10 min (no count) | — | 107,005,173 | 1.05x | — | `nl_alloc_str_w`, `nl_gb_put`, `nl_gb_insert_run` |
| write-region | 3-byte buffer, no visit/hooks | 395,216 | 1,118,797 | 2.83x | 992,026 | 2.51x | `m5_fx_run_body`, `wf_vmproto_run`, `wf_bytecode_execute_frame` | `m5_fx_run_body`, `wf_vmproto_run`, `wf_bytecode_execute_frame` |
| revert-buffer | 1-byte file in temp buffer | 1,982,128 | 3,064,053 | 1.55x | — | — | runtime top: `m5_fx_run_body`, `wf_vmproto_run`, `m5_fx_call_subr_resolved` | runtime faster path candidate; no profile-driven fix justified yet |
| save-buffer with backup | 4-byte buffer, first backup | 980,506 | 3,008,231 | 3.07x | — | — | runtime top: `m5_fx_run_body`, `nl_directcall_invoke_id`, `nc_call` | open: backup + visited write path |
| find-file | 1 MB ASCII source via find-file-noselect | 115,958,053 | 77,215,800 | 0.67x | — | — | runtime top: `m5_fx_run_body`, `m5_string_search_chars`, `nl_rxc_inclass` | runtime faster |
| vc-git state | tracked Lisp file | 890,600 | 27,087,783 | 30.4x | — | — | runtime top: `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | open: generic VC/Git process path |
| vc-git mode line | tracked Lisp file, Git backend | 3,987,278 | 64,223,772 | 16.1x | — | — | runtime top: `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | open: generic VC/Git process path |
| recentf | save list of 500 local files | 202,163,551 | 31,365,100 | 0.16x | — | — | runtime top: `m5_fx_run_body`, `m5_fx_call_subr_resolved`, `nl_directcall_invoke_id` | runtime faster |
| save-place | save position at end of 10,000-line file buffer | 19,301 | 74,309 | 3.85x | — | — | runtime top: bytecode verify, `m5_fx_run_body`, `m5_fx_call_subr_resolved` | open: small absolute gap; no hot operation isolated |
| desktop save | 500 buffers/files | — | failed (first timed out >180s; retry errored in desktop-claim-lock) | — | — | — | failure details in handoff | — |
| desktop restore | 500 buffers/files, forced interactive load | 27,923 | failed (>180s twice under runtime callgrind) | — | — | — | runtime profile unavailable | design note in handoff |

## Evidence notes

- The absolute multibyte fast dispatch changed `nelisp--expand-file-name-dispatch` to avoid treating `default-directory` representation as a dependency when NAME is already absolute. The expanded path remains subject to handler checks and normalization. Existing source tests pass with a new multibyte absolute path plus unibyte base case and a wrong-type error case.
- The multibyte file-attributes ratio remains 3.69 with the default handler list. Profiling with `file-name-handler-alist` nil gives about 28,971 runtime Ir/op after the fast path; a default-list profile is about 98,408. The remaining difference needs a handler-dispatch design that preserves arbitrary handlers. Expected target for that design is at most the measured GNU 26,660 Ir/op on this shape.
