# Doc 252 stage 2 conversion census on r102

Measured untouched `58a24148a36e1ba7e220b437f93f9255d60f93b9` on Linux x86-64. The GNU Emacs 31.1 standalone build produced reader SHA-256 `3b5a4b9232fd09d71648e81816e90c1d20b6f06995158316ff36cd2998be7ed2`. The fresh `make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=. NELISP_BIN=target/nelisp` produced dump SHA-256 `0e9de547245dd21ae8d8d68ca4ef7a79092c314701eccb98661105449ce91c31`.

Each row used one fresh zero-iteration process and one fresh active process with empty configuration directories. Both reinitialized the dump, loaded `tools/ai/selfgate/ir-rows.el`, ran `selfgate-run`, and reached the completion marker. The six-file Japanese source fixture came from `tools/ai/selfgate/gen-sk-fixture.py`. Each pair was pinned to one CPU. Callgrind 3.24.0 used `--separate-callers=1 --dump-instr=yes --compress-strings=no --compress-pos=no`. The iteration counts came from the r102 self-gate baseline.

Go from sampled instruction addresses to symbols with the reader's `nm -n --defined-only` output. Sum instruction costs within each symbol, excluding cost records following a Callgrind `calls=` record, then subtract the control. The sum of all self instruction costs agreed with the Callgrind total for each process. Calls are the active-minus-control call counts on recorded edges. Negative entries reflect subtraction. Zero call edges can occur for code reached through tail transfers. The site table orders the step-0 conversion and staging set, plus the current bytecode, tree activation, specbind and evaluator entry families, by the greatest net self Ir on any measured row. Its cells are **calls / self Ir / percent of net row Ir**. Staging self Ir also includes dispatch and bookkeeping. Inlined copies have no dedicated symbol attribution.

| Row | N | Active Ir | Control Ir | Net Ir | Net Ir/iteration |
|---|---:|---:|---:|---:|---:|
| mapc | 2,000 | 269,414,098 | 107,014,291 | 162,399,807 | 81,199 |
| la | 2,000 | 241,296,675 | 116,319,271 | 124,977,404 | 62,488 |
| sl | 20,000 | 145,461,613 | 107,089,200 | 38,372,413 | 1,918 |
| pe | 500 | 340,201,128 | 108,862,770 | 231,338,358 | 462,676 |
| sk | 1 | 900,198,179 | 110,769,065 | 789,429,114 | 789,429,114 |

| Site | Source | mapc | la | sl | pe | sk |
|---|---|---:|---:|---:|---:|---:|
| `wf_cb_prim_call` | scripts/nelisp-standalone-build.el:23246 | 600,000 / 69,000,000 / 42.488% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `nl_word_data` | scripts/nelisp-standalone-build.el:7309 | 1 / 101 / 0.000% | 2,607 / 250,562 / 0.200% | 1 / 101 / 0.000% | 67,847 / 6,275,146 / 2.713% | 520,528 / 34,988,681 / 4.432% |
| `wf_bytecode_w_fast_run` | scripts/nelisp-standalone-build.el:29103 | 0 / 0 / 0.000% | 212 / 204,520 / 0.164% | 0 / 0 / 0.000% | 5,033 / 3,319,306 / 1.435% | 17,713 / 28,976,168 / 3.671% |
| `nl_n4_push_words` | scripts/nelisp-standalone-build.el:70803 | -10 / -800 / -0.000% | 38,341 / 3,071,780 / 2.458% | -15 / -1,200 / -0.003% | 43,568 / 3,500,275 / 1.513% | 225,030 / 21,342,498 / 2.704% |
| `nl_subr_argv_call` | scripts/nelisp-standalone-build.el:72612 | -10 / -1,030 / -0.001% | 26,266 / 2,705,398 / 2.165% | -15 / -1,545 / -0.004% | 26,408 / 2,720,024 / 1.176% | 193,721 / 19,953,263 / 2.528% |
| `nc_call` | lisp/nelisp-cc-fxir-native.el:1541 | -10 / -800 / -0.000% | 30,080 / 2,607,455 / 2.086% | -15 / -1,200 / -0.003% | 3,845 / 347,389 / 0.150% | 226,014 / 18,511,821 / 2.345% |
| `m5_fx_subr_argv` | lisp/nelisp-cc-fx-call-primitives.el:2129, scripts/nelisp-standalone-build.el:47508 | -10 / -960 / -0.001% | 8,032 / 751,304 / 0.601% | -15 / -1,440 / -0.004% | 1,685 / 141,125 / 0.061% | 171,855 / 14,765,335 / 1.870% |
| `nl_sb_worker_p` | scripts/nelisp-standalone-build.el:71213 | 604,001 / 10,872,018 / 6.695% | 50,103 / 901,854 / 0.722% | 40,001 / 720,018 / 1.876% | 29,362 / 528,516 / 0.228% | 52,784 / 950,112 / 0.120% |
| `wf_bytecode_execute_frame` | scripts/nelisp-standalone-build.el:31254 | 0 / 0 / 0.000% | 20 / 66,593 / 0.053% | 0 / 0 / 0.000% | 3,529 / 2,265,694 / 0.979% | 11,767 / 9,420,154 / 1.193% |
| `nl_n4_finish_w` | scripts/nelisp-standalone-build.el:70942 | -10 / -320 / -0.000% | 38,341 / 1,226,912 / 0.982% | -15 / -480 / -0.001% | 43,568 / 1,394,176 / 0.603% | 225,030 / 7,200,960 / 0.912% |
| `nl_val_clone_into` | lisp/nelisp-cc-val-load.el:258 | 2,000 / 36,000 / 0.022% | 6,226 / 116,615 / 0.093% | 20,000 / 360,000 / 0.938% | 138,730 / 3,881,193 / 1.678% | 204,841 / 6,444,618 / 0.816% |
| `nc_call1` | lisp/nelisp-cc-fxir-native.el:1764 | 0 / 0 / 0.000% | 8,038 / 233,102 / 0.187% | 0 / 0 / 0.000% | 3,264 / 94,656 / 0.041% | 183,033 / 5,307,957 / 0.672% |
| `nl_root_frame` | lisp/nelisp-cc-rootstack.el:516 | 2,000 / 172,000 / 0.106% | 14,129 / 1,269,270 / 1.016% | 0 / 0 / 0.000% | 57,317 / 4,284,606 / 1.852% | 67,726 / 5,200,416 / 0.659% |
| `nl_n4_apply_raw_w` | scripts/nelisp-standalone-build.el:71649 | 0 / 0 / 0.000% | 2,121 / 395,994 / 0.317% | 0 / 0 / 0.000% | 13,081 / 2,813,414 / 1.216% | 17,636 / 4,566,104 / 0.578% |
| `nelisp_cons_construct_w` | lisp/nelisp-cc-cons-construct.el:49 | 0 / 0 / 0.000% | 8,098 / 259,143 / 0.207% | 0 / 0 / 0.000% | 27,910 / 899,128 / 0.389% | 140,372 / 4,524,076 / 0.573% |
| `nl_eval_inner_w` | scripts/nelisp-standalone-build.el:74593 | 0 / 0 / 0.000% | 42 / 6,594 / 0.005% | 0 / 0 / 0.000% | 30,799 / 4,465,507 / 1.930% | 13,872 / 2,105,280 / 0.267% |
| `nl_cons_car_ptr` | lisp/nelisp-cc-jit-cons-car-ptr.el:33 | 1 / 40 / 0.000% | 6,604 / 230,937 / 0.185% | 1 / 40 / 0.000% | 37,461 / 1,302,248 / 0.563% | 99,066 / 3,650,350 / 0.462% |
| `nl_eval_inner_cons_w` | scripts/nelisp-standalone-build.el:71785, scripts/nelisp-standalone-build.el:74520 | 0 / 0 / 0.000% | 42 / 6,396 / 0.005% | 0 / 0 / 0.000% | 27,255 / 3,355,781 / 1.451% | 13,140 / 1,630,812 / 0.207% |
| `nl_val_tag` | scripts/nelisp-standalone-build.el:7274 | 6 / 48 / 0.000% | 8,937 / 134,366 / 0.108% | 2 / 16 / 0.000% | 51,533 / 671,510 / 0.290% | 264,007 / 3,293,262 / 0.417% |
| `m5_fx_word_ptr` | lisp/nelisp-cc-fx-call-primitives.el:2133 | -20 / -640 / -0.000% | 14,563 / 465,706 / 0.373% | -30 / -960 / -0.003% | 24,511 / 686,219 / 0.297% | 119,641 / 3,273,017 / 0.415% |
| `wf_bytecode_w_eqw` | scripts/nelisp-standalone-build.el:27464 | 0 / 0 / 0.000% | 127 / 6,268 / 0.005% | 0 / 0 / 0.000% | 1,015 / 51,719 / 0.022% | 58,166 / 2,853,019 / 0.361% |
| `wf_bytecode_call` | scripts/nelisp-standalone-build.el:27891 | 0 / 0 / 0.000% | 100 / 27,360 / 0.022% | 0 / 0 / 0.000% | 2,015 / 525,699 / 0.227% | 12,402 / 2,795,424 / 0.354% |
| `wf_bytecode_w_lean_bind` | scripts/nelisp-standalone-build.el:28432 | 0 / 0 / 0.000% | 26 / 3,226 / 0.003% | 20,000 / 2,680,000 / 6.984% | 1,093 / 167,193 / 0.072% | 1,488 / 228,636 / 0.029% |
| `nl_sexp_clone_into` | lisp/nelisp-cc-sexp-clone-into.el:173 | -20 / -752 / -0.000% | 14,840 / 562,164 / 0.450% | -30 / -1,114 / -0.003% | 33,219 / 1,265,510 / 0.547% | 68,121 / 2,588,352 / 0.328% |
| `m5_fx_callout_prepared` | scripts/nelisp-standalone-build.el:34065 | 2,000 / 68,000 / 0.042% | 20,020 / 2,423,325 / 1.939% | 20,000 / 680,000 / 1.772% | 14,779 / 811,922 / 0.351% | 20,874 / 2,428,162 / 0.308% |
| `wf_bytecode_w_function` | scripts/nelisp-standalone-build.el:27783 | 0 / 0 / 0.000% | 20 / 3,686 / 0.003% | 0 / 0 / 0.000% | 3,528 / 683,308 / 0.295% | 12,481 / 2,327,485 / 0.295% |
| `nl_n4_named_apply_w` | scripts/nelisp-standalone-build.el:71017 | 0 / 0 / 0.000% | 2,110 / 305,310 / 0.244% | 0 / 0 / 0.000% | 6,574 / 946,870 / 0.409% | 13,898 / 2,234,160 / 0.283% |
| `wf_bytecode_w_varref` | scripts/nelisp-standalone-build.el:27733 | 2,000 / 62,000 / 0.038% | 62,128 / 2,025,993 / 1.621% | 20,000 / 620,000 / 1.616% | 29,337 / 909,447 / 0.393% | 51,305 / 1,592,513 / 0.202% |
| `nelisp_eval_call_w` | scripts/nelisp-standalone-build.el:14040 | 0 / 0 / 0.000% | 42 / 2,562 / 0.002% | 0 / 0 / 0.000% | 30,799 / 1,878,739 / 0.812% | 13,872 / 846,192 / 0.107% |
| `wf_bytecode_call_leaf` | scripts/nelisp-standalone-build.el:73115 | 0 / 0 / 0.000% | 116 / 10,073 / 0.008% | 0 / 0 / 0.000% | 2,015 / 104,220 / 0.045% | 18,889 / 1,760,272 / 0.223% |
| `nl_consbox_set_cdr` | lisp/nelisp-cc-nlconsbox-set-cdr.el:44 | 0 / 0 / 0.000% | 40 / 640 / 0.001% | 0 / 0 / 0.000% | 19,089 / 305,424 / 0.132% | 100,032 / 1,600,512 / 0.203% |
| `nc_dsubr_call` | lisp/nelisp-cc-fxir-native.el:1648 | 0 / 0 / 0.000% | 14,029 / 1,577,215 / 1.262% | 0 / 0 / 0.000% | 10 / 1,134 / 0.000% | 5,426 / 599,999 / 0.076% |
| `wf_bytecode_w_cons2` | scripts/nelisp-standalone-build.el:28626 | 0 / 0 / 0.000% | 405 / 16,958 / 0.014% | 0 / 0 / 0.000% | 8,517 / 281,061 / 0.121% | 38,688 / 1,276,704 / 0.162% |
| `nl_root_release` | lisp/nelisp-cc-rootstack.el:473 | 2,000 / 44,000 / 0.027% | 14,097 / 310,134 / 0.248% | 0 / 0 / 0.000% | 52,285 / 1,150,270 / 0.497% | 56,690 / 1,247,180 / 0.158% |
| `nl_vector_slot_ptr` | lisp/nelisp-cc-nlvector-slot-ptr.el:69 | 0 / 0 / 0.000% | 28 / 750 / 0.001% | 0 / 0 / 0.000% | 46,915 / 1,225,422 / 0.530% | 13,932 / 386,388 / 0.049% |
| `nc_call2` | lisp/nelisp-cc-fxir-native.el:1768 | -10 / -320 / -0.000% | 10,019 / 320,608 / 0.257% | -15 / -480 / -0.001% | 517 / 16,544 / 0.007% | 35,854 / 1,147,328 / 0.145% |
| `nl_cons_cdr_word` | scripts/nelisp-standalone-build.el:7293 | 0 / 0 / 0.000% | 2,107 / 75,852 / 0.061% | 0 / 0 / 0.000% | 9,989 / 359,560 / 0.155% | 31,494 / 1,133,784 / 0.144% |
| `m5_fx_call_list` | scripts/nelisp-standalone-build.el:34315, scripts/nelisp-standalone-build.el:47543 | 0 / 0 / 0.000% | 2,012 / 294,083 / 0.235% | 0 / 0 / 0.000% | 5,500 / 984,500 / 0.426% | 3,738 / 689,604 / 0.087% |
| `nl_record_slot_ptr` | lisp/nelisp-cc-nlrecord-slot-ptr.el:59 | 0 / 0 / 0.000% | 24 / 744 / 0.001% | 0 / 0 / 0.000% | 29,353 / 907,088 / 0.392% | 14,669 / 447,364 / 0.057% |
| `wf_bytecode_w_get_fast` | scripts/nelisp-standalone-build.el:27560 | 0 / 0 / 0.000% | 4 / 500 / 0.000% | 0 / 0 / 0.000% | 5,508 / 553,260 / 0.239% | 6,750 / 887,274 / 0.112% |
| `wf_bytecode_w_memq_fast` | scripts/nelisp-standalone-build.el:27497 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 124 / 24,438 / 0.011% | 2,958 / 865,713 / 0.110% |
| `nl_sb_restore_top` | scripts/nelisp-standalone-build.el:71399 | 0 / 0 / 0.000% | 8 / 718 / 0.001% | 0 / 0 / 0.000% | 9,594 / 855,378 / 0.370% | 4,398 / 398,010 / 0.050% |
| `nc_builtin_call` | lisp/nelisp-cc-fxir-native.el:1700 | 0 / 0 / 0.000% | 8,014 / 581,126 / 0.465% | 0 / 0 / 0.000% | 1,009 / 76,732 / 0.033% | 10,237 / 820,391 / 0.104% |
| `nl_val_clone_legacy` | lisp/nelisp-cc-val-load.el:156 | 0 / 0 / 0.000% | 35 / 1,189 / 0.001% | 0 / 0 / 0.000% | 23,148 / 806,392 / 0.349% | 9,666 / 634,926 / 0.080% |
| `nl_n4_cut_of_link` | scripts/nelisp-standalone-build.el:70620 | 0 / 0 / 0.000% | 60 / 1,740 / 0.001% | 0 / 0 / 0.000% | 80 / 2,320 / 0.001% | 25,890 / 750,744 / 0.095% |
| `wf_arg_word` | scripts/nelisp-standalone-build.el:15575 | 0 / 0 / 0.000% | 46 / 2,622 / 0.002% | 0 / 0 / 0.000% | 16,006 / 712,262 / 0.308% | 11,238 / 567,246 / 0.072% |
| `wf_bytecode_w_local_read` | scripts/nelisp-standalone-build.el:29015 | 0 / 0 / 0.000% | 4,003 / 624,468 / 0.500% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 78 / 15,654 / 0.002% |
| `nl_record_set_slot` | lisp/nelisp-cc-nlrecord-set-slot.el:71 | 0 / 0 / 0.000% | 36 / 756 / 0.001% | 0 / 0 / 0.000% | 28,868 / 606,228 / 0.262% | 14,682 / 308,322 / 0.039% |
| `m5_fx_native_callout_row` | scripts/nelisp-standalone-build.el:34103 | 0 / 0 / 0.000% | 4,002 / 520,320 / 0.416% | 0 / 0 / 0.000% | 34 / 4,420 / 0.002% | 4,447 / 578,170 / 0.073% |
| `nl_n4_apply_name` | scripts/nelisp-standalone-build.el:71011 | 0 / 0 / 0.000% | 2,107 / 86,884 / 0.070% | 0 / 0 / 0.000% | 6,574 / 268,546 / 0.116% | 13,898 / 555,668 / 0.070% |
| `m5_fx_native_callout_prepared` | scripts/nelisp-standalone-build.el:34086 | 0 / 0 / 0.000% | 18 / 1,496 / 0.001% | 0 / 0 / 0.000% | 1,009 / 77,014 / 0.033% | 5,982 / 553,918 / 0.070% |
| `nl_consbox_set_car` | lisp/nelisp-cc-nlconsbox-set-car.el:65 | 0 / 0 / 0.000% | 40 / 560 / 0.000% | 0 / 0 / 0.000% | 19,101 / 267,414 / 0.116% | 38,724 / 542,136 / 0.069% |
| `nl_n4_bind_declared_mode` | scripts/nelisp-standalone-build.el:71477 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 4,532 / 522,142 / 0.226% | 2,172 / 223,716 / 0.028% |
| `wf_bytecode_w_lean_store` | scripts/nelisp-standalone-build.el:28383 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 20,000 / 520,000 / 1.355% | 56 / 1,456 / 0.001% | 48 / 1,248 / 0.000% |
| `nl_cons_cdr_ptr` | lisp/nelisp-cc-jit-cons-cdr-ptr.el:37 | 0 / 0 / 0.000% | 2,271 / 74,237 / 0.059% | 0 / 0 / 0.000% | 12,622 / 437,974 / 0.189% | 13,928 / 485,530 / 0.062% |
| `wf_word_view` | scripts/nelisp-standalone-build.el:19253 | 0 / 0 / 0.000% | 89 / 1,873 / 0.001% | 0 / 0 / 0.000% | 13,074 / 361,536 / 0.156% | 18,270 / 467,412 / 0.059% |
| `nl_vci_scalar` | lisp/nelisp-cc-val-load.el:149 | 0 / 0 / 0.000% | 33 / 1,007 / 0.001% | 0 / 0 / 0.000% | 17,616 / 441,452 / 0.191% | 4,530 / 118,890 / 0.015% |
| `nl_sb_bind_plain` | scripts/nelisp-standalone-build.el:71330 | 0 / 0 / 0.000% | 2 / 378 / 0.000% | 0 / 0 / 0.000% | 504 / 95,256 / 0.041% | 2,196 / 415,410 / 0.053% |
| `wf_bytecode_call_subr_argv` | scripts/nelisp-standalone-build.el:28064 | 0 / 0 / 0.000% | 71 / 9,716 / 0.008% | 0 / 0 / 0.000% | 500 / 70,500 / 0.030% | 2,964 / 406,704 / 0.052% |
| `nc_funcall` | lisp/nelisp-cc-fxir-native.el:1714 | 0 / 0 / 0.000% | 6,007 / 396,462 / 0.317% | 0 / 0 / 0.000% | 2 / 132 / 0.000% | 732 / 48,312 / 0.006% |
| `nl_n4_cut_capture` | scripts/nelisp-standalone-build.el:70616 | 0 / 0 / 0.000% | 42 / 1,113 / 0.001% | 0 / 0 / 0.000% | 27,255 / 381,570 / 0.165% | 13,140 / 378,990 / 0.048% |
| `nl_vector_set_slot` | lisp/nelisp-cc-nlvector-set-slot.el:71 | 0 / 0 / 0.000% | 28 / 588 / 0.000% | 0 / 0 / 0.000% | 12,104 / 254,184 / 0.110% | 16,794 / 352,674 / 0.045% |
| `nl_sym_view_into` | scripts/nelisp-standalone-build.el:7744 | 0 / 0 / 0.000% | 4 / 300 / 0.000% | 0 / 0 / 0.000% | 4,536 / 342,709 / 0.148% | 3,660 / 286,116 / 0.036% |
| `m5_fx_call_subr_any` | lisp/nelisp-cc-fx-call-primitives.el:2062 | 0 / 0 / 0.000% | 2,002 / 340,340 / 0.272% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `m5_fx_call_words_entry` | scripts/nelisp-standalone-build.el:35286 | 0 / 0 / 0.000% | 19 / 2,799 / 0.002% | 0 / 0 / 0.000% | 1,013 / 146,881 / 0.063% | 2,214 / 318,270 / 0.040% |
| `nc_desc_call` | lisp/nelisp-cc-fxir-native.el:1684 | 0 / 0 / 0.000% | 3 / 129 / 0.000% | 0 / 0 / 0.000% | 507 / 21,801 / 0.009% | 7,302 / 313,986 / 0.040% |
| `nl_apply_function_w` | scripts/nelisp-standalone-build.el:71568 | 0 / 0 / 0.000% | 2,107 / 46,354 / 0.037% | 0 / 0 / 0.000% | 6,574 / 144,628 / 0.063% | 13,898 / 305,756 / 0.039% |
| `nl_n4_pop_names_raw` | scripts/nelisp-standalone-build.el:67241 | 0 / 0 / 0.000% | 2 / 60 / 0.000% | 0 / 0 / 0.000% | 9,524 / 285,720 / 0.124% | 4,386 / 131,580 / 0.017% |
| `wf_bytecode_function_result_w` | scripts/nelisp-standalone-build.el:27359 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 501 / 97,198 / 0.042% | 1,452 / 284,544 / 0.036% |
| `m5_fx_callout` | scripts/nelisp-standalone-build.el:34046 | 0 / 0 / 0.000% | 11 / 1,827 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,559 / 284,181 / 0.036% |
| `nl_sb_restore_list` | scripts/nelisp-standalone-build.el:71468 | 0 / 0 / 0.000% | 2 / 248 / 0.000% | 0 / 0 / 0.000% | 504 / 62,496 / 0.027% | 2,196 / 272,304 / 0.034% |
| `nl_n4_bind_declared_deep` | scripts/nelisp-standalone-build.el:71510 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 4,028 / 245,708 / 0.106% | 0 / 0 / 0.000% |
| `m5_fx_apply_copy_words` | lisp/nelisp-cc-fx-call-primitives.el:2312, scripts/nelisp-standalone-build.el:47306 | 0 / 0 / 0.000% | 2,003 / 230,533 / 0.184% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_try_signal` | scripts/nelisp-standalone-build.el:26748 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 720 / 219,600 / 0.028% |
| `nl_sb_bind` | scripts/nelisp-standalone-build.el:71229 | 0 / 0 / 0.000% | 2 / 180 / 0.000% | 0 / 0 / 0.000% | 504 / 45,360 / 0.020% | 2,196 / 197,838 / 0.025% |
| `nl_n4_state` | scripts/nelisp-standalone-build.el:70718 | 0 / 0 / 0.000% | 20 / 320 / 0.000% | 2 / 32 / 0.000% | 3,537 / 56,592 / 0.024% | 11,779 / 188,464 / 0.024% |
| `wf_bytecode_unwind_step` | scripts/nelisp-standalone-build.el:26524 | 0 / 0 / 0.000% | 3 / 156 / 0.000% | 0 / 0 / 0.000% | 508 / 76,708 / 0.033% | 2,166 / 183,912 / 0.023% |
| `nelisp_cons_construct` | lisp/nelisp-cc-cons-construct.el:21 | 0 / 0 / 0.000% | 33 / 1,023 / 0.001% | 0 / 0 / 0.000% | 5,025 / 155,775 / 0.067% | 5,832 / 180,792 / 0.023% |
| `nl_word_payload` | scripts/nelisp-standalone-build.el:7301 | 0 / 0 / 0.000% | 182 / 2,550 / 0.002% | 0 / 0 / 0.000% | 2,035 / 28,498 / 0.012% | 12,844 / 179,816 / 0.023% |
| `wf_bytecode_switch_find` | scripts/nelisp-standalone-build.el:26159 | 0 / 0 / 0.000% | 23 / 3,591 / 0.003% | 0 / 0 / 0.000% | 2 / 352 / 0.000% | 726 / 167,707 / 0.021% |
| `nl_eic_funcall_words` | scripts/nelisp-standalone-build.el:71984 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 720 / 146,880 / 0.019% |
| `nl_sb_mirror_only_p` | scripts/nelisp-standalone-build.el:71359 | 0 / 0 / 0.000% | 1 / 65 / 0.000% | 0 / 0 / 0.000% | 1,518 / 98,670 / 0.043% | 2,190 / 142,350 / 0.018% |
| `nl_sb_restore_one` | scripts/nelisp-standalone-build.el:71425 | 0 / 0 / 0.000% | 2 / 128 / 0.000% | 0 / 0 / 0.000% | 504 / 32,256 / 0.014% | 2,196 / 140,544 / 0.018% |
| `nl_cons_car_word` | scripts/nelisp-standalone-build.el:7290 | 0 / 0 / 0.000% | 2,033 / 73,188 / 0.059% | 0 / 0 / 0.000% | 4,121 / 137,312 / 0.059% | 2,232 / 72,366 / 0.009% |
| `wf_bytecode_aux_frame` | scripts/nelisp-standalone-build.el:28885 | 0 / 0 / 0.000% | 4 / 376 / 0.000% | 1 / 94 / 0.000% | 512 / 48,128 / 0.021% | 1,452 / 136,488 / 0.017% |
| `nl_apply_builtin_frame_w` | scripts/nelisp-standalone-build.el:46447 | 0 / 0 / 0.000% | 18 / 1,080 / 0.001% | 0 / 0 / 0.000% | 1,511 / 128,300 / 0.055% | 36 / 2,160 / 0.000% |
| `wf_bytecode_w_assq_fast` | scripts/nelisp-standalone-build.el:27520 | 0 / 0 / 0.000% | 1 / 569 / 0.000% | 0 / 0 / 0.000% | 518 / 128,102 / 0.055% | 6 / 5,022 / 0.001% |
| `nl_sb_set` | scripts/nelisp-standalone-build.el:71415 | 0 / 0 / 0.000% | 2 / 116 / 0.000% | 0 / 0 / 0.000% | 504 / 29,232 / 0.013% | 2,196 / 127,338 / 0.016% |
| `nl_n4_op_view` | scripts/nelisp-standalone-build.el:70907 | 0 / 0 / 0.000% | 11 / 209 / 0.000% | 0 / 0 / 0.000% | 6,507 / 123,633 / 0.053% | 3,738 / 71,022 / 0.009% |
| `nc_list_call` | lisp/nelisp-cc-fxir-native.el:1719 | 0 / 0 / 0.000% | 3 / 165 / 0.000% | 0 / 0 / 0.000% | 500 / 27,500 / 0.012% | 2,220 / 122,100 / 0.015% |
| `wf_bytecode_arglist_shape` | scripts/nelisp-standalone-build.el:27056 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 508 / 83,312 / 0.036% | 720 / 118,080 / 0.015% |
| `nc_call3` | lisp/nelisp-cc-fxir-native.el:1772 | 0 / 0 / 0.000% | 5 / 190 / 0.000% | 0 / 0 / 0.000% | 14 / 532 / 0.000% | 3,105 / 117,990 / 0.015% |
| `nl_apply_builtin_frame_sid_w` | scripts/nelisp-standalone-build.el:46455 | 0 / 0 / 0.000% | 2,003 / 102,090 / 0.082% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `nl_n4_record` | scripts/nelisp-standalone-build.el:70735 | 0 / 0 / 0.000% | 58 / 870 / 0.001% | 0 / 0 / 0.000% | 6,544 / 98,160 / 0.042% | 3,726 / 55,890 / 0.007% |
| `nl_val_load` | lisp/nelisp-cc-val-load.el:101 | 0 / 0 / 0.000% | 4 / 64 / 0.000% | 0 / 0 / 0.000% | 6,011 / 96,176 / 0.042% | 4,410 / 70,560 / 0.009% |
| `wf_bytecode_aux_new` | scripts/nelisp-standalone-build.el:28959 | 0 / 0 / 0.000% | 4 / 240 / 0.000% | 1 / 60 / 0.000% | 512 / 30,720 / 0.013% | 1,452 / 87,120 / 0.011% |
| `wf_bytecode_condition_member` | scripts/nelisp-standalone-build.el:26646 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 57,500 / 0.025% | 720 / 82,800 / 0.010% |
| `wf_bytecode_condition_property` | scripts/nelisp-standalone-build.el:26665 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 53,500 / 0.023% | 720 / 77,040 / 0.010% |
| `wf_arg_ptr` | scripts/nelisp-standalone-build.el:15572 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,482 / 72,744 / 0.009% |
| `wf_bytecode_amp_kind` | scripts/nelisp-standalone-build.el:27031 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,016 / 46,736 / 0.020% | 1,440 / 66,240 / 0.008% |
| `nl_sb_migrated_default_vector` | lisp/nelisp-cc-frame-stack-find.el:301 | 0 / 0 / 0.000% | 2 / 54 / 0.000% | 0 / 0 / 0.000% | 504 / 13,608 / 0.006% | 2,196 / 59,292 / 0.008% |
| `wf_bytecode_w_unbound_p` | scripts/nelisp-standalone-build.el:27729 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 4 / 112 / 0.000% | 2,166 / 58,482 / 0.007% |
| `nl_ent_ptr` | scripts/nelisp-standalone-build.el:7998 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,003 / 55,599 / 0.024% | 732 / 36,600 / 0.005% |
| `wf_bytecode_scratch` | scripts/nelisp-standalone-build.el:27844 | 0 / 0 / 0.000% | 67 / 1,736 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,728 / 53,760 / 0.007% |
| `wf_bytecode_function_w` | scripts/nelisp-standalone-build.el:27347 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 501 / 17,535 / 0.008% | 1,452 / 50,820 / 0.006% |
| `nc_call0` | lisp/nelisp-cc-fxir-native.el:1762 | 0 / 0 / 0.000% | 2,002 / 48,048 / 0.038% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 72 / 1,728 / 0.000% |
| `nl_abi_lookup_to_rc` | scripts/nelisp-standalone-build.el:8040 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 2 / 66 / 0.000% | 1,451 / 47,883 / 0.006% |
| `wf_bytecode_note_jit_install` | scripts/nelisp-standalone-build.el:27239 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 30,500 / 0.013% | 726 / 44,286 / 0.006% |
| `wf_write_int_w` | scripts/nelisp-standalone-build.el:16108 | -10 / -200 / -0.000% | 2,047 / 40,940 / 0.033% | -15 / -300 / -0.001% | 496 / 9,920 / 0.004% | 1,117 / 22,340 / 0.003% |
| `nl_vci_box` | lisp/nelisp-cc-val-load.el:114 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 14,000 / 0.006% | 1,446 / 40,488 / 0.005% |
| `m5_fx_take` | scripts/nelisp-standalone-build.el:34334 | 0 / 0 / 0.000% | 4,001 / 36,009 / 0.029% | 0 / 0 / 0.000% | 32 / 288 / 0.000% | 168 / 1,512 / 0.000% |
| `bf_sig_copy32` | scripts/nelisp-standalone-build.el:19142 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,440 / 36,000 / 0.005% |
| `wf_bytecode_try_jit_frame_w` | scripts/nelisp-standalone-build.el:27242 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 501 / 9,526 / 0.004% | 1,452 / 32,688 / 0.004% |
| `nl_ent_set` | scripts/nelisp-standalone-build.el:7528 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 726 / 32,670 / 0.004% |
| `wf_bytecode_error_conditions_w` | scripts/nelisp-standalone-build.el:26683 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 20,500 / 0.009% | 720 / 29,520 / 0.004% |
| `wf_bytecode_vector_primitive` | scripts/nelisp-standalone-build.el:25006 | 0 / 0 / 0.000% | 231 / 24,079 / 0.019% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `nl_n4_args_view` | scripts/nelisp-standalone-build.el:70916 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 2,009 / 22,099 / 0.010% | 0 / 0 / 0.000% |
| `wf_bytecode_condition_matches` | scripts/nelisp-standalone-build.el:26689 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 21,000 / 0.009% | 0 / 0 / 0.000% |
| `nl_word_canon` | scripts/nelisp-standalone-build.el:7391 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,051 / 14,714 / 0.006% | 1,482 / 20,748 / 0.003% |
| `wf_bytecode_flat_path_int_cell` | scripts/nelisp-standalone-build.el:25412 | 0 / 0 / 0.000% | 1 / 27 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 726 / 19,602 / 0.002% |
| `nl_word_canon_view` | scripts/nelisp-standalone-build.el:7413 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 500 / 18,000 / 0.008% | 0 / 0 / 0.000% |
| `nl_n4_list_word` | scripts/nelisp-standalone-build.el:70902 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1,011 / 17,227 / 0.007% | 0 / 0 / 0.000% |
| `nl_vector_slot_word` | scripts/nelisp-standalone-build.el:7425 | 0 / 0 / 0.000% | 7 / 175 / 0.000% | 0 / 0 / 0.000% | 573 / 13,325 / 0.006% | 738 / 16,998 / 0.002% |
| `wf_bytecode_small_arithmetic` | scripts/nelisp-standalone-build.el:25112 | 0 / 0 / 0.000% | 125 / 13,716 / 0.011% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 12 / 552 / 0.000% |
| `nl_bind_frame_param` | scripts/nelisp-standalone-build.el:41288 | 0 / 0 / 0.000% | 12 / 1,815 / 0.001% | 0 / 0 / 0.000% | 78 / 11,724 / 0.005% | 24 / 3,690 / 0.000% |
| `nelisp_eval_call_with_err_w` | scripts/nelisp-standalone-build.el:66678 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 516 / 10,916 / 0.005% | 0 / 0 / 0.000% |
| `nl_n4_nil_view` | scripts/nelisp-standalone-build.el:70913 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 720 / 10,080 / 0.001% |
| `nc_list_words` | lisp/nelisp-cc-fxir-native.el:1791 | 0 / 0 / 0.000% | 1 / 149 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 97 / 10,013 / 0.001% |
| `wf_bytecode_fast_slot` | scripts/nelisp-standalone-build.el:25073 | 0 / 0 / 0.000% | 210 / 6,855 / 0.005% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_varbind` | scripts/nelisp-standalone-build.el:26272 | 0 / 0 / 0.000% | 2 / 544 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 24 / 6,546 / 0.001% |
| `wf_bytecode_call_enter` | scripts/nelisp-standalone-build.el:28672 | 0 / 0 / 0.000% | 4 / 500 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 48 / 6,000 / 0.001% |
| `wf_bytecode_call_named_value` | scripts/nelisp-standalone-build.el:24966 | 0 / 0 / 0.000% | 21 / 2,688 / 0.002% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 12 / 960 / 0.000% |
| `wf_bytecode_boxed_op` | scripts/nelisp-standalone-build.el:28245 | 0 / 0 / 0.000% | 15 / 2,445 / 0.002% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_w_call_words` | scripts/nelisp-standalone-build.el:28144 | 0 / 0 / 0.000% | 5 / 1,611 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 6 / 2,178 / 0.000% |
| `wf_bytecode_w_boxed` | scripts/nelisp-standalone-build.el:28223 | 0 / 0 / 0.000% | 15 / 1,760 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `nl_record_slot_word` | scripts/nelisp-standalone-build.el:7427 | 0 / 0 / 0.000% | 6 / 138 / 0.000% | 0 / 0 / 0.000% | 70 / 1,610 / 0.001% | 12 / 276 / 0.000% |
| `wf_bytecode_call_primitive_slow` | scripts/nelisp-standalone-build.el:25246 | 0 / 0 / 0.000% | 21 / 1,554 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 12 / 1,212 / 0.000% |
| `wf_bytecode_literal_value_w` | scripts/nelisp-standalone-build.el:27326 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 6 / 1,386 / 0.000% |
| `wf_bytecode_build_args` | scripts/nelisp-standalone-build.el:24927 | 0 / 0 / 0.000% | 15 / 1,260 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_w_tag` | scripts/nelisp-standalone-build.el:27658 | 0 / 0 / 0.000% | 2 / 44 / 0.000% | 0 / 0 / 0.000% | 40 / 856 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_apply_words` | scripts/nelisp-standalone-build.el:28015 | 0 / 0 / 0.000% | 3 / 747 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `nl_directcall_list_words` | scripts/nelisp-standalone-build.el:73074 | 0 / 0 / 0.000% | 3 / 732 / 0.001% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_try_legacy_apply_words` | scripts/nelisp-standalone-build.el:27989 | 0 / 0 / 0.000% | 3 / 618 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_unbind` | scripts/nelisp-standalone-build.el:26312 | 0 / 0 / 0.000% | 1 / 41 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 18 / 606 / 0.000% |
| `wf_word_store_out` | scripts/nelisp-standalone-build.el:19267 | 0 / 0 / 0.000% | 2 / 36 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 24 / 474 / 0.000% |
| `nl_eic_apply_words` | scripts/nelisp-standalone-build.el:72074 | 0 / 0 / 0.000% | 1 / 455 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 1 / 455 / 0.000% |
| `nl_eval_arg_list_w` | lisp/nelisp-cc-evalport-combiner-arglist.el:15 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 7 / 322 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_run_cleanup` | scripts/nelisp-standalone-build.el:26374 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 6 / 264 / 0.000% |
| `wf_bytecode_w_builder` | scripts/nelisp-standalone-build.el:27646 | 0 / 0 / 0.000% | 15 / 240 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |
| `wf_bytecode_w_text_op` | scripts/nelisp-standalone-build.el:28214 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 6 / 150 / 0.000% |
| `nl_apply_function` | lisp/nelisp-cc-evalport-combiner-apply.el:7, scripts/nelisp-standalone-build.el:71571 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 4 / 136 / 0.000% | 0 / 0 / 0.000% |
| `nl_word_clone` | scripts/nelisp-standalone-build.el:7419 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 6 / 90 / 0.000% |
| `wf_bytecode_poll` | scripts/nelisp-standalone-build.el:27875 | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 2 / 40 / 0.000% |
| `wf_bytecode_w_int` | scripts/nelisp-standalone-build.el:27450 | 0 / 0 / 0.000% | 3 / 24 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% | 0 / 0 / 0.000% |

| Row | Caller | Conversion | Calls above control |
|---|---|---|---:|
| mapc | `m5_fx_callout_resolve` | `nl_val_clone_into` | 2,000 |
| mapc | `wf_prod_w__af0` | `m5_fx_word_ptr` | 6 |
| mapc | `wf_prod_w__af0` | `nl_val_tag` | 6 |
| mapc | `wf_prod_w__af0` | `wf_write_int_w` | 3 |
| mapc | `nl_autoload_cell_p` | `nl_cons_car_ptr` | 1 |
| mapc | `nl_autoload_cell_p` | `nl_word_data` | 1 |
| la | `m5_fx_word_ptr` | `nl_sexp_clone_into` | 14,541 |
| la | `nl_apply_builtin_frame_leaf_180_w` | `m5_fx_word_ptr` | 8,004 |
| la | `nl_directcall_run` | `m5_fx_word_ptr` | 5,997 |
| la | `nl_apply_closure_or_lambda_w` | `nl_cons_car_ptr` | 4,034 |
| la | `nl_apply_builtin_frame_leaf_262_w` | `nl_val_tag` | 4,017 |
| la | `m5_fx_globals_run` | `nl_val_clone_into` | 4,004 |
| la | `nl_n4_apply_raw_w` | `nl_word_data` | 2,329 |
| la | `nl_n4_apply_raw_w` | `nl_cons_car_ptr` | 2,121 |
| la | `nl_apply_closure_or_lambda_w` | `nl_cons_cdr_ptr` | 2,017 |
| la | `nl_apply_builtin_frame_leaf_180_w` | `nl_val_tag` | 2,003 |
| sl | `m5_fx_callout_resolve` | `nl_val_clone_into` | 20,000 |
| sl | `wf_prod_w__af0` | `m5_fx_word_ptr` | 2 |
| sl | `wf_prod_w__af0` | `nl_val_tag` | 2 |
| sl | `nl_autoload_cell_p` | `nl_cons_car_ptr` | 1 |
| sl | `nl_autoload_cell_p` | `nl_word_data` | 1 |
| sl | `wf_prod_w__af0` | `wf_write_int_w` | 1 |
| pe | `nelisp_frame_local_special_walk` | `nl_vector_slot_ptr` | 30,315 |
| pe | `nl_record_set_slot` | `nl_val_clone_into` | 28,868 |
| pe | `nl_n4_apply_raw_w` | `nl_word_data` | 27,584 |
| pe | `nl_val_clone_into` | `nl_val_clone_legacy` | 23,148 |
| pe | `nelisp_frame_stack_ensure_capacity_unchecked` | `nl_record_slot_ptr` | 19,188 |
| pe | `nl_consbox_set_car` | `nl_val_clone_into` | 19,101 |
| pe | `nl_consbox_set_cdr` | `nl_val_clone_into` | 19,089 |
| pe | `nl_val_clone_legacy` | `nl_vci_scalar` | 17,616 |
| pe | `nelisp_frame_list_prepend` | `nl_val_clone_into` | 16,112 |
| pe | `m5_fx_word_ptr` | `nl_sexp_clone_into` | 15,117 |
| sk | `nelisp_reader_dispatch` | `nl_word_data` | 162,714 |
| sk | `nelisp_reader_lex_one` | `nl_word_data` | 127,590 |
| sk | `nl_consbox_set_cdr` | `nl_val_clone_into` | 100,032 |
| sk | `nelisp_reader_dispatch` | `nl_val_tag` | 70,272 |
| sk | `nl_apply_builtin_frame_leaf_239_w` | `nl_val_tag` | 63,294 |
| sk | `nelisp_reader_lex_atom` | `nl_word_data` | 57,126 |
| sk | `nl_apply_builtin_frame_leaf_66_w` | `m5_fx_word_ptr` | 56,436 |
| sk | `m5_fx_word_ptr` | `nl_sexp_clone_into` | 46,690 |
| sk | `nl_consbox_set_car` | `nl_val_clone_into` | 38,724 |
| sk | `nl_apply_do_globals_op_w` | `nl_cons_car_ptr` | 38,160 |

| `nl_val_clone_into` route | mapc | la | sl | pe | sk |
|---|---:|---:|---:|---:|---:|
| Tagged-word stores | 2,000 | 6,114 | 20,000 | 90,950 | 144,661 |
| Aligned-view branch entries / body self Ir / share | 0 / 0 / 0.000% | 112 / 5,107 / 0.004% | 0 / 0 / 0.000% | 47,780 / 1,622,953 / 0.702% | 60,180 / 3,058,380 / 0.387% |

The r102 `sl` fast binding path accounts for 2,680,000 self Ir in `wf_bytecode_w_lean_bind` and 520,000 in `wf_bytecode_w_lean_store`. The 20,000 calls through `nl_val_clone_into` all took its tagged-word branch. The boxed opcode bridge was observed on `la`, with 1,760 self Ir in `wf_bytecode_w_boxed` and 2,445 in `wf_bytecode_boxed_op`. The `sk` bytecode loop and tree activation have substantial staging self Ir, but that total does not isolate conversions. These observations do not establish a row speedup for changing routing.

The `mapc` bottleneck remains `wf_cb_prim_call`. The largest aligned-view share among these rows is `pe`, with 1,622,953 exclusive instructions in the aligned branch of `nl_val_clone_into`. The branch counts come from the tagged store at `nl_val_clone_into+0x29` and the aligned branch entry at `+0x3d`. The aligned branch cost excludes the shared entry and epilogue.
