# Major-mode indentation census

r67 (`cd6e90d50`), Callgrind 3.24.0.

| Mode | Row | Baseline Ir per line at 140 lines | Ir at 60 lines | Ir at 600 lines | 600 / 60 |
| --- | --- | ---: | ---: | ---: | ---: |
| py | `ipy` | 1,111,734,660 | 419,064,835 | 4,091,310,860 | 9.7630× |
| js | `ijs` | 1,267,742,750 | 520,062,397 | 4,457,553,264 | 8.5712× |
| cc | `icc` | 7,069,506,410 | 2,817,823,581 | 28,183,566,272 | 10.0019× |

Baseline is the median of 3 fresh 1-iteration minus 0-iteration pairs. Scaling uses primed mode caches and the penultimate line.

## Exclusive primitive split at 140 lines

| Primitive | py Ir (%) | js Ir (%) | cc Ir (%) |
| --- | ---: | ---: | ---: |
| `parse-partial-sexp` | 154,403,255 (13.78%) | 232,469,845 (18.20%) | 232,541,803 (3.27%) |
| `forward-comment` | 865,688,858 (77.24%) | 866,644,686 (67.85%) | 5,254,587,080 (73.84%) |
| `syntax-ppss` | 13,143,168 (1.17%) | 4,301,514 (0.34%) | 125,571 (<0.01%) |
| `char-syntax` | 0 (0.00%) | 0 (0.00%) | 0 (0.00%) |
| Regexp search and match | 20,003,370 (1.78%) | 52,285,312 (4.09%) | 247,122,958 (3.47%) |
| Text properties | 1,065,734 (0.10%) | 4,501,512 (0.35%) | 21,640,052 (0.30%) |
| Other | 66,465,022 (5.93%) | 117,091,076 (9.17%) | 1,360,207,607 (19.11%) |

## Top 10 functions by self Ir

Unwrapped first indentation at 140 lines. Callgrind contexts for the same function are summed.

### py

| Rank | Function | Tier | Source | Self Ir | Share |
| ---: | --- | --- | --- | ---: | ---: |
| 1 | `m5_fx_run_body` | FXIR VM | `scripts/nelisp-standalone-build.el:35208` | 282,605,402 | 25.42% |
| 2 | `m5_fx_call_subr_resolved` | FXIR VM | `scripts/nelisp-standalone-build.el:46469` | 81,950,324 | 7.37% |
| 3 | `nl_n4_push_words` | Native runtime | `scripts/nelisp-standalone-build.el:70169` | 46,746,035 | 4.21% |
| 4 | `nl_subr_argv_call` | Native runtime | `scripts/nelisp-standalone-build.el:71977` | 37,241,158 | 3.35% |
| 5 | `nl_directcall_invoke_id` | Native runtime | `scripts/nelisp-standalone-build.el:72671` | 32,310,342 | 2.91% |
| 6 | `bf_nemacs_char_table_owned_vector_p` | Native runtime | `scripts/nelisp-standalone-build.el:39526` | 30,206,219 | 2.72% |
| 7 | `m5_fx_callout_prepared` | FXIR VM | `scripts/nelisp-standalone-build.el:33805` | 28,164,774 | 2.53% |
| 8 | `wf_bytecode_w_local_read` | Bytecode VM | `scripts/nelisp-standalone-build.el:28791` | 25,393,374 | 2.28% |
| 9 | `nl_lct_owner_ref_depth` | Native runtime | `scripts/nelisp-standalone-build.el:39700` | 23,850,937 | 2.15% |
| 10 | `nl_directcall_run` | Native runtime | `scripts/nelisp-standalone-build.el:72142` | 22,414,801 | 2.02% |

### js

| Rank | Function | Tier | Source | Self Ir | Share |
| ---: | --- | --- | --- | ---: | ---: |
| 1 | `m5_fx_run_body` | FXIR VM | `scripts/nelisp-standalone-build.el:35208` | 333,354,602 | 26.30% |
| 2 | `m5_fx_call_subr_resolved` | FXIR VM | `scripts/nelisp-standalone-build.el:46469` | 100,577,245 | 7.93% |
| 3 | `nl_n4_push_words` | Native runtime | `scripts/nelisp-standalone-build.el:70169` | 53,504,498 | 4.22% |
| 4 | `nl_subr_argv_call` | Native runtime | `scripts/nelisp-standalone-build.el:71977` | 44,347,740 | 3.50% |
| 5 | `nl_directcall_invoke_id` | Native runtime | `scripts/nelisp-standalone-build.el:72671` | 37,362,761 | 2.95% |
| 6 | `bf_nemacs_char_table_owned_vector_p` | Native runtime | `scripts/nelisp-standalone-build.el:39526` | 30,077,857 | 2.37% |
| 7 | `m5_fx_callout_prepared` | FXIR VM | `scripts/nelisp-standalone-build.el:33805` | 28,949,791 | 2.28% |
| 8 | `wf_bytecode_w_local_read` | Bytecode VM | `scripts/nelisp-standalone-build.el:28791` | 26,900,250 | 2.12% |
| 9 | `nl_directcall_run` | Native runtime | `scripts/nelisp-standalone-build.el:72142` | 24,975,754 | 1.97% |
| 10 | `nl_lct_owner_ref_depth` | Native runtime | `scripts/nelisp-standalone-build.el:39700` | 23,551,521 | 1.86% |

### cc

| Rank | Function | Tier | Source | Self Ir | Share |
| ---: | --- | --- | --- | ---: | ---: |
| 1 | `m5_fx_run_body` | FXIR VM | `scripts/nelisp-standalone-build.el:35208` | 1,692,340,066 | 23.94% |
| 2 | `m5_fx_call_subr_resolved` | FXIR VM | `scripts/nelisp-standalone-build.el:46469` | 454,915,468 | 6.43% |
| 3 | `nl_n4_push_words` | Native runtime | `scripts/nelisp-standalone-build.el:70169` | 291,540,459 | 4.12% |
| 4 | `m5_fx_callout_prepared` | FXIR VM | `scripts/nelisp-standalone-build.el:33805` | 207,324,851 | 2.93% |
| 5 | `bf_nemacs_char_table_owned_vector_p` | Native runtime | `scripts/nelisp-standalone-build.el:39526` | 204,012,001 | 2.89% |
| 6 | `nl_subr_argv_call` | Native runtime | `scripts/nelisp-standalone-build.el:71977` | 203,119,647 | 2.87% |
| 7 | `nl_directcall_invoke_id` | Native runtime | `scripts/nelisp-standalone-build.el:72671` | 184,365,006 | 2.61% |
| 8 | `wf_bytecode_w_local_read` | Bytecode VM | `scripts/nelisp-standalone-build.el:28791` | 176,054,454 | 2.49% |
| 9 | `emacs-char-table-ref (nc_12037)` | Native-compiled Lisp | `packages/emacs-lib-core/src/emacs-char-table.el:923` | 158,163,473 | 2.24% |
| 10 | `nl_alloc_bytes` | Native runtime | `scripts/nelisp-standalone-build.el:1832` | 138,378,183 | 1.96% |
