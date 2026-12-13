# First Japanese language-environment call on r107

Measured NeLisp at `8e28d640b36819c2d3b341b7ed07f68ed0c10808` against
GNU Emacs 31.1 configured without X or native compilation. NeLisp used a fresh
flat runtime dump and called `nemacs-runtime-dump-reinit` before the fixture.
GNU ran with `-Q --batch`. The probes used a scratch HOME, Callgrind 3.24.0
and CPUs 0–4 on the cloud host. The NeLisp binary and dump SHA-256 digests
were `7aceb8508b22002cab6fc428da2b5a4b77194db7de19bcd9ee8e8eba18f3bd71`
and `d6078facc038f4a7f420fff7ab62fb4dbba33962533315e20a8f3162ea0755b8`.

The fresh-process instruction row subtracts a zero-call run from a one-call
run. The steady row warms both languages before both runs, then alternates
Japanese and English for 1,000 calls in the nonzero run.

| Row | NeLisp Ir per call | GNU Ir per call |
| --- | ---: | ---: |
| First call | 723,183,815 | 24,659,100 |
| Steady alternating | 5,053,982 | 1,315,590 |

For attribution, function-cell wrappers marked Callgrind intervals at the
Lisp call boundaries. The `N=0` callee controls executed the same calls with
collection disabled during their bodies. The `N=1` counts subtract those
boundary controls. Callees below are inclusive and nested rows overlap.
The attributed totals were 695,244,518 Ir on NeLisp and 24,985,776 on GNU.
Use the unwrapped row for the total because wrapping changes dispatch on
both engines.

| Callee | Calls, NeLisp / GNU | NeLisp Ir | GNU Ir |
| --- | ---: | ---: | ---: |
| `require` of `japan-util` | 1 / 1 | 168,630,553 | 10,360,956 |
| Loader inside `require` | 1 / 1 | 168,261,837 | 10,273,543 |
| `setup-japanese-environment-internal` | 1 / 1 | 512,856,408 | 13,243,270 |
| `use-cjk-char-width-table` | 1 / 1 | 510,301,800 | 13,190,566 |
| `map-charset-chars` | 2 / 2 | 454,280,023 | 12,707,121 |
| NeLisp's `emacs-cc-charset--encoder-runs` | 2 / — | 400,617,064 | — |
| `optimize-char-table` | 2 / 2 | 28,269,436 | 167,668 |
| `reset-language-environment` | 1 / 1 | 3,869,014 | 334,612 |
| `set-language-environment-coding-systems` | 1 / 1 | 1,119,822 | 78,767 |
| `set-coding-system-priority` | 3 / 3 | 3,251,742 | 12,996 |
| `set-language-environment-charset` | 1 / 1 | 7,288,198 | 539,898 |
| `set-charset-priority` | 2 / 2 | 4,916,876 | 715,542 |
| `set-language-environment-nonascii-translation` | 1 / 1 | 166,888 | 45,768 |
| `set-language-environment-input-method` | 1 / 1 | 164,206 | 45,978 |
| `set-default-coding-systems` | 3 / 3 | 1,632,637 | 34,379 |
| `prefer-coding-system` | 1 / 1 | 2,150,535 | 35,887 |
| `run-hooks` for exit and set | 2 / 2 | 29,814 | 4,682 |
| `force-mode-line-update` | 1 / 1 | 10,677 | 2,279 |
| `set-language-environment-unibyte`, `activate-input-method` | 0 / 0 | 0 | 0 |
| `set-keyboard-coding-system`, `set-terminal-coding-system` | 0 / 0 | 0 | 0 |
| `set-fontset-font` | 0 / 0 | 0 | 0 |

Both engines add exactly `japan-util`. NeLisp loads the vendored `.el` and
GNU's `Frequire` calls `Fload` on its installed `.elc`. The charset registry
and the language driver are already in both dumps. NeLisp's JIS X 0208
deunifier and CP932 encoder tables are also present before the call. Their
first range enumerations rebuild lists by walking the char-table topology.
GNU's width setup traverses the mapping in C. The GNU `map_charset_chars`
subtree includes 8.74 million Ir in `load_charset` and its callees.

The three largest disjoint NeLisp costs are deriving the encoder ranges
(400.62 million Ir), loading `japan-util` (168.63 million Ir), and scanning
the ranges and applying width updates inside `map-charset-chars` (53.66
million Ir after subtracting range derivation). Optimizing the two new width
tables costs another 28.27 million Ir. Coding priority changes occur three
times at the reset, language coding setup, and Japanese preference boundaries.
Charset priorities change twice, with one call handling the Japanese
charset list.

The hooks have no registered functions in this fixture. Input-method setup
selects the default name, and the coding calls update the defaults for
keyboard and terminal commands. The call neither activates an input method
nor reconfigures the live keyboard, terminal, or a graphical fontset.

## Follow-up attribution

Separate Callgrind boundary pairs on the same r107 dump reproduce the
coordinator's expensive paths. Counts are outermost activations of each
wrapped function. For recursive functions, Ir includes their descendants.

| Callee | Outermost calls | NeLisp Ir | GNU Ir |
| --- | ---: | ---: | ---: |
| `emacs-char-table--topology-runs` | 2 | 389,357,546 | — |
| `put-char-code-property` | 767 | 70,274,379 | 2,221,057 |
| `nelisp--fxc-comp` | 12 | 39,912,190 | — |
| `emacs-char-table--owner-optimize-node` | 3 | 30,929,963 | — |

The zero-call control with `NELISP_FX_TRACE` recorded no named lazy FX
compilations. The one-call run recorded nine, totaling 30.42 ms in
`nelisp--fx-register` and its retry path. The encoder took 15.06 ms and the
CJK width-table driver took 8.58 ms of that total. The trace counts named
registrations, while the Callgrind row counts outer entries into the recursive
FX expression compiler. The trace and boundary pair both attribute the
increment to executing the language form.

r107 includes the GC lane's final-bake reset of the generic weak run cache.
The width preparation retains the results of the two bounded Japanese scans.
Each prepared scan is keyed to the original charset and encoder or deunifier
table. The normal range walker handles requests with different bounds or a
replacement table.
