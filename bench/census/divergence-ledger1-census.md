# GNU divergence census at r107

Base `8e28d640b36819c2d3b341b7ed07f68ed0c10808`. Classes are **a** intentional,
**b** defect to fix, **c** environment or platform prerequisite and **d** no
behavioural difference. Counts below measure the units named in each row.
The same difference can appear in several sources.

## Par rows

There are 373 `test/par-*.el` files, 367 paired goldens and 360
rows selected by the dump runner. GNU Emacs 31.1 `-Q` in fresh per-row
directories reproduced 339 of 360 on a headless build without native comp,
before staging the required vendor bytecode. The 21 remaining comparisons
are listed below with their prerequisites. The dump runner's comparison
rules are at `tools/ai/selfgate/run-par-dump-rows.py:27–33,61–75`.
Scope-specific fixtures and opted-out files are still counted here.

| Class | Count | Source and finding |
| --- | ---: | --- |
| b | 3 files | `tools/ai/selfgate/par-known-failures.txt:3–5`, the lane self-gate failure allowlist from r58. |
| b | 3 files | `test/par-nested-env.el:4–6,15`, `test/par-nested-env2.el:3–8,12–15,31–35`, `test/par-startup.el:20–30,53`. Captured environment marker omission, order, duplication or trimming is masked, omitted, or tolerated. The headless GNU replay reproduced the three checked-in GNU goldens. |
| b | 1 older output fixture | `test/par-nested-env2.old4983:1`; an old NeLisp binary is the declared reference for the KD cases in `test/par-nested-env2.el:3–8`. |
| d | 2 stale case labels | `test/par-regfix.el:43–44`, `test/par-regfix.gnu:38–39`. The checked-in answers match GNU 31.1. |
| d | 1 stale cross-reference | `test/par-fxenv.el:2`; `test/par-condcase-kd.el:2` now explicitly uses the GNU answer. |
| d | 1 alternate harness | `test/par-startup-init.el:3–7` runs under `test/par-startup-init.sh:2–4`, outside the dump runner. |
| d | 6 unpaired files | Model, compiler fixtures or microbenchmarks without a GNU golden. |
| d | 6 suffix exclusions | Five timing or coverage probes plus `par-regexp-fixed-cost`, which has a semantic GNU golden but is omitted by the shared suffix rule. The threshold in `test/par-defvar-rle-cost.el:2–4` explicitly expects a different wall-clock result. |
| c | 21 first-replay exceptions | 15 require a native-comp GNU build, 4 need vendor bytecode, and 2 need a GUI/image-capable build. A difference in this replay is insufficient to establish a non-GNU golden. |

Skipped or unpaired inputs, class **d**:

- `test/par-comp-limple-arithmetic.el:1`
- `test/par-comp-limple-direct.el:1`
- `test/par-comp-limple-list.el:1`
- `test/par-comp-limple-safepoints.el:1`
- `test/par-ct-ascii-bulk.el:1`
- `test/par-defvar-rle-cost.el:1`
- `test/par-forward-word-perbuf-time.el:1`
- `test/par-functionp-time.el:1`
- `test/par-fxshape-cov.el:1`
- `test/par-nested-env-model.el:1`
- `test/par-regexp-fixed-cost.el:1`
- `test/par-save-excursion-time.el:1`

First GNU replay prerequisites, class **c**:

- `test/par-bytecode-image-after-load.el:1` and `test/par-bytecode-image-after-load.gnu:1` require vendor bytecode.
- `test/par-bytecode-image.el:1` and `test/par-bytecode-image.gnu:1` require vendor bytecode.
- `test/par-comp-limple-unit.el:1` and `test/par-comp-limple-unit.gnu:1` require a native-comp oracle.
- `test/par-comp-subr-x-census.el:1` and `test/par-comp-subr-x-census.gnu:1` require a native-comp oracle.
- `test/par-cus-start.el:1` and `test/par-cus-start.gnu:1` require a GUI/image-capable oracle.
- `test/par-elc-load.el:1` and `test/par-elc-load.gnu:1` require vendor bytecode.
- `test/par-init-image-types.el:1` and `test/par-init-image-types.gnu:1` require a GUI/image-capable oracle.
- `test/par-native-comp-async-capability.el:1` and `test/par-native-comp-async-capability.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-cleanup.el:1` and `test/par-native-comp-async-cleanup.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-enqueue.el:1` and `test/par-native-comp-async-enqueue.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-internal-error.el:1` and `test/par-native-comp-async-internal-error.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-large-load-path.el:1` and `test/par-native-comp-async-large-load-path.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-queue.el:1` and `test/par-native-comp-async-queue.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-responsive.el:1` and `test/par-native-comp-async-responsive.gnu:1` require a native-comp oracle.
- `test/par-native-comp-async-unwritable.el:1` and `test/par-native-comp-async-unwritable.gnu:1` require a native-comp oracle.
- `test/par-native-comp-calls.el:1` and `test/par-native-comp-calls.gnu:1` require a native-comp oracle.
- `test/par-native-comp-filename-bytes.el:1` and `test/par-native-comp-filename-bytes.gnu:1` require a native-comp oracle.
- `test/par-native-comp-load-swap.el:1` and `test/par-native-comp-load-swap.gnu:1` require a native-comp oracle.
- `test/par-native-comp-namespace.el:1` and `test/par-native-comp-namespace.gnu:1` require a native-comp oracle.
- `test/par-native-comp-startup-cache.el:1` and `test/par-native-comp-startup-cache.gnu:1` require a native-comp oracle.
- `test/par-smoke-substrate.el:1` and `test/par-smoke-substrate.gnu:1` require vendor bytecode.

## Differential gates

| Class | Count | Source and finding |
| --- | ---: | --- |
| d | 0 allowlist members | `Makefile:2499–2526` compares the shared corpus directly. The separate substrate allowlist is empty at `tools/substrate-parity-accepted.el:13`. |
| b | 1 printer difference | `test/nelisp-shadow-differential-cases.el:28–39` uses shared formatting, leaving the standalone echo's escaping outside the gate. |
| c | 1 host-build mask | `test/nelisp-shadow-differential-cases.el:964–974` compares the error type and public arity, masking the build-dependent error payload. |
| d | 1 older compiler omission | `test/nelisp-shadow-differential-cases.el:1412–1415`. The current standalone supplies `byte-compile-file`; the omission predates that implementation. |
| c/d | 2 omitted case variants | `test/nelisp-shadow-differential-cases.el:1298–1303,1493–1497`. `cl-defstruct` needs a library load under GNU `-Q`, and `terpri` with ENSURE depends on output column. |
| b | 1 omitted case, cited twice | `test/nelisp-shadow-differential-cases.el:1462–1466,1510–1515`, `insert-file-contents-literally` error precedence. The comments attribute it to an environmental difference. The fixture does not establish parity for this input. |
| c | 1 clock exclusion | `test/nelisp-shadow-differential-cases.el:2037–2042` omits wall-clock results from direct comparison. |
| b | 1712 names | `tools/parity-fuzz-known-divergences.txt:17–1728`. Deterministic seed-1 baseline of unresolved discrepancies, indexed by name at those lines. A name on this baseline has no policy approval. |
| c | 38 names | `tools/parity-fuzz-known-hangs.txt:9–46`. GNU did not give a batch answer for at least one input. Available answers are still compared. |
| c/d | 121 names | `tools/nelisp-parity-fuzz.el:153–228`. The generator excludes nondeterministic state, prompts and environment, control flow and effects its returned-value comparison cannot measure. |
| b | 6 result recognizers | `tools/nelisp-parity-fuzz.el:240–258`. Fuzzer representations and unibyte exclusions; the bool-vector, bignum and unibyte comments predate subsequent runtime work. They still mask observed differences and need individual positive controls. |
| b | 1 outcome class | `tools/nelisp-parity-fuzz.el:816–842`. A missing or aborting NeLisp result is reported separately from returned-value differences. |
| c | 1 threshold | `tools/nelisp-parity-fuzz.el:759–763,887–891`. Host features can leave oracle gaps; the ceiling gates a clearly unsuitable oracle. |

## ERT

There are 291 skip-marker lines citing a GNU build or
`emacs-version` across 81 files. They select the required host or
bytecode dialect (class **c**). Other capability and binary skips use
`system-type`, the actual tool's availability or a test fixture, and do
not grant differing GNU results. No checked-in project ERT
`:expected-result` allows a GNU disagreement. The two tooling self-tests
`tools/ai/gnu-tests-selftest.el:12` and `tools/ai/vendor-replace/ert-smoke.el:21`
deliberately exercise failure accounting (class **d**). Doc 245's
`format-193` marker describes a third-party package's expected failure
on both runtimes (`docs/design/245-cl-library-family.org:95–99`, class **d**).

<details>
<summary>GNU host prerequisites by file and line</summary>

- `test/nelisp-bytecode-compiler-input-attestation-test.el:12`
- `test/nelisp-bytecode-compiler-input-call-test.el:11,51`
- `test/nelisp-bytecode-compiler-input-mixed-test.el:10`
- `test/nelisp-bytecode-compiler-input-test.el:92,130,146,168,180,199,230,265,276,291,310,326,353,363,387,472,484`
- `test/nelisp-bytecode-coverage-audit-u0-test.el:107,129`
- `test/nelisp-bytecode-frame-ir-safe-op-test.el:8`
- `test/nelisp-bytecode-frame-ir-test.el:19,380`
- `test/nelisp-bytecode-ir-test.el:462`
- `test/nelisp-bytecode-native-add-adapter-test.el:10,41`
- `test/nelisp-bytecode-native-attestation-sealing-test.el:7`
- `test/nelisp-bytecode-native-boxed-branch-test.el:131,213`
- `test/nelisp-bytecode-native-boxed-op-test.el:29`
- `test/nelisp-bytecode-native-call1-layout-test.el:25,54,61,70,77,91`
- `test/nelisp-bytecode-native-call1-test.el:30`
- `test/nelisp-bytecode-native-captured-constant-test.el:28,45,61,87`
- `test/nelisp-bytecode-native-compiler-test.el:14,38,73,88,109,148,204,219,234,252,270,301`
- `test/nelisp-bytecode-native-constructor-domain-test.el:14,21,48,62,78,97`
- `test/nelisp-bytecode-native-guard-mode-plan-test.el:8,54,68,133,157,183`
- `test/nelisp-bytecode-native-joined-add-test.el:81,125,145`
- `test/nelisp-bytecode-native-optional-arg-test.el:7`
- `test/nelisp-bytecode-native-optional-default-test.el:7`
- `test/nelisp-bytecode-native-optional-shortcircuit-test.el:7`
- `test/nelisp-bytecode-native-optional-terminal-test.el:6`
- `test/nelisp-bytecode-native-package-test.el:10,183,259,284,312,533,582`
- `test/nelisp-bytecode-native-raw-package-test.el:75,114,149,179,246,293,336`
- `test/nelisp-bytecode-native-rooted-branch-join-test.el:14,15,47,48,75,76`
- `test/nelisp-bytecode-native-rooted-branch-public-test.el:15,102`
- `test/nelisp-bytecode-native-rooted-branch-test.el:13,15,113`
- `test/nelisp-bytecode-native-rooted-cfg-call1-plan-integration-test.el:59,91,103,114,128,150`
- `test/nelisp-bytecode-native-rooted-cfg-contract-plan-data-test.el:23`
- `test/nelisp-bytecode-native-rooted-cfg-contract-reconstruction-test.el:20,39,73,91,104,116,137,148`
- `test/nelisp-bytecode-native-rooted-cfg-contract-test.el:54,55,106,107,134,135,199,200,271,272`
- `test/nelisp-bytecode-native-rooted-cfg-emit-test.el:50,93,116,152`
- `test/nelisp-bytecode-native-rooted-cfg-plan-test.el:42,43,87,88,107,123,135,150`
- `test/nelisp-bytecode-native-rooted-cfg-postdom-test.el:38,39,52,53,62,94,124`
- `test/nelisp-bytecode-native-rooted-cfg-safe-admission-test.el:12,19,54`
- `test/nelisp-bytecode-native-rooted-cfg-safe-contract-admission-test.el:34,49,73`
- `test/nelisp-bytecode-native-rooted-cfg-safe-contract-test.el:29,39`
- `test/nelisp-bytecode-native-rooted-cfg-safe-primitives-semantics-test.el:102,113,123,131`
- `test/nelisp-bytecode-native-rooted-cfg-safe-primitives-test.el:13,22,55,91`
- `test/nelisp-bytecode-native-rooted-cfg-safe-producer-test.el:122,231,249,290,328,387`
- `test/nelisp-bytecode-native-rooted-cfg-shared-emit-test.el:238,239,268,269,353,371,372,424,425,448,463,478`
- `test/nelisp-bytecode-native-rooted-conditional-public-test.el:13,28,60`
- `test/nelisp-bytecode-native-rooted-conditional-test.el:26`
- `test/nelisp-bytecode-native-rooted-stack-test.el:52,135,156`
- `test/nelisp-bytecode-native-unary-chain-test.el:12,59`
- `test/nelisp-bytecode-native-unary-test.el:11,46`
- `test/nelisp-doc200-unibyte-repr-test.el:612,766`
- `test/nelisp-eln-emitter-test.el:44,70,103,198`
- `test/nelisp-gnu-bytecode-vm-test.el:142,242`
- `test/nelisp-native-buffer-u4a-test.el:10`
- `test/nelisp-native-buffer-u4b-test.el:10`
- `test/nelisp-native-buffer-u4c-test.el:10`
- `test/nelisp-native-bytecode-dialect-test.el:49`
- `test/nelisp-native-cache-test.el:387,405,444,462,491,514,552`
- `test/nelisp-native-cfg-cycles-test.el:12,41,50,82`
- `test/nelisp-native-cfg-grammar-test.el:69`
- `test/nelisp-native-cleanup-u7b-test.el:8`
- `test/nelisp-native-concat-u3b-test.el:10`
- `test/nelisp-native-frame-u7a-test.el:19,58,75,84,159,237`
- `test/nelisp-native-funcall-v2-test.el:18,33,129`
- `test/nelisp-native-gccjit-test.el:170`
- `test/nelisp-native-handlers-u8-test.el:144`
- `test/nelisp-native-legacy-u9-test.el:7`
- `test/nelisp-native-list-u3a-test.el:10`
- `test/nelisp-native-load-cfg-reconstruction-prefix-test.el:62,77,88,99,110,124`
- `test/nelisp-native-load-guarded-provider-test.el:6`
- `test/nelisp-native-load-rooted-stack-contract-test.el:91,141`
- `test/nelisp-native-prims-u2a-test.el:10,44`
- `test/nelisp-native-prims-u2b-test.el:10,44`
- `test/nelisp-native-prims-u2c-test.el:31,65`
- `test/nelisp-native-stackset-u5-test.el:18,53`
- `test/nelisp-native-switch-u6-test.el:7,17,67,77,86,102`
- `test/nelisp-prelude-bytecode-compile-context-test.el:36,49,59,80,118`
- `test/nelisp-standalone-target-test.el:532,574,605,1112,1527,1589,1653,3052,3068`
- `test/nelisp-vendor-bytecode-jit-coverage-test.el:53`
- `test/nelisp-vendor-bytecomp-first-blocker-test.el:7`
- `test/p1a-test.el:25,46,60,69`
- `test/p1b-test.el:13,20,34,51`
- `test/p1c-test.el:41,52,60,86,122,137,167,187,287,335`
- `test/v1-single-validation-test.el:41,55,65,76,89,102`

</details>

## Design and implementation declarations

| Class | Count | Source and finding |
| --- | ---: | --- |
| a | 2 | Doc 185, `docs/design/185-cl-generic-subset.org:161–166,1011–1019`: reject surplus fields on a `head` specializer and reject arbitrary method qualifiers in the NeLisp CL subset. The ERT cases are `test/nelisp-cl-generic-test.el:253,821`. |
| a | 1 | Doc 194, `docs/design/194-network-process-adapter.org:91–105,1010–1022`, and `packages/nelisp-process-adapter/src/nelisp-process-adapter.el:519–529,575–594`: peer address is unavailable in the adapter, so accepted names and callback messages use the reduced convention. |
| a | 1 planned | Owner brief (2026-12-10), Doc 253 MCU integer range on MCU-16 and MCU-32. No public Doc 253 is tracked at r107; no concrete profile bounds or implementation status can be verified from this base. |
| b | 8 recorded gaps | `docs/design/245-cl-library-family.org:132–157` D1–D8 are defect records, including handler timing reported in Doc 244 at `docs/design/244-common-lisp-sbcl-gap-and-fill-plan.org:134–135`. This is where they were recorded; the table is not a current reproduction verdict. |
| b | 1 comment and 2 adjacent gaps | `packages/nelisp-process-adapter/src/nelisp-process-adapter.el:1738–1751`, missing default buffer-process lookup and socket half-close; the process adapter docstring calls both gaps. |
| b | 1 narrowed implementation | `scripts/nelisp-stdlib-prelude.el:18915–18947`, derived-mode subset; the comment predates several subsequent implementations and is not blanket approval for the missing behavior. |
| b | 3 areas | `docs/design/nemacs/41-gnu-emacs-gui-parity.org:335,776,1384`, `docs/design/nemacs/42-gnu-emacs-gui-acceptance.org:300`, GUI hit detection, fontification and forced-direction movement. These are observed acceptance gaps. |
| b/d | 2 older design records | `docs/design/159-float-to-decimal-printer.org:345–358,439–450` reports fixed format extensions and historical extreme-value gaps; `test/nelisp-shadow-differential-cases.el:1973,1984–1990` confirms the percent-a tolerance is historical. |
| d | 2 superseded records | `docs/design/187-native-arithmetic-overflow.org:422–425` and `docs/design/190-bignums.org:424–447` described earlier bignum/overflow stages. Doc 190's header and `docs/design/205-self-hosting-build.org:1277–1288` record later widening. |
| d | 1 build profile | `docs/design/250-freestanding-aot.org:119,192–215` specifies a separate freestanding executable's restricted input and trap exit codes. This is a compiler profile contract. |
| d | 3 internal design areas | Doc 253 tag placement and layouts (owner brief), substrate name-collision inventory at `scripts/nl-ns-accepted.el:9`, and native representation/access paths in `docs/design/229-native-lisp-values-gnu-object-words.org:5–11`. Internal choices alone do not change Lisp behaviour. |

## GATE-SKIP

The reporting protocol has three interpretation sites
(`tools/ai/nelisp-ai.sh:592–650`, `tools/nelisp-gate-selfcheck.el:66–85`,
`tools/nelisp-gate-mutation.sh:1040,1175,1221` output parsing). A reasoned skip is a gate
which did not run. Conditions such as missing tools, unsupported host
targets and version pins are class **c**. CI trigger policy and synthetic
test emitters are class **d**. This protocol cannot authorize a different
Lisp result.

<details>
<summary>Shell emitter locations</summary>

- 57 at `Makefile:268,288,306,653,696,707,718,738,799,810,821,832,843,854,911,916,927,932,944,949,960,965,979,992,1008,1013,1026,1038,1043,1076,1092,1097,1120,1125,1140,1151,1166,1171,1189,1194,1208,1213,1229,1234,1252,1257,1273,1278,1301,1649,2504,2599,2611,3868,3871,3979,4841`
- 1 at `.github/workflows/ci.yml:1626`
- 1 at `scripts/macho-acceptance-check.sh:16`
- 1 at `tools/chunk-growth-test.sh:45`
- 2 at `tools/nelisp-nelix-native-hot-gate.sh:67,89`
- 1 at `tools/nelisp-nelix-command-gate.sh:44`
- 1 at `tools/nelisp-native-artifact-gate.sh:74`
- 2 at `tools/nelisp-gate-mutation.sh:841,899`
- 1 at `tools/nelisp-substrate-presence-sweep.sh:44`
- 1 at `tools/nelisp-substrate-parity-smoke.sh:41`
- 1 at `tools/nelisp-source-command-substrate-gate.sh:91`
- 1 at `tools/nelisp-runtime-image-cache-gate.sh:65`
- 1 at `tools/nelisp-performance-gate.sh:75`
- 1 at `tools/parallel-compile-test.sh:33`
- 1 at `tools/selfhost-test.sh:156`
- 1 at `tools/selfhost-mt-test.sh:50`
- 1 at `test/nelisp-aot-bytecode-standalone-smoke.sh:32`
- 1 at `test/nelisp-alloc-sites-smoke.sh:21`
- 1 at `test/nelisp-ai-gate-stream-test.py:111`
- 1 at `test/nelisp-buf-read-parity-smoke.sh:17`
- 1 at `test/nelisp-autoload-call-parity-smoke.sh:22`
- 1 at `test/emacs-lib/nemacs-cold-image-policy-smoke.sh:34`
- 1 at `test/nelisp-cl-loop-all-any-parity-smoke.sh:15`
- 1 at `test/nelisp-dolist-listp-parity-smoke.sh:37`
- 1 at `test/nelisp-gate-mutation-row-timeout-test.py:47`
- 1 at `test/nelisp-evalperf-parity-smoke.sh:16`
- 1 at `test/nelisp-nadvice-parity-smoke.sh:14`
- 4 at `test/nelisp-native-unit-repl-smoke.sh:45,50,55,501`
- 1 at `test/nelisp-prognleak-standalone-smoke.sh:46`
- 1 at `test/nelisp-primspeed-parity-smoke.sh:15`
- 2 at `test/nelisp-sexp-clone-bind-smoke.sh:70,82`

</details>

## Defect references

These local issue references track exceptions for which the public source
does not identify a matching GitHub issue. Each is closed by fixing the
behaviour and retiring its exception.

### GNU-closure-env

The retained failure set covers `par-nested-env`, `par-nested-env2` and
`par-startup`. Compare the captured closure environment with the checked-in
GNU output, including raw marker order, duplicate markers and trailing
sentinel.

### GNU-fuzz-baseline

The seed-1 baseline contains the name-level worklist. Reproduce a name
with the fuzzer's `NELISP_FUZZ_ONLY` selection against GNU Emacs 31.1.
Replace each known mismatch with a passing differential and remove its
baseline member. A zero-result or abort needs a runnable reproducer.

### GNU-fuzz-result-masks

Check each result recognizer against current runtime support, then replace
representation and abort exceptions with positive differential controls
or a specific defect reference.

### GNU-literal-file-error-order

Reproduce the omitted `insert-file-contents-literally` case with matching
buffer writability and file state. Compare the exact error and precedence
on both runtimes before restoring this case.

### GNU-cli-echo-escaping

Compare the native CLI value echo for nested strings and symbols against
GNU's escaped representation independently of the differential formatter.
