# Well-known packages, part 2

The sources were fetched by release tag into `/tmp/nelisp-cxpkg2`; no package
source is in this repository. `tools/ai/package-check.tsv` records the tags and
peeled commits. The checker compiles every production `.el` file in one
time-limited process per file, then checks the package feature and each test
file. Runtime tests are selected from test cases that passed under GNU. Load
times are local milliseconds, GNU/runtime; the two measurements capture normal
package loads, while the `emacs-time.el` alias is loaded for runtime test
processes.

| Package | Release tag / commit | Loads GNU/runtime | Compiles GNU/runtime (files) | Tests passing GNU | Of those, runtime before → after | Load time GNU/runtime (ms; before → after where measured) | Callgrind instructions GNU/runtime |
|---|---|---:|---:|---:|---:|---:|
| vertico | `2.9` / `ccc1864aeed3` | pass/pass | pass/pass (14) | no test files found | — | 85/141 → 59/94 | 242,757,384/179,094,887 |
| consult | `3.9` / `b7558f65374b` | pass/pass | pass/pass (9) | no test files found | — | 106/129 → 121/135 | 409,374,587/437,007,909 |
| orderless | `1.8` / `3d2c2e6468dd` | pass/pass | pass/pass (2) | no test files found | — | 43/50 → 142/62 | 163,491,867/103,646,280 |
| marginalia | `2.9` / `0d08fbea0f11` | pass/pass | pass/pass (1) | no test files found | — | 64/79 → 68/104 | 267,514,286/179,331,191 |
| embark | `1.2` / `27de48004242` | pass/pass | pass/pass (5) | no test files found | — | 102/159 → 136/213 | 433,853,315/497,611,385 |
| corfu | `2.9` / `d2a995c5c732` | pass/pass | pass/pass (8) | no test files found | — | 61/118 → 116/143 | 259,420,635/262,022,044 |
| cape | `2.9` / `f0135abaf95a` | pass/pass | pass/pass (3) | no test files found | — | 70/61 → 91/94 | 236,548,173/139,314,050 |
| company | `1.1.0` / `1cc907ac9e46` | pass/pass | pass/pass (24) | 130 | 117 → 125 | 108/193 → 74/193 | 306,477,471/411,114,376 |
| flycheck | `v39.0` / `65b93d8e9f40` | pass/pass | pass/pass (2) | not counted | not counted | 324/860 → 522/1071 | 2,100,709,121/5,925,606,903 |
| lsp-mode (no server) | `4.2` / `8d2021429363` | pass/pass | pass/pass (7) | 9 | — → 9 | 128/181 → 171/233 |
| helm | `v4.0.9` / `a1e8724ed20d` | needs `async` / needs `async` | pass/pass (45) | 3 | — → 3 | 40/49* → 118/643 | 577,478,825/1,104,624,665 |
| ivy (swiper) | `0.15.1` / `e33b028ed4b1` | pass/pass | pass/pass (13) | no test files found | — | 90/143 → 92/148 |
| hydra | `0.9.0` / `0c0896446281` | pass/pass | pass/pass (3) | no test files found | — | 46/44 → 35/63 | 136,833,081/84,607,666 |
| use-package / bind-key | `2.4.4` / `9090080b1548` | pass/pass | pass/pass (15) | no test files found | — | 110/92 → 61/85 | 265,479,714/212,317,047 |
| magit-section | `v4.3.3` / `531e7ca6190e` | fail/fail | pass/pass (48) | 0 (GNU test setup error) | — | 53/63* | 335,848,849/682,943,250 |
| compat | `31.1.0.0` / `90880f814195` | pass/pass | pass/pass (10) | 222 | 204 → 218 (current-source overlay) | 29/59 | 48,598,939/71,111,739 |
| f | `v0.20.0` / `de6d4d40ddc8` | pass/pass | pass/pass (2) | 134 | 132 → 134 | 87/142 → 70/150 | 273,236,109/312,821,813 |
| ht | `2.3` / `2eddb85a6650` | pass/pass | pass/pass (1) | 41 | 41 → 41 | 73/145 | 239,295,543/270,392,898 |
| yasnippet | `0.14.0` / `3bf9a3b1af37` | pass/pass | pass/pass (3) | 82 | 36 → 80 | 143/592 | 469,007,835/1,437,552,360 |
| markdown-mode | `v2.6` / `193b61605f44` | pass/pass | pass/pass (3) | 536 | 466 → 468 | 107/504 | 494,083,739/740,775,290 |
| avy | `0.5.0` / `f2cf43b5372a` | pass/pass | pass/pass (5) | 2 | 2 → 2 | 84/77 | 233,163,402/184,456,534 |
| rainbow-delimiters | `2.1.5` / `7919681b0d88` | pass/pass | pass/pass (2) | 24 | 14 → 14 | 24/71 | 66,661,567/116,074,021 |
| which-key | `v3.6.0` / `1217db8c6356` | pass/pass | pass/pass (2) | 8 | 8 → 8 | 77/124 | 265,578,494/241,393,071 |
| transient | `v0.9.4` / `aa32e0d66cc3` | pass/pass | pass/pass (2) | 10 | 10 → 10 | 127/380 | 517,401,511/1,013,948,410 |

`company` has 130 tests that pass in GNU. The `time-to-seconds` compatibility
fix raised runtime passing tests from 117 to 125. Five passing GNU cases still
fail here: four depend on text properties in `#("..." ...)` literals and one
depends on wrapped headless `vertical-motion`. The comparison rows are
`par-cxpkg2-propertized-string` and `par-cxpkg2-vertical-motion-wrap`. YASnippet’s 80 runtime passes include its two menu tests with `nelisp-stdlib-sparse-keymap.el` loaded; the default startup does not yet load that provider, so the 80 is source-overlay evidence, not a normal-startup count.

Flycheck's Buttercup files and LSP mode's tests are not counted: the isolated GNU runs show failing Flycheck specs under the current test setup. LSP mode has 9 GNU-passing tests and 9 of those pass in the runtime after pinning its `f` and `dash` dependencies. Its suite starts no language server. Helm's `async` test dependency is pinned in `tools/ai/package-check-deps.tsv`;
the three GNU and runtime Helm mode tests pass with it. `*` is the earlier load
attempt before adding `async`, so that timing ended on the missing-dependency
path. Timings are local observations and are not performance claims.

The ten added packages are pinned in `tools/ai/package-check.tsv`; their sources and test dependencies remain under `/tmp`. All 24 package production sets compiled without GNU or runtime errors. New-package load times are single-run samples except `f`, which has before and after samples. `*` records a load attempt that ended on the same Magit setup error as its test suite. Callgrind totals are local `-Q --batch -L <package> ... --eval (require ...)` process instruction references, including runtime startup.

Two Markdown command tests now pass with the runtime `emacs-process.el` source loaded: the process-region temp path was missing the separator when `temporary-file-directory` was `/tmp`. Its runtime count moved 466 → 468. The remaining 68 failures include external/live-preview issues, 2 fill-paragraph cases, and 50 font-lock cases that pass when selected alone but fail after the fill tests in the full suite; this interaction still needs a runtime cause.

The largest runtime/GNU load-time ratios were Helm (643/118 ms), Markdown (504/107 ms), and YASnippet (592/143 ms). Their call graphs point to different runtime costs: Helm spends most time in reader escape dispatch and list calls, Markdown in reader string builders and evaluation, and YASnippet in interpreted function-call dispatch (`m5_fx_interp_call_w`, `m5_fx_funcall_site_slow`, and `m5_fx_call_list`). These are local measurements on this Cloud machine.
