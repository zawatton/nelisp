# Well-known packages, part 2

The sources were fetched by release tag into `/tmp/nelisp-cxpkg2`; no package
source is in this repository. `tools/ai/package-check.tsv` records the tags and
peeled commits. The checker compiles every production `.el` file in one
time-limited process per file, then checks the package feature and each test
file. Runtime tests are selected from test cases that passed under GNU. Load
times are local milliseconds, GNU/runtime; the two measurements capture normal
package loads, while the `emacs-time.el` alias is loaded for runtime test
processes.

| Package | Release tag / commit | Loads GNU/runtime | Compiles GNU/runtime (files) | Tests passing GNU | Of those, runtime before → after | Load time GNU/runtime before → after (ms) |
|---|---|---:|---:|---:|---:|---:|
| vertico | `2.9` / `ccc1864aeed3` | pass/pass | pass/pass (14) | no test files found | — | 85/141 → 59/94 |
| consult | `3.9` / `b7558f65374b` | pass/pass | pass/pass (9) | no test files found | — | 106/129 → 121/135 |
| orderless | `1.8` / `3d2c2e6468dd` | pass/pass | pass/pass (2) | no test files found | — | 43/50 → 142/62 |
| marginalia | `2.9` / `0d08fbea0f11` | pass/pass | pass/pass (1) | no test files found | — | 64/79 → 68/104 |
| embark | `1.2` / `27de48004242` | pass/pass | pass/pass (5) | no test files found | — | 102/159 → 136/213 |
| corfu | `2.9` / `d2a995c5c732` | pass/pass | pass/pass (8) | no test files found | — | 61/118 → 116/143 |
| cape | `2.9` / `f0135abaf95a` | pass/pass | pass/pass (3) | no test files found | — | 70/61 → 91/94 |
| company | `1.1.0` / `1cc907ac9e46` | pass/pass | pass/pass (24) | 130 | 117 → 125 | 108/193 → 74/193 |
| flycheck | `v39.0` / `65b93d8e9f40` | pass/pass | pass/pass (2) | not counted | not counted | 324/860 → 522/1071 |
| lsp-mode (no server) | `4.2` / `8d2021429363` | pass/pass | pass/pass (7) | 9 | — → 9 | 128/181 → 171/233 |
| helm | `v4.0.9` / `a1e8724ed20d` | needs `async` / needs `async` | pass/pass (45) | 3 | — → 3 | 40/49* → 118/643 |
| ivy (swiper) | `0.15.1` / `e33b028ed4b1` | pass/pass | pass/pass (13) | no test files found | — | 90/143 → 92/148 |
| hydra | `0.9.0` / `0c0896446281` | pass/pass | pass/pass (3) | no test files found | — | 46/44 → 35/63 |
| use-package / bind-key | `2.4.4` / `9090080b1548` | pass/pass | pass/pass (15) | no test files found | — | 110/92 → 61/85 |

`company` has 130 tests that pass in GNU. The `time-to-seconds` compatibility
fix raised runtime passing tests from 117 to 125. Five passing GNU cases still
fail here: four depend on text properties in `#("..." ...)` literals and one
depends on wrapped headless `vertical-motion`. The comparison rows are
`par-cxpkg2-propertized-string` and `par-cxpkg2-vertical-motion-wrap`.

Flycheck's Buttercup files and LSP mode's tests are not counted: the isolated GNU runs show failing Flycheck specs under the current test setup. LSP mode has 9 GNU-passing tests and 9 of those pass in the runtime after pinning its `f` and `dash` dependencies. Its suite starts no language server. Helm's `async` test dependency is pinned in `tools/ai/package-check-deps.tsv`;
the three GNU and runtime Helm mode tests pass with it. `*` is the earlier load
attempt before adding `async`, so that timing ended on the missing-dependency
path. Timings are local observations and are not performance claims.
