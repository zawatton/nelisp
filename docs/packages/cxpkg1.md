# Well-known packages, part 1

`tools/ai/package-check.sh` fetches the tagged repositories into `/tmp`, verifies
the commits below, byte-compiles and loads each package with GNU Emacs 31.1 and
Nelisp, and runs each upstream test file in a separate bounded process. The
matrix is local evidence from this cloud environment. “GNU tests” counts the
upstream tests that passed in GNU; “here” counts those same tests passing in
Nelisp. Load times are GNU/Nelisp milliseconds. Compile counts are successful
files / attempted files. Before values are the first checker run; `dash` and
`s` had not yet been wired to their generated example suites then, so their
test counts are not comparable. Evil's before run lacked its pinned `queue`
dependency. The after column uses the standard prebuilt checker image except for `s`, `evil`
and `compat`, which were rerun with test-only current-source overlays for the
string-match bridge, word-boundary tables and remote file-access handling.
These pass 62/62, 36/150 and 219/222 GNU-passing tests respectively; dynamic
package boot setup remains unavailable for the other packages.

| Package | Release tag and commit | Loads before→after | Compile GNU/runtime files before→after | GNU tests passed | Nelisp tests before→after | Load ms before→after (GNU/Nelisp) |
|---|---|---:|---:|---:|---:|---:|
| dash | 2.9.0 · `31f321a9dcfe3a2ad0436a3d636331c942ff7acc` | pass→pass | 2/2, 2/2→2/2, 2/2 | 129 | 0→129 | 78/241→78/714 |
| s | 1.9.0 · `4524a7f26fd5317639fe0230091b7827870f2052` | pass→pass | 1/1, 1/1→1/1, 1/1 | 62 | 0→62 | 54/62→50/859 |
| f | v0.9.0 · `2171bf44b087a22e2ba165a86d60faff336fefd1` | pass→pass | 10/11, 9/11→10/11, 10/11 | 98 | 97→98 | 67/95→68/468 |
| compat | 31.1.0.0 · `90880f81419577e1d3f68424d2a3adf31e6d663e` | pass→pass | 10/10, 10/10→10/10, 10/10 | 222 | 204→219 | 29/44→27/488 |
| transient | v0.9.4 · `aa32e0d66cc389befed7a8e8df9439d92a729daa` | pass→pass | 2/3, 2/3→2/3, 2/3 | 10 | 10→10 | 149/412→139/1920 |
| magit | v4.7.2 · `602760478f6d4a67e7064f5bcd2e294aa3f38f8e` | pass→pass | 47/49, 48/49→48/49, 48/49 | 37 | 34→23 | 578/5649→590/14709 |
| evil | 1.2.9 · `73d782a49805f8a26721f39b1526cd62f367b2e9` | pass→pass | 19/20, 13/20→19/20, 14/20 | 150 | 5→36 | 418/1617→300/2863 |
| yasnippet | 0.14.0 · `3bf9a3b1af37174a004798b7195826af0123fa6a` | pass→pass | 3/3, 2/3→3/3, 2/3 | 82 | 18→18 | 125/536→109/2035 |
| markdown-mode | v2.8 · `f5d520b3ee7722dd2231ab586ba51d8eb166e49b` | pass→pass | 5/5, 4/5→5/5, 4/5 | 559 | 79→84 | 111/239→134/1457 |
| projectile | v3.5.0 · `e9d39804f7ec142c103e8a7a48e146c8f08a091c` | pass→pass | 40/40, 39/40→40/40, 39/40 | 0 | 0→0 | 1703/0→305/2358 |

`projectile`'s 1,703 Buttercup cases fail under GNU Emacs 31.1 in this setup,
so none count toward the GNU-passing denominator. Other remaining failures are
reported by the checker in its per-package logs. `s` and `dash` tests are
generated from their own example definitions; no package source is copied into
the repository. Magit tests use an isolated temporary Git sandbox. Dependency
repos are pinned separately by the checker.

Runtime fixes covered `hash-table-contains-p`, the `loop` compatibility alias,
loading `fill-region` in the bootstrap runtime, and regexp `$` anchor context.
Each has a small `test/par-cxpkg1-*.el` row and GNU-produced `.gnu` fixture.
Magit’s latest runtime test process passes 23 of 37 GNU-passing tests, then segfaults. Its `default-toplevel-value` failure is isolated in the handoff row.
