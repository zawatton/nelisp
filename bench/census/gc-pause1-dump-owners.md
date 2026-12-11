# gc-pause1 follow-up 3 — ownership of the live dump heap

Measured on `cloud/gc-pause1` at `69040714d`, based on `af90c0045`
(`origin/lane/speed-base-r104`, the newest remote speed base at start).
The reader SHA-256 is
`53bb457637c2c5ab99e46389e8d9e50b9a637e23a3d71e72aa064c2e1424a7f9`
and the runtime dump SHA-256 is
`9bddb2fbb6b6dd57263f85f451e21ba0100f522eae3f74844f5e63cfa6afb32a`.
These are the dynamic artifacts used in the soft-dirty census. The initial
r104 census used a different build. The same public-package fixture provided
646 NeLisp features. GNU comparisons used GNU Emacs 31.1 with native compilation
enabled, a fresh HOME, and cold and post-require observations.

## Breadth-first ownership

The observer stopped the reader at `nl_gc_sweep` on the second explicit
collection, after `nl_gc_weak_finish`. It read the live payload, boundaries,
and current bitmap, using the dump's original tagged relocations to identify
conses and plain vectors. It followed collector-shaped slots into the runtime
heap too, validating live starts against the image bitmap, arena headers, and
typed cells. The symbol mirror's cells vector supplies named value, function
and plist entry points. The other seeds include the mirror itself, the
intern-name sidecar, shadow and recorded evaluator frames, the native macro
cache, and nonlocal exit values. The walk assigns the first owner in breadth-
first order, using symbol name order to resolve equal-distance named roots.
A named value or function cell is at the same semantic depth as any other
named binding. A plist's property value is attributed at its actual list
depth. Weak-key table ownership follows surviving **values**, and weak-value
ownership follows surviving **keys**, including collision chains. A weak key
gains no ownership edge from its own table. An attributed count measures first
reachability, so it can include descendants shared by another owner.

Owner anchors are `nl_symcells_mirror` and `nl_symcells_get`
(`scripts/nelisp-standalone-build.el:4896,4914`),
`nl_gc_mark_symbol_slots` (same file, line 5349), word and image slot
tracers (9798, 9840), weak-table processing (10182), rootstack and mirror
(`lisp/nelisp-cc-rootstack.el:973,997`), and the explicit collection root
order (`scripts/nelisp-standalone-build.el:13490`). The snapshot had
2,038,219 image block starts and 2,033,198 marked image blocks. The walk
reached every marked tagged image cons and plain vector, **1,769,330 conses
and 78,013 vectors**, with no unattributed objects of either kind. Closures,
records, hash headers, and char tables are traversed. The vector column counts
only plain vectors, including backing vectors.

| Rank by conses | First owner | Conses | Vectors | NeLisp owner and GNU 31.1 comparison |
|---:|---|---:|---:|---|
| 1 | Interpreted definitions | 578,168 | 328 | `nl_cl_wrap` stores the Lisp source in slot 0 (`lisp/nelisp-cc-sf-lambda.el:17–34`). The largest owners included `nelisp-text-buffer--make-raw--cmacro` and `nelisp-ec-buffer--make-raw--cmacro`, which are NeLisp-specific. Where GNU keeps analogous functionality, stock definitions may be byte-compiled or native. For example GNU's cold `register-val-jump-to` is bytecode and cold `file-name-non-special` is native. GNU can dump interpreted functions, but the sampled definitions do not carry parallel source bodies there. |
| 2 | FX-associated interpreted definitions | 378,763 | 23,529 | `nelisp--fx-register-fn` and `nelisp--fx-note-named` (`scripts/nelisp-stdlib-prelude.el:34331,34077`) associate execution metadata with the body. This row includes both the bodies and descendants first reached through the callable wrappers. GNU has no FX representation and no corresponding source for these FX entries. |
| 3 | Charset encoder and deunifier runs | 357,996 | 5 | `emacs-cc-charset--encoder-runs` (`packages/emacs-lib-core/src/emacs-cc-charset-3.el:9–23`). A cold Lisp probe found 24 cache entries and 119,332 runs, all integer triples. Counts were identical after the requires and two GCs. GNU serializes the underlying charset data (`src/pdumper.c:3220,3266`), and scans the char table directly (`src/charset.c:710–750`, `src/chartab.c:1002`). It has no equivalent Lisp run cache. |
| 4 | Interning and symbol mirror | 89,465 | 2 | `nl_symcells_mirror` and `nl_symcells_get` (`scripts/nelisp-standalone-build.el:4896,4914`). This includes the mirror's collision-chain/storage structures. GNU keeps interned symbols and implements name lookup using `Lisp_Obarray` and a bucket array (`src/pdumper.c:2706,2729`, `src/alloc.c:6570`). The separate `obarray` variable had zero attributed objects of the two counted kinds. |
| 5 | Symbol property lists | 56,716 | 1,089 | `nl_gc_mark_symbol_slots` (`scripts/nelisp-standalone-build.el:5349`) traces generic dispatch properties such as `register-val-jump-to/cl--generic`. GNU's `dump_symbol` preserves plist fields (`src/pdumper.c:2416`, `src/data.c:818`). The exact property contents vary with which libraries are dumped. |
| 6 | Load history | 46,388 | 0 | `nelisp--lh-record` (`packages/emacs-lib-core/src/emacs-load.el:4214,4428,4633`, call sites). GNU keeps this public variable (`src/lread.c:2062–2111,5689`). Its top-level list had 122 records cold and 306 after the requires, versus 535 and 654 on NeLisp. |
| 7 | FX metadata and registries | 45,085 | 19,268 | `nelisp--fx-table`, `nelisp--fx-callees` and related tables (`scripts/nelisp-stdlib-prelude.el:33975,34072,34974`). GNU has no equivalent FX state in its dump. The weak named-body registry is not treated as a strong source owner. |
| 8 | Other symbol values | 43,834 | 6,920 | Mixed roots via `nl_gc_mark_symbol_slots`. `color-name-rgb-alist` has 657 top-level entries cold on both, and both have `easy-menu-converted-items-table` (124 GNU vs 312 NeLisp cold). See GNU `lisp/term/tty-colors.el:88` and `lisp/emacs-lisp/easymenu.el:270`. This group also includes NeLisp-only state such as `nlre--compiled-cache`. GNU's equivalents vary by root. |
| 9 | Custom declarations and values | 30,428 | 826 | Custom plist keys and named settings such as `custom-face-attributes` and `c-hanging-braces-alist/custom-type`. GNU stores these through `custom-declare-variable` and `custom-add-to-group` (`lisp/custom.el:184,572`). `custom-face-attributes` had 17 top-level entries cold on both. GNU loads the measured CC Mode setting after the fixture requires. |
| 10 | Other NeLisp internals | 29,907 | 1,919 | Includes `nelisp-casetab--standard-ranges` (`scripts/nelisp-stdlib-prelude.el:35336`), `nelisp--subr-arity-names` and `nelisp--core-bytecode-source-map`. GNU retains case-table state in its char table representation, but does not have the named NeLisp source map or the NeLisp bytecode dispatch metadata. |

| Remaining owner | Conses | Vectors |
|---|---:|---:|
| GNU API bridge state | 28,175 | 8,191 |
| Macro definitions | 21,891 | 495 |
| Keymaps | 18,526 | 591 |
| Native definition metadata | 16,572 | 1,636 |
| Autoload declarations | 11,164 | 0 |
| Bytecode definitions and constants | 10,840 | 13,179 |
| Backquote, pcase and macroexp caches | 3,008 | 5 |
| Load and function history properties | 710 | 0 |
| Documentation | 612 | 5 |
| Evaluator roots | 572 | 0 |
| Other function cells | 531 | 0 |
| Other NeLisp caches | 0 | 26 |

GNU keeps keymaps, plists, autoloads and compiled macro definitions in its
dump. For example `key-translation-map` had 72 top-level entries cold on
both, and GNU's cold `define-advice` and `with-isearch-suspended` are
byte-compiled macros. `pcase--memoize` was unbound cold on GNU and had zero
entries after the fixture requires. NeLisp had 21 entries at both points.
GNU keeps documentation references as well as documentation text
(`src/pdumper.c:2416,2502`, `lisp/loadup.el`). NeLisp also
materializes referenced text in
`nemacs-runtime-image-materialize-documentation`
(`scripts/nemacs-runtime-image-preload.el:108`).

## Candidate selected before editing

Represent each cached charset run by three consecutive slots in one plain
vector per table. Keep the weak key, ordered traversal, and callback's
mutable range object. The cache is a derived copy of table data, used
internally only by `emacs-cc-charset--map-scan`. Changing the cache removes
three conses per run and keeps the prewarmed lookup path. This avoids
discarding useful startup work or changing which libraries the image loads.

On the census build, a 12-case probe of `map-charset-chars` matched GNU
31.1 byte for byte, including complete and bounded Japanese and Big5
scans, offset and map charsets, callback argument identity, callback range
identity, and a type error. The change must retain that output on cold
and post-GC paths. Public load history, symbol property values, definitions,
and keymaps require their existing observables. An identity and mutation census would be required before sharing callable
source.
