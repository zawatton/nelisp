# cxsym1 handoff

## Current census

Fresh comparison with the current source-owner preloader: GNU 31.1 has 18,045 names; the runtime has 44,802. Current class totals are 514 missing definitions, 2,487 arity differences, 316 default differences, 4,148 custom or metadata differences, and 2,512 interactive-form differences (9,977 class entries; classes can overlap). Original class baselines were 518, 2,490, 338, 4,392, and 2,514. Sorting C/loadup property-key sets removed 234 ordering-only false positives; owner loading removed four missing-name and eight metadata differences, and source-owner loading aligned `buffer-string`, `princ`, and `ert-deftest` arity. The defaults row verifies `mode-name=nil`, `max-lisp-eval-depth=1600`, `buffer-file-coding-system=utf-8-unix`, and `resize-mini-windows=grow-only`, `default-process-coding-system=(utf-8-unix . utf-8-unix)`, and `inhibit-point-motion-hooks=t` from current owners. Loading broad mode and file I/O owners in the full census introduced three arity and two interactive differences, so the preloader evaluates only corrected owner forms. frontend-specific UI/hook defaults and three map-print ordering differences, and GNU byte-code versus runtime source form for `getenv` are excluded with explicit reasons. The `null` row verifies interpreted, evaluated, and byte-compiled calls without a variable cell; metadata cleanup lowered this class by one.

## Completed commits

- `918d685a3`: census, reasoned ignore rules, comparator, pinned test.
- `417fa609e`: consolidated GNU variable owners and aligned three defaults.
- `ca27928a2`: aligned `buffer-string` arity and property behavior.
- `e45b5bafb`: verified defaults after loading their owners.
- `9b7cd7b5d`: aligned `null`'s function-only C-subr metadata in the runtime owner.
- `161884bf1`: aligned GNU startup variable defaults and recorded optional UI ignores.
- `4fdf6c518`: aligned `princ` arity and return/output behavior.
- `d39162bc6`: aligned `throw` wrong-arity error data in its current Lisp owner.
- `219146628`: excluded verified map-order and frontend-specific hook/keymap defaults.
- `6e249fe39`: aligned `ert-deftest` with GNU's `cl-defmacro` signature and metadata.
- `1a00f9757`: aligned the `getenv` interactive prompt and command status.
- `53b4905c5`: aligned standard-display-table default and snapshot it before census printing.
- Pending: align process/hook defaults and record UI/event exclusions.

Focused comparison was 36/36; ERT was 115/115; required gates, preflight, and tier-precheck passed on the prior environment. Current C/loadup key, `values`, `features`, and `buffer-string` rows each pass 1/1; the full census completed with current owners preloaded. Updated setup uses `/tmp/nelisp-cloud/env`; packaged Valgrind has callgrind but no memcheck (callgrind help works). The initial setup reported that the existing GNU source directory was not empty, but its existing tree contains `src` and `lisp` and Emacs 31.1 runs.

## Next

The `values` and `features` fixes are source-tested by loading current owners before each row. The `buffer-string` fix removes around advice, moves sidecar-property copying into the existing source owner, and uses the saved native substring primitive; its row checks `(0 . 0)` and a copied text property. The defaults row verifies source-owner settings without loading broad mode and file I/O owners in the census process. The `princ` row verifies `(1 . 2)`, returned object identity, and emitted output from its Lisp owner. The `throw` error row verifies GNU's `(wrong-number-of-arguments throw)` data while the runtime wrapper remains variadic; its arity needs call machinery that retains the symbol name in fixed-arity Lisp errors. The canonical map row proves top-level `ctl-x-4-map` and `minibuffer-local-map` bindings match once events are sorted; raw keymap entry order differs. The `ert-deftest` owner uses GNU's `cl-defmacro (name () &body ...)` signature, and its focused arity row passes. The `getenv` owner now has the GNU prompt and command status; its differing raw interactive representation is build-specific byte-code versus source. GNU C sets standard-display-table to nil. The runtime owner resets that default and its focused row passes. The checker snapshots it after loading current owners and captures last-coding-system-used before loading them. Next target: inspect the remaining 306 defaults after excluding transient startup/loading values, host paths, customization file references, build-dependent load suffixes, representational syntax-table and abbrev-table print forms, and byte-code-only mode-line menu filters. Latest census: missing definitions 514, wrong arity 2487, wrong default 306, missing custom data 4148, wrong interactive form 2512 (9967 total class entries). and interactive mismatches.

The syntax-table mismatch is representational: a focused GNU/runtime row compares `char-syntax` for all 256 ASCII codepoints and passes 1/1, so the census ignores the internal char-table print form.

Failed twice while probing startup event properties. Minimal example: `return` matches GNU for `event-symbol-elements` and its mask after `internal-event-symbol-parse-modifiers`, but runtime `modifier-cache` remains nil after `event-convert-list (quote (control tab))` while GNU caches the converted event. This is not the largest census category root: `missing custom data` also counts `kind` mismatches such as runtime `return` being fbound to `cl-return` when GNU `return` is unbound. Revisit event/cache and extra function ownership separately.

Added GNU subr.el 31.1 hash-table-contains-p semantics to the existing hash owner. Its row checks exact arity plus a present key whose value is nil and an absent key; runtime comparison passes 1/1. Full census count update is pending.
