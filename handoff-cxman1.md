# cxman1 handoff

## Counts

- Texinfo census: 333 documented entries and 532 marked examples extracted.
- Marked non-window forms compared in GNU and runtime: 529 / 529; exact matches after loading current owner definitions and the sequence chapter's `cl-lib` context: 514; source fixes: 1 (`format-message`); 15 rows still differ.
- Committed behavior rows compared: 118; equal: 118. An additional numeric call-grid probes 59 documented names with three calls each (177 rows): 166 match; 11 wrong-arity error-data rows differ.
- Documented callable entries: 321. The committed rows cover 40 names; full three-call coverage is still open.
- `hash-table-contains-p` was absent from the old prebuilt runtime but exists in `scripts/nelisp-stdlib-prelude.el`; source-loaded comparison rows match GNU. No owner implementation change was needed.
- `delq` was also stale in the prebuilt binary, while the current prelude source matches GNU. Added a 3-row minimal comparison and 2 ERT tests; both pass when the owner definition is loaded.

## Latest sweep

- Per chapter matches: objects 48/53, numbers 63/63, strings 72/74 after the `format-message` fix, lists 142/143 after loading the current `delq` owner, sequences 163/168 after loading the current `seq-group-by` owner, records 3/3, symbols 23/25.
- Initial concrete differences: `eq` and `memq` on equal-valued floats; destructive `delq` mutation; `format-message` buffer rendering; missing `cl-digit-char-p` unless GNU runs with `cl-lib`; `seq-group-by` ordering; thread/mutex/condition-variable print forms. `system-name` and `seq-random-elt` rows need environment/random normalization; context-dependent symbol rows need setup extraction.

## Next step

Largest open group: 11 numeric wrong-arity errors return wrapper objects instead of GNU's function symbols/arity lists for `frexp`, `ldexp`, `copysign`, `bignump`, `fixnump`, `zerop`, `plusp`, `minusp`, `oddp`, `evenp`, and `lsh`. The smallest case is `(zerop)`: GNU reports `(wrong-number-of-arguments (1 . 1) 0)` while the runtime exposes a byte-code wrapper. A source-level `nelisp--eval-call` attempt did not affect the loaded native call path and was reverted; a fixed-arity owner cannot catch this before the runtime reports the wrapper object. Next locate the owning call boundary and verify with the 177-row grid.

The 15 remaining manual-example differences after loading the current `seq-group-by` owner are: `eq`/`memq` float identity (one row), opaque thread/mutex/condition printer forms (four), randomized selection results (five), host-dependent system/user strings (two), and symbol function printing plus initial obarray size (two). `seq-group-by` ordering is corrected by loading its current owner and is no longer in that list.

Float `eq`/`memq` remains a runtime object-identity design issue. Distinct equal-valued floats from `float`, `read`, and `string-to-number` compare nil in GNU and t in the runtime; same-variable identity is t in both, and `sxhash-eq` also collapses them. A source-only value-based shim cannot preserve both cases. The dynamic rebuild completed. Its row runner needs the matching dump written to `/tmp/nemacs-runtime-dynamic.dump`; with that dump, the numeric 177-call grid is complete and still has the same 11 wrong-arity differences. The short float-owner `&rest` guard attempt was reverted because it changes `func-arity` and source loading did not override the installed native functions. Rebootstrap restored the base dump for `target/nelisp`. If further work confirms float identity as an object-model limit, retain it as the design decision.

`delq` and `seq-group-by` source already match GNU when loaded; their rows pass 3 / 3 and their ERT suites 2 / 2. `format-message` buffer `%s` passes 5 / 5 and ERT 3 / 3.
