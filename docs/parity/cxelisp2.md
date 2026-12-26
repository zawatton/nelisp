# CXELisp2 reader, printer, format, and number parity

The deterministic generator in `test/par-cxelisp2-corpus.el` uses seed `246813579`, no date, and no external random state. It emits 20,000 inputs and 20,751 comparison lines. The corpus covers radix and large integers, floats and signed NaNs, strings and byte escapes, character modifiers, quoted symbols, labels and cycles, records, char tables, bool-vectors, byte-code, hash tables, text properties, comments, odd dispatch locations, malformed and truncated input. `test/par-cxelisp2-corpus.gnu` is the GNU Emacs 31.1 golden generated twice under `LC_ALL=C.UTF-8`, `TZ=UTC`, and an unrelated directory; the two outputs matched byte for byte.

## Counts before and after

| Group | Before this continuation | After | Changes and remaining differences |
|---|---:|---:|---|
| Seeded corpus | 1,325 differing output lines on the branch base | 244 differing lines of 20,751 | Fixed 1,081 lines: 294 byte-code `princ`, 274 char-table reads/prints, 255 bool-vector lengths, and 258 dotted-list reader tokens. Remaining 244 lines are the terminal escaped-symbol input `foo\` at EOF. |
| Reader labels | 13 / 19 equal | 19 / 19 equal | Conditional runtime char-table feature loading resolves six chartable label cases. |
| Random reader-label corpus | 600 / 600 equal | 600 / 600 equal | No differences. |
| Reader byte8 | 12 / 12 equal | 12 / 12 equal | No differences. |
| Read-only text | 0 / 30 equal | 30 / 30 equal | Runtime buffer builtins are loaded in the row setup. |
| Print streams | 46 / 51 equal | 51 / 51 equal | Marker bounds checking and one buffer/marker print insertion match GNU error data and change events. |
| Print stream encoding | 14 / 27 equal | 24 / 27 equal | `prin1` now accounts for unibyte destinations and function streams. Three `princ` byte8 output cases remain. |
| Minimal unibyte `prin1` streams | Not isolated | 4 / 4 equal | Added a focused buffer and marker comparison row. |
| Minimal inaccessible marker streams | Not isolated | 3 / 3 equal | Added a focused comparison row for `prin1`, `princ`, and `print`. |
| `looking-back` | Stub returned nil | 6 / 6 equal | Replaced the stub with GNU backward regexp matching and restored the local-variable scanner regexp. |
| Symbol shorthands | 0 / 4 comparable rows | 4 / 4 equal | Loaded runtime loader/eval support and file-local variable scanning. |
| `format` / `format-message` | 59 conversion mismatches; 4 interval-helper calls unavailable | 1,432 / 1,432 equal | Conversion cases match; row setup loads the interval compatibility helper. |
| Numeric conversion and arithmetic | 45 optional-package calls unavailable | 1,566 / 1,566 equal | Row setup loads the runtime packages providing those functions. Covers number parsing/printing, mixed arithmetic and divisors, `ash`, `logb`, `ldexp`, and rounding. |
| Time formatting | 2 timezone-dependent differences without fixed zone | 226 / 226 equal | Compared with `TZ=UTC` and interval support loaded. |
| Time arithmetic and bignum division | 156 / 156 equal | 156 / 156 equal | `par-time-arithmetic` and `par-time-bignum-division`. |
| Time/date, encode-time, and fixed-zone state | 0 / 231 equal | 231 / 231 equal | Includes date helpers, malformed/trailing encode-time values, format directives, zones, and decode-time cases. |
| Printer append | 4 / 8 rows emitted | 4 / 8 rows emitted | Runtime `last-coding-system-used` and file-handler loading remain incomplete; see open decisions. |
| Selected prebuilt reader, print, number, and time rows | 970 / 970 equal | 970 / 970 equal | Existing direct row evidence. |

## Open decisions

The remaining corpus lines reduce to the single input `foo\` at end of input. GNU `lread.c` calls `end_of_file_error` after a backslash with no following character. Two native sentinel approaches were tried and rebuilt without changing the result. Decide how the native lexer should communicate that EOF error through the Lisp reader parser; until then the 244-line group remains open.

The three print encoding differences are `princ` of a list containing `(unibyte-string 255)` to a multibyte buffer, marker, or function stream. GNU preserves the distinction between byte 255 and a Unicode character with the same numeric code point. The runtime's object-to-text path loses that origin before stream emission. Two stream-boundary edits were tried and reverted. Decide whether raw-byte identity should be preserved in the printer representation or carried as output metadata.

The append row's final case installs a `write-region` file-name handler. GNU `fileio.c` dispatches the handler before its append fast path. The current direct runtime row stops on missing `last-coding-system-used`; loading the file-I/O modules then fails before a full comparable row is produced. Decide whether to extend the standalone runtime's file-handler/coding initialization path or split that feature into a separately supported integration group. The source-level handler-order change was explored but not retained without a complete runtime comparison.

## Evidence limits

The v6 `build/nemacs-runtime.dump` is incompatible with `target/nelisp-dynamic` (`nemacs-runtime-dump-reinit` is absent), so `run-par-dump-rows.py` cannot be used against that image. The equal/different counts above come from direct `anvil-rowdiff` runs and the GNU golden checker. `valgrind` was not present in the environment, so no instruction profile was recorded.

The namespace inventory pins were re-keyed for four intentionally distinct printer and stream definitions that exist in both the bootstrap prelude and runtime Lisp. Seven stale collision pins were removed. No inventory count was raised. Per-entry notes in `scripts/nl-ns-accepted.el` describe why each divergence remains; the global reason records that these definitions serve separate startup phases.

## Validation

`make -s unsafe-inventory ns-gate lisp-byte-compile emacs-compat reader-surface-audit native-inventory ns-inventory` passed. `tools/ai/preflight.sh` passed all 12 gates, and `tier-precheck.py origin/lane/cloud-base-r188d` passed with seven callees checked. Focused ERT runs passed 7 tests across the loader reader and file-local copy suites. `files-test` ran 5 tests with one lightweight-source size failure and two skips; four additional ERT files exited during distilled startup before running tests.
