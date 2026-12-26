# Primitive speed census, part 2

Preliminary local data only; the branch-matched runtime was built with `make standalone-reader-dynamic`. `perf` and Callgrind are unavailable, and `perf_event_open` is denied, so these are byte-compiled long-loop timings with an empty-loop subtraction. Times below are for a pair of forward/backward calls per loop (2,000,000 calls), median of five runs.

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `forward-char` | short ASCII | 0.0230 | 0.0690 | 3.0x | Profile unavailable; Lisp path reads point/min/max and calls `nelisp-ec-goto-char`. |
| `forward-char` | long ASCII | 0.0210 | 0.0862 | 4.1x | Profile unavailable; same Lisp path. |
| `forward-char` | multibyte | 0.0267 | 0.0704 | 2.6x | Profile unavailable; same Lisp path. |

`goto-char` was measured separately with 10,000,000 calls and a paired old/new wrapper check. Its times were too noisy to rank, and removing the `fboundp` check did not improve the paired runtime measurements, so that source edit was reverted. The semantic comparison row remains in `test/par-goto-char-speed2.el`.

## Forward-char design decision

There is no `forward-char` native call entry in the current FXIR table. The polyfill makes separate point, point-min, point-max, and goto-char calls. A direct leaf could accept nil or a fixnum, compute `PT + N`, and update PT when the result is within BEGV..ZV. It would decline invalid types and boundary crossings to the existing Lisp path, preserving its type errors and clamped `beginning-of-buffer` / `end-of-buffer` behavior. Expected fast-path cost: decode the optional argument, read PT and bounds, add and compare, write PT, return nil. This needs a native-entry design and instruction evidence before implementation.

The census and before/after table are incomplete. See `handoff-cxspeed2.md` for counts and the next item.

`forward-line` was measured with 200,000 calls per row (100,000 forward/backward pairs), median of five runs:

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `forward-line` | short ASCII | 0.0086 | 0.0217 | 2.5x | Profile unavailable; Lisp path calls point/bounds/EOL/goto helpers. |
| `forward-line` | long ASCII | 0.8170 | 0.4788 | 0.6x | Runtime polyfill scans line endings through its direct substrate loop. |
| `forward-line` | multibyte | 0.9899 | 0.9676 | 1.0x | Runtime polyfill scans line endings through its direct substrate loop. |

The GNU and runtime result/point pairs matched for short, long, and multibyte inputs (3/3). No change was made. The existing direct native call leaf for `forward-line` would need a design that accepts an integer count, scans newline bytes while tracking character and byte positions, updates point, and returns the remaining line count. It should decline unsupported buffer representations or edge cases to the Lisp polyfill. Expected cost is one argument decode plus one scan over the requested text distance, with no per-line Lisp helper dispatch.

`beginning-of-line` was measured by pairing `end-of-line` reset calls with a call to `beginning-of-line`, subtracting the reset loop (100,000 target calls per row), median of five runs:

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `beginning-of-line` | short ASCII | 0.0312 | 0.0463 | 1.5x | Profile unavailable; polyfill calls `line-beginning-position` then `nelisp-ec-goto-char`. |
| `beginning-of-line` | long ASCII | 0.0184 | 0.0518 | 2.8x | Profile unavailable; same two-call Lisp path. |
| `beginning-of-line` | multibyte | 0.0180 | 0.0782 | 4.3x | Profile unavailable; same two-call Lisp path. |

The GNU and runtime return values and points matched on all three shapes. No change was made. A direct leaf would need to handle nil/fixnum N by scanning to the requested line start and writing point; it should decline unsupported argument types or buffer states. For N=1, expected cost is one point/bounds read, a backward newline scan, one point write, and nil return. A new native leaf needs instruction evidence and a field-motion compatibility design before implementation.

`line-number-at-pos` was measured at a fixed position (200,000 calls per row), median of five runs:

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `line-number-at-pos` | short ASCII | 0.0083 | 0.2770 | 33.4x | Profile unavailable; no Lisp definition in the repo index. |
| `line-number-at-pos` | long ASCII | 2.7147 | 0.6633 | 0.2x | Runtime is faster for this repeated long-position case. |
| `line-number-at-pos` | multibyte | 2.6358 | 0.6693 | 0.3x | Runtime is faster for this repeated long-position case. |

GNU/runtime results matched on all three positions (3/3). A direct `line-number-at-pos` leaf for nil/fixnum positions could validate and clamp the character position, convert to byte position, scan newlines from the accessible start, and return one plus the count. Expected cost is one argument decode and a scan proportional to the distance; marker and absolute/narrowing cases should decline unless the entry handles their byte-position rules.

`count-lines` was measured over `1..point-max` (20,000 calls per row), median of five runs:

| Function | Shape | GNU seconds | Runtime seconds | Ratio | Where time goes |
|---|---|---:|---:|---:|---|
| `count-lines` | short ASCII | 0.0252 | 0.0077 | 0.3x | Runtime scans the buffer string once per call. |
| `count-lines` | long ASCII | 0.2668 | 0.2098 | 0.8x | Runtime scans the buffer string once per call. |
| `count-lines` | multibyte | 0.2833 | 0.1939 | 0.7x | Runtime scans the buffer string once per call. |

GNU/runtime counts matched for full, half, and reversed ranges on all shapes (3/3). No fix is indicated by these measurements.
