# CXELisp2 reader, printer, format, and number parity

The corpus in `test/par-cxelisp2-corpus.el` uses LCG seed `246813579` and emits 20,000 generated text inputs. Its GNU 31.1 golden is `test/par-cxelisp2-corpus.gnu`, generated twice from `/tmp` with `LC_ALL=C.UTF-8` and `TZ=UTC`; the outputs were byte-identical. Inputs cover radix and large integers, float limits, infinities and signed NaNs, escaped and multibyte strings, character modifiers, quoted symbols, labels and cycles, records, char tables, bool-vectors, byte-code, hash tables, text properties, comments, malformed dispatch, and truncation. Byte-code input is a fixed GNU-printed form so byte-compiler differences cannot affect the seed.

## Counts

| Group | Before | After | Evidence |
|---|---:|---:|---|
| Seeded reader corpus | 20,000 inputs; 3,145 differing output lines | 20,000 inputs; 1,325 differing output lines | Dynamic runtime, direct row load; 20,751 output lines |
| `format` / `format-message` | 1,432 cases; 59 differing cases | 1,432 cases; 0 format-conversion differences; 4 text-property helper failures | Dynamic runtime direct load; `object-intervals` was unavailable |
| Existing reader, printer, number, and time rows | 970 cases; 0 differing cases | Not rerun through the dump harness | Prebuilt runtime row harness |
| Reader labels, cyclic random graphs | 600 cases; 0 differing cases | 600 cases; 0 differing cases | Dynamic runtime direct load |
| Time arithmetic and bignum division | 156 cases; 0 differing cases | 156 cases; 0 differing cases | Dynamic runtime direct load |
| Fixnum arithmetic and JSON floats | 57 cases; 0 differing cases | 57 cases; 0 differing cases | Dynamic runtime direct load |

The 1,325 remaining corpus differences group by cause as follows:

| Cause | Differing output lines |
|---|---:|
| Byte-code `princ` octal escaping | 294 |
| Char-table reader support | 274 |
| Malformed dotted list `(a .)` accepted | 258 |
| Bool-vector `#&` dispatch | 255 |
| Trailing symbol escape at EOF | 244 |

The format row’s 59 original mismatches were 50 nonfinite `%d`/`%i` cases, 3 float integer conversions at precision zero, 4 alternate-radix zero cases, and 2 oversized `%c` error-data cases. The `format` definition now handles these cases; focused GNU/runtime comparisons pass.

## Limits and decisions

The dynamic build completed, but its cold image is not compatible with `build/nemacs-runtime.dump` (`nemacs-runtime-dump-reinit` is absent). Therefore the dump-row runner could not be used with `target/nelisp-dynamic`; direct row loading was used for after-build evidence. The four remaining `par-pt1-format` failures are text-property probes that call `object-intervals`, which is unavailable in the direct runtime image. Several broad requested groups, including `string-to-number`, `number-to-string`, all arithmetic functions, and the complete time directive/zone matrix, were not added to the corpus or exhaustively compared.

No native reader changes were made. The five corpus causes above remain open, along with full cross-runtime coverage for the untested groups. The generator uses fixed syntax and deterministic state only; no date or external random state enters its output.
