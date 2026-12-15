# Comment and indent performance review · r137 at 8b6c81b0b

**Revise before implementation.** Use the supplied synscen2 totals as budgets. Advice counts visible Lisp calls, missing internal GNU C work and NeLisp direct calls. The ratios compare buckets. For example, R3c regexp time per visible call differs by ~388×, and the mix may differ too. Matching spans constrain scanner work only.

Below, S = `packages/emacs-lib-core/src/emacs-syntax-table.el`, P = `scripts/nelisp-stdlib-prelude.el`, F = `lisp/nelisp-cc-fx-call-primitives.el`. GNU paths refer to 31.1.

## Findings by item

1. **Sample first. Narrow the interval change.** Split get/put/remove by caller, key, object and direction. Count nested calls once (P:16129–52 falls through to get-text-property). Parse already gates on presence and runs to the next syntax change or propertization frontier (S:713–22,742–62). Forward comment uses text intervals (P:18986–19001). A plausible outlier is skip-syntax. Even unrelated aliases or defaults can enable a get-char-property per character (S:1319–54). GNU skip uses syntax state and interval `textget` (src/syntax.c:389–435,2172–2225). Mirror this with directional **text** runs for that scanner. The proposed char API includes overlays and can change GNU results. Keep overlay priority/window semantics for real char callers. Compare effective values including categories, aliases and defaults (src/intervals.c:1706–55). Test lookup off, descriptor flags vs tables, backward point−1, narrowing, and callbacks changing properties at the frontier (src/syntax.c:483–525). Reacquire state after callbacks. Split raw byte spans at the gap, independently of property boundaries.

2. **Use rxcore1 with traced patterns.** GNU lisp/newcomment.el:947 calls a function. Its syntax branch parses then backs up testing looking-at. Only the other branch searches directly (485–523). Replay both, continuation searches (1012–26), and actual propertizer/string patterns, hits and misses. Split native acceptance, Lisp fallback, compilation, text copying and execution (lisp/nelisp-stdlib-regexp.el:4868–99,4947–68). Target GNU cached compile_pattern and two-span re_search_2 (src/search.c:197–239,1207). Check bounds, case folding, syntax classes, captures, match data and point on failure.

3. **Keep general lowering. Skip the map writer.** Run Callgrind on the matching unstripped executable, subtract zero trips and normalize self Ir by trips and characters (bench/selfgate/syntax-scan1-pps-callgrind.tsv:1–9). Join symbols or nm ranges to the same build’s row names and IDs (lisp/nelisp-cc-fxir-native.el:1375,2025–51). lisp/nelisp-fxir-native-data.el:219–225 already identifies parse-interval 4301, skip 4302 and parse 4304. Separate wrappers, shared helpers and VM dispatch by call edges or isolated replays. A static address cannot identify the active interpreted function. Inspect generated loads first (fast aref exists at lisp/nelisp-cc-fxir-native.el:506–07). Compare S:499–551,763–78 against GNU scan_sexps_forward’s cursor (src/syntax.c:3174–3216). Check multibyte offsets, split delimiters, escapes, resumed state and early stops.

4. **Keep a separate indent benchmark.** Lisp source establishes neither execution tier nor dispatch share. Split the two functions, verify live FX/bytecode coverage, then separate dispatch (GNU src/bytecode.c:481), column work and edits. See vendor/emacs-lisp/emacs-lisp/lisp-mode.el:1006–1151 and vendor/emacs-lisp/indent.el:331–352. Compare P:16922–27 with GNU current_column’s point/modification cache (src/indent.c:329–355). Test tabs, display widths and point.

5. **Profile edits now.** GNU lisp/newcomment.el:938 keeps a copied end marker alive. NeLisp’s delete leaf rejects markers, overlays or properties (F:100–101,857–871,1404–06). Count declines and reference adjustments (P:13511–45,15685–96). Missed advice cannot prove fast deletion. Measure bytes copied per edit. Skip requests a whole-buffer snapshot (S:1319) rebuilt after tick changes even under narrowing (P:13310–21). Double line count at fixed width to expose quadratic traffic. Mirror GNU gap traversal (src/syntax.c:2172–2202) and del_range_1 (src/insdel.c:1870). Split restriction changes, marker shifts, hooks, undo, continuation replacement, PPSS invalidation and GC. Verify combined changes, marker positions and final text (lisp/newcomment.el:959–1045).

## Recommended order and potential savings

Seconds per R3a / R3c. Illustrative savings assume 2× on the entire named bucket unless specified. Multiply by the measured affected fraction and rebaseline after each change.

| Order | Work | Seconds saved |
|---|---|---|
| 1 | Caller samples, symbol attribution and edit scaling | 0 |
| 2 | Confirmed redundant property calls, reduced to GNU counts at constant unit cost | 0.453 / 0.026 at R3c’s observed 1.67× count gap |
| 3 | Snapshot and edit work within residual | unknown / 0.434 |
| 4 | Regexp at 10× across all paths | 0.838 / 1.418 |
| 5 | Indent and shared VM | 1.063 / unreported |
| 6 | Parse, skip and PPSS | 0.834 / 0.942 |
| 7 | Propertization and rules | 0.212 / 0.369 |

**Parity still requires fewer repeated passes.** Even 10× across both plain rows leaves 579 / 513 ms against 148 / 72 ms. Track regions extended, cleared and reparsed per edit against GNU syntax-propertize and syntax-ppss-flush-cache (lisp/emacs-lisp/syntax.el:395–462,544–582). Preserve extension hooks and invalidation on edits. Gate each lane on unadvised wall time, scaling and GNU state/output equality.
