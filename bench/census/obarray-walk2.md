# Obarray walks on r105

Base: `5baa1da7e03c875db726dbdc259444edcc8bffd2`. The coordinator's
`74a5b6b4` dump measurements used five alternating repetitions with a
byte-compiled step on both engines. The table divides the times by all
visited symbols, including those for which `commandp` returns nil.

| Coordinator workload | NeLisp symbols | GNU symbols | NeLisp ns/symbol | GNU ns/symbol | Ratio |
| --- | ---: | ---: | ---: | ---: | ---: |
| Count every symbol | 19,251 | 44,659 | 355.1 | 12.7 | 27.9× |
| Walk with `commandp` | 19,251 | 44,659 | 4,253.2 | 24.7 | 172.3× |
| Difference between the two walks | 19,251 | 44,659 | 3,898.1 | 12.0 | 325.6× |

The second walk recognizes 3,166 commands in NeLisp and 3,746 in GNU. The
difference includes the additional callback bytecode and the difference
in the number of increments.

## `mapatoms`

- `scripts/nelisp-stdlib-prelude.el:4103` and `:4121` select the initial
  obarray, live private buckets, or the legacy private hash-table path.
  The initial obarray scans 1,048,576 native slots, each two 64-bit words,
  even when the live entries occupy about 1.8% of those slots. The length
  word distinguishes empty and tombstoned slots. The name buffer carries
  an index into the symbol mirror. `nil` and `t` are visited separately.
  See the intern layout at `lisp/nelisp-cc-nlstr-direct-ops.el:494`,
  insertion at `:563`, and tombstoning at `:1098`.
- `wf_map_intern_table_w` and `wf_obarray_next_symbol_slot`
  (`scripts/nelisp-standalone-build.el:37317` and `:37142`) skip aligned
  groups of eight empty slots. For each occupied slot, `wf_obarray_symbol`
  (`:37074`) follows the mirror record to its current cells vector,
  reads the canonical symbol by index, and checks that it has a name.
  The common route makes no per-symbol Lisp allocation. Missing cells
  use a scratch symbol view and canonicalization or a clone. The mirror
  is reread because Lisp callbacks can collect or grow the cells vector.
- `wf_obarray_call` (`:37270`) roots the symbol and passes it to
  `wf_cb_call_words` (`:23330`). A compiled closure reuses activation
  storage reserved at entry, but each call still sets up a frame, enters
  the bytecode VM, and returns through its call machinery. Other callbacks
  can take the generic function dispatch or the argument-cons fallback.
- GNU `src/lread.c:5142` (`map_obarray`) iterates bucket heads and follows
  `Lisp_Symbol` links. `mapatoms_1` at `:5151` passes the same symbol
  directly to `calln`. The table grows with occupancy, and the walk has no
  name-to-object mirror lookup.

Walk1's census is in the commit evidence and the r95/r97 receipts at
`a38677d13` and `dd40b6b92`. `4b166f885` repaired live private bucket
links after uninterning. `a97b4b2d4` reserved callback activation storage
and reduced the local r95 count from 57,864,878 to 56,879,128 Ir.
`dff233c35` simplified mirror decoding and brought it to 54,261,628 Ir
(6.2% below that reference). The r95 12.7× versus GNU and r105 12.0×
are whole-walk ratios. The same fixed-size sparse slot scan, dependent
mirror reads, and callback entry still run on r105.

## `commandp`

The r99 commandp-native1 lane (`b0ee40ab0`) already added tagged
inspection. The public Lisp owner at
`scripts/nelisp-stdlib-prelude.el:29229` enters a Lisp function,
checks availability, passes two arguments plus the specs table and a
four-key vector, and handles a decline. The primitive
`bf_commandp_tagged_w` (`scripts/nelisp-standalone-build.el:41036`)
validates keys and inspects the resolved object. `bf_commandp_resolve_w`
(`:40988`) chases the live function cell using `bf_function_cell_w`
(`:40976`), which reads a typed symbol at offset 24 or consults the
mirror for a symbol view.

| Object | NeLisp r105 path after resolution | GNU 31.1 `src/eval.c:2301` |
| --- | --- | --- |
| Unbound symbol / non-function | Nil function cell or unmatched tag returns nil | Return nil after resolving the function cell or rejecting its type |
| Bytecode with interactive slot | Read slot count, return t even for a nil interactive spec | Read closure size, return t |
| Plain bytecode / primitive | Check the doc slot when present, look up the installed object in the specs table, then check the alias chain's property | Read closure size or Subr interactive pointer, then check the alias chain's property if needed |
| Autoload | Read the fourth list item, then use no-slot handling if nil | Read the fourth item, then check the alias chain's property if nil |
| Interpreted closure / quoted lambda | Inspect the closure body or scan the lambda's top-level forms | Inspect closure slots or scan the quoted lambda's top-level forms |
| Keyboard macro | String or vector tag, then test the optional flag | String or vector tag, then test the optional flag |

The no-slot code is at `scripts/nelisp-standalone-build.el:41004`.
OClosure docs, a present `interactive-form` property, and unusual
representations can decline to the reference at
`scripts/nelisp-stdlib-prelude.el:29199`. A decline can signal or call
Lisp. Ordinary unbound and bytecode cases are already constant-time
inside the primitive. The Lisp entry and generic call route still run
for every symbol.

## Obarray completion

- The public owners at
  `packages/emacs-lib-core/src/emacs-minibuffer-builtins.el:398` and `:421`
  select the obarray branch. With the initial obarray, nil predicate,
  case-sensitive input, and no regexps, `:117` selects
  `wf_obarray_complete_w` (`scripts/nelisp-standalone-build.el:37217`).
  It scans by byte prefix, constructs the result names directly or
  maintains the common prefix, and can decline a string representation
  that requires character comparison.
- A predicate selects the Lisp callback at
  `packages/emacs-lib-core/src/emacs-minibuffer-builtins.el:155`. It
  reads the symbol name, checks the prefix, reads
  `completion-regexp-list`, calls the predicate for a surviving candidate,
  and either conses a result name or updates the common prefix. For
  nonempty input and a called predicate, it updates the native prefix
  filter to account for mutation of the input or case settings. The
  walk is live and the accepted names are the only list it constructs.
- `emacs-minibuffer-builtins--obarray-regexps-p` (`:110`) reads the
  active regexp list, dynamically binds `case-fold-search`, tests
  `string-match-p` until the first miss, and returns whether it reached
  the tail. With nil regexps, r105 skips the helper but still reads the
  list variable for each prefix match. This source inspection does not
  confirm the notes-4b call count on the coordinator's M-x profile.
  Arbitrary predicates can change the list for later candidates.
- GNU `src/minibuf.c:1604` and `:1835` (`Ftry_completion` and
  `Fall_completions`) visit live obarray entries and advance the iterator
  before calling predicates. `match_regexps` (`:1584`) runs only a C
  list loop and supplies the case table directly to the matcher.
  The literal `commandp` predicate calls `Fcommandp` directly.

## Local r105 control

The reader reports source revision `5baa1da7e` and SHA-256
`1ec2ecca0721a7af4eb69f16d7ad38a066ec9b3b4a4eaf3456dd2b2639fb2e3e`.
The locally baked dump has SHA-1 `0f4aae2e845b5984baa9e56c1a79198aa2479dca`.
The coordinator's pin was unavailable in this checkout. The local fixture
visited 45,982 symbols and found 3,748 commands in NeLisp. GNU 31.1
`-Q --batch` visited 18,280 symbols and found 3,123 commands.

The wall-time figures are medians of five alternating runs on CPU 4
with identical byte-compiled workload forms, two warmups, and fresh
temporary homes. The untouched control and Callgrind jobs used other
cores concurrently. The instruction counts subtract a zero-iteration
process from a process running the selected fixture in the same dump.

| Workload | NeLisp ms | GNU ms | NeLisp Ir | NeLisp ns/symbol | GNU ns/symbol |
| --- | ---: | ---: | ---: | ---: | ---: |
| `maw2` | 10.531 | 0.906 | 54,441,177 | 229.0 | 49.6 |
| `cmw` | 147.758 | 2.783 | 425,329,485 | 3,213.4 | 152.2 |
| `acw` | 2,563.993 | 1.406 | 6,379,397,571 | 55,760.8 | 76.9 |
| `acf` | 36.554 | 1.283 | 152,856,512 | | |
| `all-completions`, no predicate, empty input | 6.426 | 1.312 | | 139.8 | 71.8 |
| `all-completions`, empty input with `commandp` and regexp `^fi` | 2,284.338 | 2.983 | | 49,678.9 | 163.2 |
| `try-completion`, `fi` with `commandp` | 0.867 | 0.008 | | | |
| `try-completion`, `fi` with `commandp` and regexp `^file` | 45.743 | 1.282 | | | |

The `acw` 2× wall-time target was red on a separate comparison:
1,605.232 ms against 2.829 ms, a ratio of 567.5×. The no-op mapatoms
callback took 9.862 ms versus 0.778 ms in the median run. The count adds
0.669 ms over that median in NeLisp. The `maw2` Callgrind difference
attributes about 16.4 million Ir per walk to the fast bytecode loop,
15.3 million to the walker and its inlined lookup and slot scan, and
14.1 million to the lean callback activation. The per-symbol call ABI
therefore accounts for most of the remaining cost even if every
occupied slot is found immediately.

A compiled loop retained the result from each direct predicate call.
The median per call in ns was as follows.

| Object | NeLisp | GNU |
| --- | ---: | ---: |
| Unbound | 1,477 | 61 |
| Plain bytecode | 1,588 | 61 |
| Interactive bytecode | 1,398 | 65 |
| Interactive autoload | 1,500 | 74 |
| Plain autoload | 1,549 | 69 |
| Interactive interpreted closure | 1,556 | 61 |
| Plain interpreted closure | 2,096 | 53 |
| String macro | 1,513 | 69 |
| Vector macro | 1,432 | 58 |
| Non-function | 1,368 | 56 |

In the dump, `commandp` reports as a Subr because
`nelisp--mark-lisp-primitives` at
`scripts/nelisp-stdlib-prelude.el:32259` marks its existing Lisp body as
a GNU primitive. Calling it still dispatches that body and then the
tagged accessor. Direct attribution with the existing accessor found
16,666 declines on an untouched dump. After one ordinary lookup in the
interactive-spec table, 134 remained: 86 non-command Subrs, 43 plain
OClosures, and 5 interactive OClosures. A cold side index should not
force these ordinary function-cell queries back through Lisp.

## r109 follow-up: composed completion predicates

The control is `3ee2ef7d2` with a locally baked runtime dump (SHA-1
`dec2d1c019ba94a724e24bcd710c07d62ee788b1`). The GNU oracle is
Emacs 31.1 `-Q --batch`. These are medians of three calls on fresh
homes. The NeLisp walk saw 46,056 symbols and 3,748 commands. GNU saw
18,277 symbols and 3,123 commands in the timing fixture.

| Workload | NeLisp ms | GNU ms |
| --- | ---: | ---: |
| `mapatoms` counting symbols | 18.371 | 0.735 |
| `mapatoms` counting `commandp` | 68.298 | 2.271 |
| `all-completions` with literal `commandp` | 27.677 | 1.395 |
| `mapatoms` invoking the composed predicate | 104.979 | 3.832 |
| `mapatoms` with the composed predicate byte-compiled | 98.117 | 3.271 |
| `all-completions` with the composed predicate | 1,392.601 | 4.494 |
| `all-completions` with the composed predicate byte-compiled | 1,216.919 | 2.851 |
| Default inclusion predicate over the already-known commands | 28.968 | 0.379 |

The composed predicate is `(lambda (s) (and (commandp s)
(command-completion-default-include-p s (current-buffer))))`. It accepts
3,702 NeLisp commands and 3,050 GNU commands in the test buffer. A separate
instrumented run counted 46,055 `commandp` calls, 46,055 Lisp `funcall`s
and 46,146 `symbol-name` calls. `command-modes` ran about 3,768 times.
The instrumented counts include profiler activity. The difference between
`mapatoms` and `all-completions` with the same predicate places most of the
cost in the outer completion callback.

On r109, the Lisp callback is in
`packages/emacs-lib-core/src/emacs-minibuffer-builtins.el:176` and the
native iterator and callback entry are at
`scripts/nelisp-standalone-build.el:37208` and `:37255`. GNU minibuf.c
`Fall_completions` performs matching and result allocation in C and
invokes the predicate once for an eligible candidate. NeLisp's generic
obarray callback does the match and invokes the supplied predicate in Lisp
for each symbol. For literal `commandp`, the native collector already avoids
that callback.

`bf_commandp_detail_w` in `scripts/nelisp-standalone-build.el` inspects the
live callable. Bytecode with an interactive slot returns directly. A bare
bytecode function and a Subr use the interactive-spec registry and symbol
metadata. FX runs a Lisp closure body and has the same interactive header
as the interpreted closure. Autoloads use their inline interactive flag.
The remaining reference calls are for unusual metadata and OClosures.

### Command ownership census

The local obarray snapshot found 16,776 names interned in both engines.
Among the shared names, 35 had command status only in GNU and 21 only in
NeLisp. Most GNU-only roles here are void function cells in the local
NeLisp image. The NeLisp-only roles include Dired, widget input, and GUI
commands. The local command sets therefore do not form a strict subset.
The image also contains public library and standalone commands outside
the GNU `-Q` symbol set.

On r109 `search-forward` and `nlre--search-forward-entry` share bytecode.
The latter has no interactive slot, and obtains its interactive form
through `emacs-command-loop-builtins--register-command-specs` in
`packages/emacs-lib-core/src/emacs-command-loop-builtins.el:262`, which
keys the imported GNU C declaration by the shared function object.
`emacs-edit--forward-word-perbuf` inherits a declaration in the same way
and also has an inline declaration. `emacs-edit--forward-word-lisp`
has its own literal `interactive` form, which also makes the saved
`nelisp--forward-word-reference` a command. Public C names such as
`delete-region` pointed to the private provider symbol. Installing their
callable directly preserves the command behavior of a saved
`symbol-function` value when the public name is later rebound.

The GNU 31.1 command-set parity row uses the 16,775 printable ASCII
names in the shared snapshot. It records the count and SHA-256 of the
sorted commands after excluding the 56 existing command-role differences
listed in the test. A separate assertion in the same row covers all 20
identified private aliases and implementation helpers. The untouched
r109 image matched the command-set hash and failed the helper assertion
for all 20 names.

The byte-compiled composed-predicate gate row `acp` was red on the
r109 control at 6,545,486,240 instructions per call.

## Follow-up 2 instruction split on the pushed dump

The reader at `d17199be9` and NOINIT dump
`de25fe1757d3a70fb8e54a62ce8c0f0c4d830a21` were used before any code
changes. The pending r111 ref was unavailable. Callgrind 3.24.0
compared zero and two calls with separately byte-compiled predicates.
The loaded fixture produced an obarray of 46,053 symbols. The wrapped
predicate returned 3,682 completions. Its measured cost was 434,654,588
instructions per call.

| Component | Ir per call | Ir per symbol |
| --- | ---: | ---: |
| Obarray iteration, result construction, and call setup | 14,660,063 | 318.33 |
| Callback dispatch, bytecode, and operand evaluation | 154,885,188 | 3,363.19 |
| `commandp` implementation | 86,593,841 | 1,880.31 |
| `command-completion-default-include-p` | 178,438,174 | 3,874.63 |
| Conversion of accepted symbol names | 77,322 | 1.68 |
| Prefix matching for empty input | 0 | 0 |

The native call edges identify `wf_obarray_call`, `bf_commandp_w`, and
`nl_symbol_name_fast`. For default inclusion, a second callback used
`(and (commandp s) (current-buffer))` to retain the same early rejection
and buffer lookup. The difference of the two `wf_obarray_call` totals
includes the inclusion call and its final bytecode. The callback column
includes the remaining primitive dispatch and buffer lookup. A constant
nil callback took 46,679,607 instructions overall, including 32,927,895
under `wf_obarray_call`.

With `completion-regexp-list` bound to `("forw")`, the same walk used
2,850,606,730 instructions. The regexp callback accounted for
2,811,446,364 instructions across 46,053 invocations, and the actual
predicate ran only 222 times. The normal string regexp entry point already
has a plan cache. Completion still calls through the Lisp regexp entry
and rechecks the plan for every symbol.

## Parity controls for completion state

`par-obarray-fast-path-state` records fourteen observations from GNU Emacs
31.1 with `-Q`. It first checks for a compiler log left over from startup.
It then checks an in-place regexp edit between calls and
alternates two buffers with different local `completion-ignore-case` and
`case-fold-search` values. It records all match registers, including a
nonparticipating group, after literal and grouped matches with and without
case folding. It also replaces the commands' function objects and changes the
mode declaration on the same installed command.

The negative controls in `tools/ai/selfgate/obarray-fast-path-mutations.el`
each run in a fresh process. Each completed its fixture and produced a
different result from the GNU golden.

| Mutation | First relevant difference |
|---|---|
| `regexp` | `literal-after` kept `Jan` after the pattern changed to `jan`. |
| `live-regexp` | `literal-mutation` counted two matches and callbacks instead of one. |
| `buffer-local` | `literal-folded` lost `Jan`, and `group-folded-again` lost `jan`. |
| `command` | `command-after` kept `Jan` after the commands exchanged function objects. |
| `command-modes` | `mode-folded-after` still offered `jan` after the mode declaration changed. |
| `match-data` | `group-strict` exposed `(0 1 0 1)` in place of `(2 8 2 5 nil nil 5 8)`. |

To rerun one mutation, load the mutation file after dump reinitialization
and call `selfgate-obarray-fast-path-mutation` with its name and the absolute
path to `test/par-obarray-fast-path-state.el`. Use
`test/par-obarray-predicate-completion.el` for `live-regexp`. Compare the
printed rows with the corresponding `.gnu` file.

The bytecode guard has a separate negative control in
`par-obarray-predicate-completion`. In a diagnostic executable with the
live `commandp` binding comparison bypassed, the row printed
`(commandp-rebound nil)` where GNU printed `(commandp-rebound t)`. To
reproduce with a scratch source build, omit the
`wf_obarray_command_binding_p` condition in `wf_obarray_command_guard_p`
and run that parity fixture.

## `forw` result-set comparison

The clean GNU 31.1 `-Q` walk returned 39 names for `("forw")`. The
untouched r109 dump returned 56. The `49d13a9e9` dump and the current dump
each returned 52. All three NeLisp results contained every GNU match.
The literal and `\\(forw\\)` agreed with and without case folding on each
engine. The 141-versus-148 result from the initialized everyday-ops
session did not reproduce with these startup inputs.

Two of the additional clean NeLisp matches were present as symbols on
both engines. GNU had a noninteractive autoload for
`text-property-search-forward` and no function cell for `widget-forward`.
The NeLisp image had already loaded the interactive definitions from
`vendor/emacs-lisp/emacs-lisp/text-property-search.el:32` and
`vendor/emacs-lisp/wid-edit.el:1387`. Loading those two public libraries
on both engines equalizes those declarations.

`par-obarray-forw-completion` uses the shared startup inventory after
loading those libraries. Its fixtures include an interior substring in
a multibyte name, an uppercase variant, a propertized name, a matching
noncommand, and a command whose name fails the regexp. The four sorted
GNU goldens match on untouched r109, `49d13a9e9`, and the current dump.

## Follow-up 4 startup command inventories

The comparison starts both engines with `-Q --batch` and fresh temporary
homes in `lisp-interaction-mode` in `*scratch*`. `R4a` is a composed
`commandp` and `command-completion-default-include-p` walk. A second capture
uses `read-extended-command-1` to include its obsolete-command filter.
`R4r` passes the literal `#'commandp` to `all-completions`. An independent
`mapatoms` walk tests the prefix and regexp against each symbol name
before checking command status. The count alone cannot distinguish a
filtering discrepancy from different startup declarations.

The previously pushed `d74890a3d` image has 52 `R4r` matches against 39
in the local GNU 31.1 batch image. It contains all 39 GNU names. The
literal, grouped, folded and nonempty-prefix results equal the independent
walk on both engines. `text-property-search-forward` and `widget-forward`
are the overlapping symbol names with a different command status. The
first is a noninteractive autoload in GNU startup, and the second has a
void function cell. Loading the two public libraries makes both commands
match. The remaining 11 names are absent at GNU startup.

GNU `src/minibuf.c:1941–1956` applies the prefix and then `match_regexps`
to the candidate name before invoking the predicate. It calls `Fcommandp`
directly for the symbol `commandp` and uses the internal matcher with the
current case table (`src/minibuf.c:1584`). Before this follow-up, the
NeLisp obarray branches consulted the public Lisp bindings for both
operations. Rebinding either to a function returning nil removed a
matching command in NeLisp while GNU retained it. The fixes preserve the
internal dispatch and still invoke composed Lisp predicates normally.
The GNU row also covers the literal and grouped result sets with and
without folding and a nonempty multibyte prefix.

The unfiltered `R4a` counts on `d74890a3d` were 3,683 and 3,047. There
were 790 NeLisp-only names and 154 GNU-only names. The NeLisp-only
inventory consists of 21 private bindings, three preloaded functions
with GNU startup autoloads, and 766 other names, primarily public
library commands absent from bare GNU startup. The three autoloads are:

| Name | GNU startup command | GNU inclusion in `*scratch*` |
| --- | --- | --- |
| `comint-redirect-send-command` | Yes | No |
| `comint-redirect-send-command-to-process` | Yes | No |
| `text-property-search-forward` | No | No |

The two Comint commands declare `comint-mode`. The preloaded bytecode
stores those modes in slot five, and GNU's autoloads store them in the
interactive metadata. The NeLisp `command-modes` implementation skipped
both forms. The repaired inclusion matches GNU for both modes and also
sees replacement of the function object. `text-property-search-forward`
is interactive after the library loads on both engines.

The private bindings were 15 duplicated TUI commands, three Custom
fallbacks, the server adapter, the native `kill-line` implementation,
and `startup--setup-quote-display`. The last gained command status after
startup installed an alias to the
interactive `ignore` function. A startup probe in the protected row
covers this phase. GNU 31.1 generated different shared-command hashes in
the coordinator and cloud builds. The golden accepts both recorded
fingerprints of the shared inventory and prints any other count and hash
as a failure. Removing `forward-word` was a negative control and failed.
