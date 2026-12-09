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
