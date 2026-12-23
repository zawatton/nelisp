# Subr value census on r178

Base: `origin/lane/speed-base-r178` at `82acc15d173bacb182c4224993a3d6b549076c66`.
Locations below refer to that revision.

## Producers and transport

| Location | What crosses the boundary |
| --- | --- |
| `scripts/nelisp-standalone-build.el:63893,76587,76626,76942,76962` | Boot installs kind 20 for the reader builtin arity inventory, including entries without a direct-call ID. The box contains the packed descriptor, one traced child containing the private `(builtin NAME)` list, and an optional image-safe relative argv entry. The three private regexp/match-data entries use separate installation and public names. |
| `lisp/nelisp-cc-env-lookup-function.el:83,117` | The public word, status and copied-view function lookup APIs all unwrap kind 20. The raw status API preserves the object. Internal native callers of the public APIs currently depend on their list result. |
| `scripts/nelisp-standalone-build.el:44723` | The public `symbol-function` kernel reads through the unwrapping lookup, including positioned-symbol reads. |
| `scripts/nelisp-stdlib-prelude.el:30521` | `indirect-function` follows aliases through `symbol-function` and returns the terminal value. It needs no reconstruction. |
| `lisp/nelisp-cc-fx-call-primitives.el:23,3653`; `scripts/nelisp-aot-bytecode.el:1570` | The bytecode/FX opcode reads the function cell through a separate word fast path and unwraps there. Slow dispatch can reach the public kernel. Bytecode CALL has raw Subr routes independently of the opcode that reads the cell. |
| `scripts/nelisp-standalone-build.el:29363,29457,30900,31664,50869,78544`; `lisp/nelisp-cc-fx-call-primitives.el:3671` | Bytecode, FX and tree evaluation dispatch raw Subrs on selected fast paths, but fall back to the child descriptor for native arms or list apply. Keep the private argument and error paths distinct from application of a Lisp value. |
| `scripts/nelisp-standalone-build.el:73371,73383` | `fset` recognizes the original child cons by identity and tries to find its parent via the current name cell (or the private regexp name). A captured definition must retain its own identity even if either name is rebound. |
| `lisp/nelisp-native-funcall-v2.el:52,239`; `scripts/nelisp-stdlib-prelude.el:33656,34204` | Provider closures and native initializer rows capture definitions as words. The provider table also contains Lisp implementations and explicit synthetic builtin values. Its final loop installs the values as private bytecode providers. |
| `scripts/nelisp-aot-bytecode.el:941,987`; `scripts/nelisp-boot-image.el:701`; `scripts/build-nelisp-bootstrap.el:1062` | Native bytecode guards snapshot definitions. Boot-image generated source re-resolves named captures. Runtime closure captures and in-memory bytecode constants hold ordinary object words. No Lisp reader round trip is needed for an in-memory Subr constant. |
| `scripts/nemacs-runtime-image-preload.el:682,713,778,814,1047`; `scripts/nemacs-runtime-dump-reinit.el:837` | Baked advice and provider rows retain or restore function objects and already use `subrp`/closure predicates. Audit every capture against the live function cell and its baked tier. |
| `scripts/nelisp-standalone-build.el:10458,10566,14018,21422` | Image GC, heap GC, compaction edge rewrite and streaming dump relocation already follow kind 20's single child word. Symbol cells, vectors, captured values and hash keys already carry tagged words. These branches cover the tagged WORD. The 32-byte root-slot representation has a separate walker and triggers the stop condition below. |
| `lisp/nelisp-cc-reader-parser.el`; `scripts/nelisp-stdlib-prelude.el:23053,23325,23488` | Printed Subrs are unreadable GNU syntax. Printer traversal currently excludes sentinel lists from `print-circle` and prints them as Subrs. The reader creates ordinary lists for `(builtin NAME)`; keep that behavior and remove their callable status. The binary arena dump transports the object directly. |
| `scripts/nelisp-stdlib-prelude.el:9447,30429`; `scripts/nelisp-standalone-build.el:44554,44617,44640,48545` | `cl-type-of` delegates to classification. The kernels recognize legacy builtin conses as `subr`; the type kernel already recognizes kind 20, but `subrp` currently recognizes kinds 18 and named 23 plus the cons spelling. |
| `scripts/nelisp-standalone-build.el:28883,47569–47627`; `scripts/nelisp-stdlib-prelude.el:29137–29278` | `eq` uses identity, while `equal` has structural cons paths. Actual Subr keys should take the opaque identity paths in `equal`, `sxhash-eq`, `sxhash-equal` and hash lookup. Never hash the descriptor list as if it were the public value. |

## Consumers of the builtin head

| Location | Information or dispatch needed |
| --- | --- |
| `scripts/nelisp-stdlib-prelude.el:4110,4115,11086,11113` | Wrong-arity payloads for `min`/`max` and the function documentation dispatch. |
| `scripts/nelisp-stdlib-prelude.el:23053,23325,23488,30429,30665,30690,38053` | Printer classification, circular traversal, type, arity and name. Use the Subr predicates and accessors on public values. |
| `scripts/nelisp-stdlib-prelude.el:11294,24243,29137,29278,33556,33565` | Explicit literal `fset` calls restore or alias native implementations. Capture the installed values before replacement, including the two process operations. |
| `scripts/nelisp-stdlib-prelude.el:33386–33415,35016` | Special-form setup, replacement of the internal Lisp fallback, macroexpansion of the fallback. A form's name and unevaluated arity belong to its object. The fallback is private implementation data. |
| `lisp/nelisp-native-funcall-v2.el:52–265` | Literal builtins used by native reference closures and fallback initializers, including string-name canonicalization. They select the original operation independently of the current public cell. |
| `lisp/nelisp-eln-native-subr.el:360–376`; `lisp/nelisp-eln-callable-import.el:710,925` | Canonical builtin import looks for the registered primitive name and has a synthetic-list fallback. Admit canonical objects by name/identity. |
| `lisp/nelisp-stdlib-eval-core.el:32,184`; `lisp/nelisp-stdlib-misc.el` | Lisp reference evaluator and misc type classifier recognize the sentinel. Keep their private dispatch protocol distinct from accepting a Lisp cons as a function. |
| `scripts/nelisp-standalone-build.el:26678,26873,27843`; `lisp/nelisp-cc-fx-call-primitives.el:37–45,3853`; `lisp/nelisp-cc-fxir-native.el:1734–1807` | Bytecode and FX helpers recover the builtin name, classify arguments, and pick a native arm or generic fallback. Preserve all entry rows and raw guards. |
| `scripts/nelisp-standalone-build.el:44461,44481,44558,44617,44686,48545` | Native command metadata, type, `functionp` and `subrp`. Command metadata is keyed by the function object. Special forms remain Subrs with `functionp` false. |
| `scripts/nelisp-standalone-build.el:50671,51250,71056,71854,72380,73385,73517,75252,76769,77530,77963` | List apply, arity dispatch, eval, special installation, fset identity recovery and fast-path recognition. These extract a name or test the old representation. Both symbol and direct-value apply paths must reject user conses. |
| `scripts/compile-elisp-objects.el:1634`; `lisp/nelisp-cc-evalport-aot-builtin-calln.el:28`; `packages/nelisp-sys/eval-port/nonenv-aot-builtin-call1.nl:17,74`; `packages/nelisp-sys/eval-port/bootstrap.nl:17,171` | Native compiler bridges synthesize sentinel inputs for the private evaluator ABI. They need a trusted internal call path or a canonical Subr lookup. |
| `lisp/nelisp-cc-evalport-bootstrap.el:7`; `lisp/nelisp-cc-evalport-combiner-apply.el:7` | Checked-in generated early bootstrap and combiner source. The early mirror installer creates sentinel-only cells. The reader build substitutes its own implementations for several routines, so audit the effective source as well as these fixtures. |
| `scripts/nelisp-standalone-build.el:83134–83178` | Generated arity acceptance invokes synthetic sentinel lists. Change it to use actual saved Subrs and separately assert rejection of forged lists. |
| `vendor/emacs-lisp/help-fns.el:1126`; `vendor/emacs-lisp/emacs-lisp/nadvice.el` and `pcase.el` | GNU consumers inspect cons shape, callable type and advice metadata. The existing source should work with the correct value. |

## Which cells lack kind 20

- The standalone reader validates an arity row for every production reader builtin
  (`scripts/nelisp-standalone-build.el:50521`), so the ordinary starter cells
  are already boxed. A missing direct-call ID is independent of boxing.
- The GNU special-form family in `scripts/nelisp-stdlib-prelude.el:33386`
  is installed separately: `if`, `let`, `let*`, `setq`, `while`, `progn`,
  `quote`, `function`, `condition-case`, `unwind-protect`, `catch`, `and`,
  `or`, `cond`, `prog1`, `defvar`, `defconst`, `interactive`,
  `save-current-buffer`, `save-excursion`, `save-restriction` and `inline`
  (an alias to `progn`). The constructor uses a marked list with a Lisp
  fallback. Several evaluators also have native unchecked entry points.
- The explicit literal `fset` and provider paths in the tables above can
  leave a sentinel in place of a boxed reader cell. The old
  `nl_fset_store_def` preserves a newly fabricated list rather than finding
  an existing Subr for it.
- Named Lisp primitives, including the regexp implementations that already
  pass the atom checks, use the callable kind-23 variant. Detached
  NativeSubr records use kind 18. These already have Lisp-visible identity;
  ordinary Lisp implementations and macros are not primitive Subrs just
  because GNU implements a function of the same name in C.

## Stop condition: the rooted native ABI needs a GC rule

The boxed WORD and its 32-byte view both name the same Subr. The rooted native
CAR and CDR gateways accept general Lisp lists and must return any element into
the pinned output slot. They use `nl_native_store_word_v2`, which calls
`nl_sexp_clone_into` on a tagged WORD. A Subr becomes tag 20 in the first word
of the slot and the backing box pointer at +8
(`lisp/nelisp-cc-rootstack.el:909–974`,
`lisp/nelisp-cc-sexp-clone-into.el:173–208`). Existing compiled callers use
these pinned slot addresses, including the rooted CFG emitter
(`lisp/nelisp-bytecode-native-rooted-cfg-emit.el:133,155`).

The collector walks those pinned slots (`lisp/nelisp-cc-rootstack.el:979,1016`).
`nl_gc_mark_legacy_slot` has no tag-20 arm, so it does not trace the box when the
output slot is the only live reference. `nl_compact_rw_legacy_slot` and
`nl_fa_slot` also omit the view's +8 edge
(`scripts/nelisp-standalone-build.el:11404,14078,21437`). Ordinary reader
Subrs live in the boot region, but that does not supply the missing root rule
for a heap special-form object or relocate a persisted view's backing pointer.
The tagged-WORD walkers alone therefore do not suffice. Preserving the
existing native slot ABI requires recognizing this view in the collector.
This finding does not establish a need to change the on-disk byte layout.

The GNU Emacs 31.1 host probe executed the r178 CAR gateway, clone, root walk and
dump walk forms with instrumented memory and edge recording. It passed a cons
with a kind-20 WORD in its car and inspected the output as the sole root.
The result was tag 20 with **zero** mark or relocation calls. The tagged-WORD
control reached the backing box in both walks. This is a source-level
edge test, not a full dump/restore run.

## Identity and landing order

A lookup must return the same live object on every read of the same cell.
`fset`/ `defalias` copy that object word. Aliases, captured closures,
bytecode constants and hash keys agree with the cell across collection and
dump relocation. Across processes compare the restored references with one
another using `eq`; raw addresses may change. Primitive names are metadata
and must never stand in for object identity after rebinding.

The following steps are conditional on resolving the collector boundary.

1. Teach introspection, printing and special dispatch to accept real Subrs.
   Migrate synthetic internal captures to installed values while keeping
   existing lookup entry points working.
2. Return cell words from public lookup and opcode paths. Store those words
   directly through fset. Convert special-form publication to boxed
   objects with private, rooted fallback data.
3. Remove Lisp-list callability and type spoofing at all public dispatch
   boundaries. Preserve the native call entries and verify advice,
   function-cell aliases, printers, compilers and metadata.
4. Run GNU goldens and guard mutations, then use a freshly measured r178
   release as the Ir and baked-tier control. Commit the self-gate receipt
   alone after the implementation and test commits.
