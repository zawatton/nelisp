# Doc 253 width census

Measured the stage-2 source tree after merging r107 (`8e28d640b`), at
`074a656de`. These are static source counts for rules 1–7, including the
width-aware reference decoder and word-operation helpers in rules 3 and 5.
[Doc 253](../../docs/design/253-value-width-profiles.org)

## Runtime, hardest first

| Rank | Category | Source sites | Work to route through the helpers | Representative locations |
|---:|---|---:|---|---|
| 1 | FFI | 38 | Separate native address and size arguments from explicit 64-bit scalars. The fixed dispatch, platform loader and libffi call frames each depend on their calling convention and C layouts. Word helpers cover the Lisp side of those signatures. | `scripts/nelisp-standalone-build.el:45812` default i64 dispatch for integers and pointers, `packages/nl-ffi/src/nl-ffi-loader.el:943` ELF64 program header fields, `packages/nl-libffi/src/nl-ffi-libffi.el:104` eight-byte argument type pointers, `packages/nl-libffi/src/nl-ffi-libffi.el:140` mixed native argument storage. |
| 2 | Dump/image | 99 | The packed arena flattener and restore paths share field tags, offset widths and addresses. A profile needs matching writers, admission checks and relocation rules for raw addresses and Lisp words. The logical heap image serializes values by kind and identity. | `scripts/nelisp-standalone-build.el:393` preferred base above 4 GiB, `scripts/nelisp-standalone-build.el:17564` raw and tagged fields share an eight-byte relocation path, `scripts/nelisp-standalone-build.el:63376` relocation validation assumes an eight-byte destination, `scripts/nelisp-standalone-build.el:63429` eight-byte field load and rebase. |
| 3 | `.eln` ABI | 112 | Admission and emission need both the native machine/layout profile and the Lisp word profile. GNU's wide-int MSB tags also require translation at any future admitted GNU W32 boundary. Import tables, callback frames, code emission and object projection have different width dependencies. | `lisp/nelisp-eln-abi.el:35` GNU producer profile, `lisp/nelisp-eln-string.el:32` descriptor widths and offsets, `lisp/nelisp-eln-limple-code.el:60` native import-table stride, `lisp/nelisp-eln-system-loader.el:259` native `Dl_info` fields. |
| 4 | GC mark and sweep | 58 | Preserve the distinction among a typed Lisp edge, a native owner/link and an address carried in an integer. Marking, weak edges and conservative scans must agree with the object layout before sweep interprets native headers and links. | `scripts/nelisp-standalone-build.el:9860` direct untag in the marker, `scripts/nelisp-standalone-build.el:10148` weak-edge decode, `scripts/nelisp-standalone-build.el:11461` sweep loads the native hole-map base, `scripts/nelisp-standalone-build.el:12095` conservative address/word scan. |
| 5 | Object layout constants | 52 | Move each object's field kinds, widths and alignment into a shared layout description. Keep the Lisp-word width independent of native pointer and size fields. Each layout's allocation and access sites must use the same offsets. | `lisp/nelisp-sexp-layout.el:101` Lisp container stride, `lisp/nelisp-sexp-layout.el:151` string data pointer, `scripts/nelisp-standalone-build.el:483` native chunk link offset, `scripts/nelisp-standalone-build.el:4688` symbol cell stride. |
| 6 | Casts and decoders | 254 | The broadest group is mostly local replacement of direct untagging and dereferencing. Generated fast paths need to emit the same word operations through the shared helpers and preserve the LP64 lowering. | `scripts/nelisp-standalone-build.el:7324` unified word accessor still decodes directly, `lisp/nelisp-cc-evalport-aot-apply.el:49` direct symbol header read, `lisp/nelisp-cc-fx-call-primitives.el:2133` raw word-to-address bridge, `lisp/nelisp-cc-fxir-native.el:524` generated cons access. |

### Counting method

Count one named definition at its source location when it contains an
explicit width marker. A quoted generator template on one source line
counts as one location. Assign each location to its primary category in
the table. These counts are a lower bound for source audit work. Generated
expansions and width assumptions implied by a caller need owner review
as the activation stages reach them.

- **FFI** scans `packages/nl-ffi/src`, `packages/nl-libffi/src` and the
  standalone FFI dispatcher family for u64 memory access, ELF64/x86-64 and
  native syscall markers, or the i64 argument convention.
- **Dump/image** scans standalone `nl_fa_*`, `nl_cold_*`, `nl_dump_*` and
  their dump/relocation generators plus `scripts/nelisp-boot-image.el`.
  Select u64 physical fields, swizzle/relocation records and fixed-base
  constants. Semantic u64 fields in the logical serializer are outside
  this physical layout count.
- **`.eln`** scans `lisp/nelisp-eln-*`, `.eln` callback templates and
  standalone `.eln` bridges for profile/tag tests, native address fields,
  fixed descriptor layouts, indirect calls and x86-64 emitter operations.
  The generic fixed-width Lisp-word read/write helpers retain their width.
- **GC** scans mark, weak, pin, conservative, sweep and free-list routines
  for inline untagging, address-bearing u64 accesses or u64 loads that feed
  marking. **Layouts** count named field offsets and storage sizes for
  object layouts and arena chunk descriptors.
- **Casts** scan the remaining definitions in
  `scripts/nelisp-standalone-build.el` and `lisp/nelisp-cc-*` for the
  common accessors and inline tag subtraction or masking tied to a memory
  access or address binding. Repeated accesses inside one definition count
  once.

## Rule coverage

| Rule | Census coverage |
|---:|---|
| 1 | Layout constants, address strides, ad hoc tag masks and front-end numeric bounds are inputs to a shared width table. The r107 watch hash also derives a native-address shift from a literal 64 (`scripts/nelisp-standalone-build.el:17695`). |
| 2 | Object layouts, collector walkers and packed image fields show where an offset currently serves multiple field kinds. |
| 3 | Casts, GC and relocation mark direct tag arithmetic. The producer at `scripts/nelisp-standalone-build.el:7965` also adds the current tag directly, so the reverse helper needs callers too. |
| 4 | Four representative compatibility boundaries cover two symbol paths and two status paths. `scripts/nelisp-standalone-build.el:7965` publishes absolute `+6` symbol references and `:16584` decodes one. `scripts/nelisp-standalone-build.el:14094` uses raw 0 on a stashed evaluator exit and `lisp/nelisp-cc-evalport-env-leaves-simple.el:47` uses raw 2 for lookup misses. These paths precede per-profile admission bounds. The [activation audit](valrep-activation-audit.md) inventories current sentinels. |
| 5 | Cast and `.eln` code generation includes inline tag arithmetic and machine-specific operand widths. The compiler range facts and folding paths are marked below. |
| 6 | Five identity anchors track the current layout version, `.eln` ABI hash and cache directory, native artifact cache, native template cache, and packed image admission. See `lisp/nelisp-native-value-abi.el:4`, `packages/emacs-lib-core/src/emacs-parity-core-vars.el:79`, `lisp/nelisp-native-cache.el:142`, `lisp/nelisp-native-template.el:116` and `scripts/nelisp-standalone-build.el:63359`. The current version is 1 and has no profile component. |
| 7 | The host reader, macroexpander and compiler front-end sites are marked below. |

The Rule 4 and Rule 6 entries select boundary owners and may overlap the
category counts. The width census records the current encoding through
these boundaries. Profile-specific admission remains activation work.

## Rule 7. Host front end for an MCU target

The full NeLisp runtime uses a 64-bit word and a 62-bit fixnum range. A
host cross-compiler needs the target runtime's parameters during reading,
macro execution and constant classification before it emits word operations.
The counts below mark the additional front-end audit set. A definition
can also appear in the runtime table.

| Area | Marked source sites | Representative locations and dependency |
|---|---:|---|
| Reader | 21 | `scripts/nelisp-standalone-build.el:24712` and `:24746` split the decimal and radix fixnum limits into limbs. `lisp/nelisp-cc-reader-parser.el:455` sets a 60-bit radix fast-path cutoff. `lisp/nelisp-cc-reader-parser.el:128` stores a result in the mixed-width reader pool. `lisp/nelisp-stdlib-reader.el:751` validates byte-code literals against the full-runtime fixnum interval. |
| Macroexpander and staging | 4 | The marked sites are the standalone loader and evaluator adapters. `scripts/nelisp-standalone-build.el:42413` binds declaration state in legacy slots, `:42462` walks the eager expansion roots in fixed 32-byte slots, and `:72156` allocates fixed-size views for lazy expansion. |
| Compiler front end | 15 | `lisp/nelisp-aot-compiler.el:1927` constructs an explicit fixnum-range check, `:12155` classifies a source literal using the full-runtime endpoints, and `lisp/nelisp-cc-fxir-facts.el:20` fixes the word width for range facts. `lisp/nelisp-comp-limple.el:55` uses the host `fixnump` for a constant without a relocation. `src/nelisp-cc.el:2050` declares a pointer-producing SSA operation as u64. |

The reader scan covers the source and fallback readers, compiled lexer and
parser, and standalone numeric readers. It marks fixed slot loads/stores,
the signed fixnum bounds, split-limb values for those bounds and radix
cutoffs. The host source reader's `string-to-number` fallback is a target
classification boundary even though it has no literal width.
`src/nelisp-read.el:187`, `src/nelisp-reader.el:484`.

The two Lisp expansion walkers contain zero explicit word-width or fixnum
constants. They still execute macro bodies using the host's numeric
semantics. A macro can compute a literal or branch on the host's fixnum
range, so the expander call and the literal handoff both need target-aware
contracts. `lisp/nelisp-load-macroexpand.el:31`, `src/nelisp-macro.el:88`.

The compiler scan covers the source SSA and bytecode front ends, AOT
parsing and fixnum range construction, FXIR range facts, compiled-bytecode
input admission and LIMPLE constant classification. It marks literal
fixnum bounds, width declarations and host fixnum queries. This includes
an arity sentinel that currently borrows the host's maximum fixnum and a
bytecode constant admission check that queries host fixnum bounds.
`src/nelisp-bytecode.el:1415`, `lisp/nelisp-bytecode-native-compiler-raw.el:72`.
