# gc-pause1 follow-up 4 — reads of dumped interpreted definitions

Measured before changing the runtime or image recipe at `b6104d960`, on
`cloud/gc-pause1` based on `af90c0045` (`origin/lane/speed-base-r104`,
the newest remote speed base at start). The reader SHA-256 was
`53bb457637c2c5ab99e46389e8d9e50b9a637e23a3d71e72aa064c2e1424a7f9`
and the dump SHA-256 was
`3af278e63eba98e5af378552e6d4987e104019cd9fbcd8aa2ad8f49cc4197a84`.
The image already includes the charset cache change. The public fixture
loaded 646 features. Each workload used a fresh process and temporary HOME.
GNU comparisons used native-comp GNU Emacs 31.1.

## Source reads after reinit

The observer resolved image relocations to enumerate 9,042 Lisp closure
wrappers, 8,240 directly named by a symbol function cell or a macro cell.
This includes 9,034 distinct underlying closure-form identities. It watched
26,736 address-aligned locations in the mapped image without replacing a
Lisp object. A local Valgrind 3.24 Lackey instrumented ordinary guest loads
and guarded loads and logged the accessed word, program counter and stack.
The three watched locations per wrapper were native slot 0, the cdr of the
formals cons that points to the body, and the first body cons's car. The
first-form count is a lower bound on source-text traversal. A compiler
can read later source without touching the first form again. Wrapper counts
include shared addresses and aliases only once per wrapper per column.
The probe does not cover loads performed inside Valgrind dirty helpers, CAS
or LL/SC. There was no change to shipped code or to the measured artifacts.

| Post-reinit phase | Native slot 0 | Body pointer | First body form | Any of the three | Named among any |
|---|---:|---:|---:|---:|---:|
| Public-package requires | 1,121 | 1,235 | 398 | 1,237 | 1,167 |
| Explicit steady GC, collector only | 9,031 | 9,036 | 9,036 | — | — |
| `sk` self-gate source load | 161 | 163 | 8 | 166 | 159 |
| `skk` public DDSKK source require | 282 | 300 | 71 | 302 | 293 |
| `fxw` first 64 calls per target | 90 | 97 | 15 | 97 | 94 |
| `fxi` first 64 calls per target | 189 | 190 | 13 | 190 | 187 |

`skk` used DDSKK revision `e8bf68b27021c29781dbfa6a8ef7b770565bdb5b`.
The union of the requires, `sk` and `skk` touched 1,256 wrappers, including
1,185 named wrappers. The three explicit collections reported the same
counts. A collection also called one Lisp definition in the watched set.
Its reads are excluded from the collector-only count.

| Disjoint workloads, overlapping read paths | Requires | sk | skk | fxw | fxi |
|---|---:|---:|---:|---:|---:|
| Slot 0 at a prepared FX, lookup or shape site | 849 | 141 | 228 | 75 | 166 |
| Body pointer at an FX lookup or shape site | 1,056 | 145 | 233 | 78 | 172 |
| First body form directly at tree-evaluator entry | 368 | 8 | 56 | 15 | 12 |
| Slot 0 through generic closure unwrap | 633 | 39 | 133 | 32 | 73 |
| Slot 0 under a runtime FX first-call compiler frame | 1 | 1 | 1 | 1 | 1 |
| Body pointer at a direct array, doc or shape inspection site | 13 | 0 | 5 | 0 | 0 |

A first-call compiler stack also reads closures of helpers it calls. This
stack row counts observations in that context and cannot attribute the load
to the compiler's input definition. The directly attributed `fxw` result
is different. `cl-delete`, `help-function-arglist` and `rx--generate-alt`
all had a positive FX record and a nil pending entry before and after the
row. Each of the three had its wrapper and body pointer read. None had its
first source form read in this row. Lookup is by body identity. On a miss,
`m5_fx_first_call_in` passes the existing body, environment and formals to
`nelisp--fx-first-call`, which can inspect the syntax or queue it for
compilation. An eager reconstruction at generic unwrap or FX key lookup
would put extra work on the measured prepared path too.

An isolated positive control retired `cl-delete`'s record and requeued its
name. The same 64 calls then read the target's slot 0, body pointer and
first source form, and recreated a positive record. The first-form loads
came from bytecode and native direct-call sites. The pending entry was
consumed.

Owner sites are `nl_cl_unwrap` and `nl_cl_wrap`
(`lisp/nelisp-cc-sf-lambda.el:17,25`), `nl_ali_bind_done`
(`lisp/nelisp-cc-apply-lambda-inner.el:592`),
`m5_fx_watch_shape`, `m5_fx_prepared_rec`, `m5_fx_prepare_rec`,
`m5_fx_closure_rec` and `m5_fx_first_call_in`
(`scripts/nelisp-standalone-build.el:34532,34552,34561,34875,35033`),
and the admission and pending policy at
`scripts/nelisp-stdlib-prelude.el:34134`. The collector's wrapper load is
`nl_gc_mark_vectorlike_img` (`scripts/nelisp-standalone-build.el:9798`).

## Public observation and compiler witnesses

The following operations ran in individually labeled windows after loading
the introspection, advice, generic and byte-compilation libraries.
Each cell reports distinct **target** wrappers read, excluding helpers.

| Operation | Native slot 0 | Body pointer | First body form |
|---|---:|---:|---:|
| `symbol-function` on `cl-delete` | 0 | 0 | 0 |
| `indirect-function` on `cl-delete` | 0 | 0 | 0 |
| `func-arity`, `help-function-arglist`, `documentation` on `cl-delete`, each | 1 | 1 | 1 |
| `interpreted-function-p` on `cl-delete` | 1 | 0 | 0 |
| `prin1-to-string` on `cl-delete` | 1 | 1 | 1 |
| `aref` of the body slot on `cl-delete` | 1 | 1 | 1 |
| `equal` of `cl-delete` and `cl-delete-if` function values | 2 | 2 | 2 |
| Advice add, call and remove on `cl-delete` | 1 | 1 | 1 |
| `cl-find-method` for `register-val-jump-to` | 0 | 0 | 0 |
| Executing `cl-find-method` itself in that window | 1 | 1 | 1 |
| `byte-compile` of the `cl-delete` function value | 1 | 1 | 1 |

`bf_symbol_function_w` returns the existing function word
(`scripts/nelisp-standalone-build.el:41136`). A caller can keep it and read
or modify its body later. In `bf_aref_closure_w` the shared slot prologue
checks for the docstring and interactive form before returning even the
formals (`scripts/nelisp-standalone-build.el:33423,39158`). This accounts for
the body-head observations on arity and Help. See also
`scripts/nelisp-stdlib-prelude.el:10304,10399,29109`,
`vendor/emacs-lisp/help.el:2360`, the closure printer
(`scripts/nelisp-standalone-build.el:33473`), advice
(`vendor/emacs-lisp/emacs-lisp/nadvice.el:509`), and generic lookup
(`vendor/emacs-lisp/emacs-lisp/cl-generic.el:1159`). The generic witness
covers method lookup. A found method that is an interpreted closure
then follows the ordinary call path. `byte-compile--reify-function` reads
and reconstructs the body, environment, docstring and interactive form
(`vendor/emacs-lisp/emacs-lisp/bytecomp.el:2933,2955`).

Existing `test/par-call-edge-cons-mutation.el` and
`test/par-call-edge-vector-mutation.el` exercise in-place edits to
source structures with prepared code and a visible body. Printing and
reading independent copies at bake and at first use cannot preserve
shared cons and vector identities, uninterned symbols, live captures,
or mutations through another rooted reference. A lazy general-purpose
representation would need to preserve those edges and identities and
split the FX lookup key from the materialized source. The measured
read rate is evidence for exploring that design, with parity checks for
inspection, equality, arity and mutable code. It does not establish a
set of otherwise removable public definitions. Switching stock
definitions to GNU's bytecode representation has the same public
introspection issue and needs a separate review.

## Captured environments and the private candidate

Walking the same serialized wrappers and following conses and relevant
vector fields, stopping at interned symbol boundaries, found 648,344
conses reached from bodies, 310,921 from captured environments, and
16,048 from formals. Of the environment graph, 305,553 conses were outside
the body and formals graphs. These counts measure reachability from the
three fields. They neither assert exclusive ownership nor replace the
earlier nearest-owner census at steady GC.

The compiler macros generated for private buffer and marker constructors
had captured spines made entirely of symbol declarations, with no
captured lexical-value pairs. Their cold FX records were absent, with
each name pending until first use.

| Private closure | Environment conses | Body conses |
|---|---:|---:|
| `nelisp-text-buffer--make-raw--cmacro` | 2,374 | 258 |
| `nelisp-ec-buffer--make-raw--cmacro` | 2,377 | 245 |
| `nelisp-ec-marker--make-raw--cmacro` | 2,378 | 134 |

These have no GNU implementation. The constructors are defined in
`src/nelisp-text-buffer.el:57` and
`packages/emacs-lib-core/src/nelisp-emacs-compat.el:89,163`. The expansion
comes from `cl-define-compiler-macro`
(`vendor/emacs-lisp/emacs-lisp/cl-macs.el:3683,3705`). The generated
expanders pass syntax to `cl--defsubst-expand`; they do not evaluate it in
their lexical environment. None of the declarations occurs in the formals
or source tree of its expander. Two bounded candidates are compiling the
three private expanders at bake time or retaining the existing source and
replacing its unused declaration environment with an empty lexical one.
The checks compare expansion and constructor output for quoted and
dynamic arguments, before and after collection, and exercise a cold
source call and compilation of a new caller.

## Load history and menu cache

| Observation | NeLisp cold | GNU cold | NeLisp after requires | GNU after requires |
|---|---:|---:|---:|---:|
| `load-history` records | 535 | 122 | 654 | 306 |
| NeLisp project paths outside staged/vendor Lisp | 296 | 0 | 298 | 0 |
| Staged/vendor or GNU stock Lisp paths | 239 | 122 | 356 | 306 |
| `easy-menu-converted-items-table` entries | 312 | 124 | 989 | 949 |

Project paths explain 296 of the 413 additional cold records and 298 of
the 348 additional post-require records. With roots and `.el`, `.elc`
and `.gz` suffixes normalized, 114 distinct stock paths were common cold
and 290 after the requires. The cold extra list includes 113 distinct
stock paths present only in NeLisp. `load-history` has public query
callers, so project ownership alone is insufficient to remove a record.

All 124 cold GNU menu keys had a matching printed key shape on NeLisp,
using the same bounded printer settings. After the requires 918 shapes
matched. The cache stores the original item and its conversion without
the originating file (`vendor/emacs-lisp/emacs-lisp/easymenu.el:270,279,296`).
The probe found no top-level command symbols identifying an owner. The
extra entries cannot all be assigned to NeLisp-internal files from this
snapshot. Reusing converted items can also expose identity in keymaps.

## Proposed stable identity for lazy bodies

Keep the original body-head cons in the image as an anchor. Slot 0 continues
to refer to the original closure form, and the formals cell continues to
point to that anchor. Store the deferred graph in a side table keyed by
anchor identity. Use the existing image representation for the table,
bytes and Lisp reference fields. The weak body registries and prepared FX
lookup can continue to use the same cons as their key. Closure wrappers
that already share a body also share a single materialization.

Store external Lisp references as traced fields of the descriptor. They
include interned and uninterned symbols and any object the body shares
with a captured environment, another exposed value, or native constants.
Number the private conses and vectors in the encoded graph so repeated
references and cycles can be reconstructed. A weak-key descriptor table
keeps those external references reachable while the closure's anchor is
live. The first materializer roots its temporary objects, builds the
graph off to the side, then fills the existing anchor and removes the
descriptor. An allocation error leaves the descriptor available for
retry. Subsequent access returns the same conses, so destructive edits
remain visible through aliases. Restrict a first implementation to
single-threaded materialization under the evaluator's existing thread
coordination and check it in a forked child as well.

The encoder must prove that an elided cons or vector cannot already be
reached independently. Keep any such object as an external reference.
An anchor can stay deferred only while callers use it as a lookup key.
The tree evaluator, FX first-call compilation, and any prepared FX path
that reads syntax or installs watches for encoded nodes need a body before
that operation. Existing compiled records that retain interior body
addresses also need those objects preserved. Check those edges during
eligibility analysis. The prepared lookup in `m5_fx_prepare_rec` can use
the anchor before a branch that consumes source.

`symbol-function` and `indirect-function` can return the existing wrapper.
Force the body before exposing the underlying form through
`nelisp--closure-cons`, or through closure array access, printing, or
structural comparison. Advice, generics and byte compilation can use
those accessors. Source mutation tests should cover shared bodies and
shared literals after repeated access and collections. Parity checks
should cover the printed form, `equal`, arity, documentation, advice and
compiling a dumped function. Measure `fxw` with the existing prepared
records and with a forced miss.

Keying FX on each wrapper would require an additional identity rule for
wrappers that currently share one body and its compiled variants. Those
variants also distinguish capture shapes. The anchor preserves both
relationships. Start eligibility analysis with interpreted closures that
have no prepared record and whose unexposed source graph is disjoint
from other roots. Try prepared closures once the analysis accounts for
their code dependencies and proves the measured first-call path stays
fast. This proposal needs a separate review before any change to
GNU-visible closure representation.
