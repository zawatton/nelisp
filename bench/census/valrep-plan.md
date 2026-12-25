# Doc 252 — staged value representation unification

This plan uses the r70 [step-0 census](valrep-step0.md). Start implementation after coordinator review and obtain the owner decisions below before the corresponding work starts.

Start by measuring the string-address extraction at `nl_bi_strptr` → `nl_word_data` on `sk`. It accounts for 35,309,550 self Ir (3.985%) in the six-file load. The whole `nl_word_data` family accounts for 70,032,820 Ir (7.903%). A canonical string fast path can remove the mixed-layout decision on that edge. The data load itself still has a cost. Coordinate the string-owned path before changing it.

Use `pe` next for the caller edges into `nl_val_clone_into`. The entire helper accounts for 4,351,444 self Ir (1.836%). The measured aligned-view body accounts for at most 2,095,691 Ir (0.884%) and includes work that the r58 candidate preserves. For tree special-binding save records, the largest `nl_n4_bind_declared_mode` → `nl_sexp_clone_into` share is 0.109% on `pe`. The largest `nl_sb_bind` → `nl_sexp_clone_into` share is 0.021% on `sk`. Place those after the larger proven conversion edges. The `sl` row reaches the VM lean-binding path, where the clone helper spends 360,000 self Ir (0.934%) on 20,000 tagged-word stores and takes the aligned-view branch zero times.

Inspect the `mapc` primitive callback and `sl` lean-binding blocks for inline conversion costs. Their 42.481% and 6.955% staging-owner shares include dispatch, stores and roots. Use a narrower profile before assigning a saving to either. Apply the same rule to mixed tree, VM and native call paths below.

## Measured conversion order

Rank uses the largest share of net Ir in any of the seven workloads. The target column chooses the existing row with the largest positive share. A package-only hit uses that exact paired require workload as a proposed row. Before claiming an improvement there, add and measure the row on the current base. The percentages are measured exclusive cost ceilings. Preserve semantics, residual stores and native roots when estimating a patch. Measure the actual reduction with a before/after pair.

| Site or staging owner | Peak workload | Peak self Ir | Peak share | Target row |
|---|---|---:|---:|---|
| `wf_cb_prim_call` (mixed) | mapc | 69,000,000 | 42.481% | `mapc` |
| `nl_word_data` | sk | 70,032,820 | 7.903% | `sk` |
| `wf_bytecode_w_lean_bind` (mixed) | sl | 2,680,000 | 6.955% | `sl` |
| `wf_bytecode_w_fast_run` (mixed) | evil | 187,018,748 | 6.193% | `sk` |
| `m5_fx_call_subr_any` (mixed) | sk | 35,882,430 | 4.049% | `sk` |
| `nl_n4_push_words` (mixed) | evil | 89,244,440 | 2.955% | `sk` |
| `nl_subr_argv_call` (mixed) | evil | 85,478,018 | 2.831% | `sk` |
| `m5_fx_callout_prepared` (mixed) | la | 2,423,402 | 1.909% | `la` |
| `nl_eval_inner_w` (mixed) | pe | 4,465,475 | 1.884% | `pe` |
| `nl_val_clone_into` | pe | 4,351,444 | 1.836% | `pe` |
| `m5_fx_subr_argv` (mixed) | sk | 14,610,749 | 1.649% | `sk` |
| `nl_eval_inner_cons_w` (mixed) | pe | 3,355,761 | 1.416% | `pe` |
| `wf_bytecode_w_lean_store` (mixed) | sl | 520,000 | 1.350% | `sl` |
| `nc_dsubr_call` (mixed) | la | 1,577,215 | 1.243% | `la` |
| `nl_n4_finish_w` (mixed) | evil | 30,787,782 | 1.020% | `la` |
| `nelisp_eval_call_w` (mixed) | pe | 1,878,678 | 0.793% | `pe` |
| `nl_vector_slot_ptr` | pe | 1,741,487 | 0.735% | `pe` |
| `nc_call` (mixed) | la | 893,003 | 0.704% | `la` |
| `nl_sexp_clone_into` | pe | 1,541,078 | 0.650% | `pe` |
| `wf_arg_word` | pe | 1,484,154 | 0.626% | `pe` |
| `nc_call1` (mixed) | sk | 5,330,142 | 0.602% | `sk` |
| `nl_cons_car_ptr` | pe | 1,302,294 | 0.549% | `pe` |
| `nelisp_cons_construct_w` (mixed) | sk | 4,587,599 | 0.518% | `sk` |
| `nl_val_tag` | evil | 15,123,296 | 0.501% | `sk` |
| `m5_fx_word_ptr` | evil | 14,847,926 | 0.492% | `sk` |
| `nc_builtin_call` (mixed) | la | 611,180 | 0.482% | `la` |
| `nc_subr_call` (mixed) | la | 595,272 | 0.469% | `la` |
| `nl_record_slot_ptr` | pe | 1,028,497 | 0.434% | `pe` |
| `m5_fx_call_list` (mixed) | pe | 984,500 | 0.415% | `pe` |
| `m5_fx_native_callout_row` (mixed) | la | 520,450 | 0.410% | `la` |
| `wf_bytecode_call` (mixed) | evil | 11,895,192 | 0.394% | `pe` |
| `nl_sb_restore_top` (mixed) | pe | 884,160 | 0.373% | `pe` |
| `nl_val_clone_legacy` | pe | 820,921 | 0.346% | `pe` |
| `nc_funcall` (mixed) | la | 414,483 | 0.327% | `la` |
| `nl_cons_cdr_ptr` | pe | 664,919 | 0.281% | `pe` |
| `nl_cons_cdr_word` | org | 5,748,939 | 0.261% | `pe` |
| `nl_record_set_slot` (mixed) | pe | 606,228 | 0.256% | `pe` |
| `nc_call2` (mixed) | la | 320,576 | 0.253% | `la` |
| `nl_n4_bind_declared_mode` (mixed) | pe | 522,142 | 0.220% | `pe` |
| `nl_sb_migrated_default_vector` (mixed) | org | 4,527,961 | 0.206% | `sk` |
| `nl_vci_scalar` | pe | 454,990 | 0.192% | `pe` |
| `m5_fx_apply_copy_words` (mixed) | la | 230,549 | 0.182% | `la` |
| `nl_consbox_set_cdr` (mixed) | sk | 1,602,416 | 0.181% | `sk` |
| `nl_bind_frame_param` (mixed) | org | 3,757,668 | 0.171% | `pe` |
| `wf_word_view` | pe | 377,536 | 0.159% | `pe` |
| `m5_fx_native_callout_prepared` (mixed) | evil | 4,426,005 | 0.147% | `sk` |
| `nl_sym_view_into` | pe | 342,709 | 0.145% | `pe` |
| `nl_vector_set_slot` (mixed) | org | 2,499,861 | 0.114% | `pe` |
| `nl_consbox_set_car` (mixed) | pe | 267,414 | 0.113% | `pe` |
| `nl_n4_bind_declared_deep` (mixed) | pe | 245,708 | 0.104% | `pe` |
| `nl_apply_builtin_frame_sid_w` (mixed) | la | 102,090 | 0.080% | `la` |
| `nl_cons_car_word` | org | 1,711,303 | 0.078% | `la` |
| `nl_word_payload` | la | 86,508 | 0.068% | `la` |
| `nelisp_cons_construct` (mixed) | pe | 155,775 | 0.066% | `pe` |
| `m5_fx_call_words_entry` (mixed) | pe | 146,881 | 0.062% | `pe` |
| `nl_apply_function_w` (mixed) | pe | 144,628 | 0.061% | `pe` |
| `nl_apply_builtin_frame_w` (mixed) | pe | 129,800 | 0.055% | `pe` |
| `nl_n4_op_view` | pe | 123,633 | 0.052% | `pe` |
| `nl_sb_bind_plain` (mixed) | sk | 415,599 | 0.047% | `sk` |
| `nc_desc_call` (mixed) | evil | 1,284,625 | 0.043% | `sk` |
| `nl_val_load` | pe | 96,176 | 0.041% | `pe` |
| `nc_call0` (mixed) | la | 48,048 | 0.038% | `la` |
| `nl_sb_restore_list` (mixed) | sk | 292,201 | 0.033% | `sk` |
| `wf_write_int_w` | la | 40,920 | 0.032% | `la` |
| `m5_fx_callout` (mixed) | evil | 824,785 | 0.027% | `sk` |
| `nl_directcall_apply_words` (mixed) | org | 557,872 | 0.025% | `require-org` |
| `nl_ent_ptr` | pe | 55,599 | 0.023% | `pe` |
| `nl_sb_bind` (mixed) | sk | 197,928 | 0.022% | `sk` |
| `m5_fx_take` (mixed) | evil | 565,074 | 0.019% | `la` |
| `nl_eic_funcall_words` (mixed) | sk | 153,360 | 0.017% | `sk` |
| `nc_call3` (mixed) | evil | 508,934 | 0.017% | `sk` |
| `nl_sb_restore_one` (mixed) | sk | 147,199 | 0.017% | `sk` |
| `nl_eval_arg_list_w` (mixed) | org | 318,697 | 0.014% | `pe` |
| `nl_n4_list_word` | org | 318,293 | 0.014% | `pe` |
| `nl_sb_set` (mixed) | sk | 127,396 | 0.014% | `sk` |
| `nl_vector_slot_word` | org | 308,109 | 0.014% | `pe` |
| `nc_list_call` (mixed) | sk | 122,100 | 0.014% | `sk` |
| `nc_list_words` (mixed) | evil | 401,938 | 0.013% | `sk` |
| `nl_n4_push` (mixed) | org | 241,215 | 0.011% | `require-org` |
| `nl_record_slot_word` | org | 217,649 | 0.010% | `pe` |
| `nl_n4_args_view` | pe | 22,099 | 0.009% | `pe` |
| `nl_word_canon` | org | 198,754 | 0.009% | `pe` |
| `nl_directcall_list_words` (mixed) | org | 195,306 | 0.009% | `la` |
| `nl_word_canon_view` | pe | 18,000 | 0.008% | `pe` |
| `nl_vci_box` | pe | 14,000 | 0.006% | `pe` |
| `nl_abi_lookup_to_rc` | sk | 47,883 | 0.005% | `sk` |
| `nl_eic_apply_words` (mixed) | evil | 162,689 | 0.005% | `la` |
| `wf_word_store_out` | org | 114,280 | 0.005% | `sk` |
| `nelisp_eval_call_with_err_w` (mixed) | pe | 10,916 | 0.005% | `pe` |
| `wf_arg_ptr` | org | 93,904 | 0.004% | `sk` |
| `bf_sig_copy32` | sk | 36,000 | 0.004% | `sk` |
| `nl_ent_set` (mixed) | sk | 32,670 | 0.004% | `sk` |
| `m5_fx_call_words` (mixed) | org | 71,264 | 0.003% | `require-org` |
| `nelisp_eval_call` (mixed) | org | 59,254 | 0.003% | `sk` |
| `nl_n4_push_words_cold` (mixed) | org | 54,107 | 0.002% | `require-org` |
| `wf_bytecode_boxed_op` (mixed) | la | 2,445 | 0.002% | `la` |
| `nl_eval_inner` (mixed) | org | 34,020 | 0.002% | `sk` |
| `wf_bytecode_w_boxed` (mixed) | la | 1,760 | 0.001% | `la` |
| `nl_eic_eval_args_w` (mixed) | evil | 36,898 | 0.001% | `require-evil` |
| `nl_n4_nil_view` | sk | 10,080 | 0.001% | `sk` |
| `nl_abi_word_to_rc` | org | 23,860 | 0.001% | `sk` |
| `wf_bytecode_build_args` (mixed) | la | 1,260 | 0.001% | `la` |
| `nl_apply_function` (mixed) | evil | 12,070 | 0.000% | `pe` |
| `nl_bi_make_cpath` | org | 7,038 | 0.000% | `sk` |
| `nl_ent_w` | org | 6,030 | 0.000% | `require-org` |
| `nl_os_close_handle` | sk | 924 | 0.000% | `sk` |
| `nl_os_open_read` | sk | 924 | 0.000% | `sk` |
| `nl_word_clone` | org | 1,725 | 0.000% | `require-org` |
| `nl_float_object` | org | 1,518 | 0.000% | `require-org` |
| `m5_fx_intrinsic_slow` (mixed) | evil | 924 | 0.000% | `require-evil` |
| `nl_sci_store_imm` | evil | 752 | 0.000% | `require-evil` |
| `nl_sexp_write_float` | org | 480 | 0.000% | `require-org` |
| `wf_write_int` | evil | 120 | 0.000% | `require-evil` |

The aligned-view branch in `nl_val_clone_into` peaks among gate rows at 2,095,691 self Ir (0.884%) on `pe`. The saved r58 commit `fc1c00e48` only changes a subset of this branch. Treat the branch's cost as a ceiling for that candidate and require an r70+ before/after pair. The saved `0cf9385b1` row adds a probe for the historical candidate. Both commits stay local until the coordinator selects a first stage.

Within a staging owner, use the caller-level rows in the census to select the first removable argument, result, or binding path. Coordinate binding ownership before changing `nl_sf_*` or specbind. Replay full workloads at every boundary and remove an entire round trip before widening the migration. Unhit or unlinked paths need dedicated rows before implementation, including GNU/NeLisp `.eln` admission and callbacks, dynamic FFI import/return, cold relocation, GUI and terminal image reload, and weak or moving GC. Static syscall path counts cover separate pathname and byte marshalling.

## Cutover sequence

Estimates are changed source lines, including deletions and focused checks but excluding regenerated rows and manifests. Refresh the file list from the r70+ merge base before starting each stage. Keep the existing canonical WORD encoding through independently gated preparation commits. Enable the Doc 252 tag map in one activation commit after every producer, consumer, image reader and collector path is ready. That keeps each published binary on one tag map. Image and generated-code layout IDs change with activation.

| Stage | Files and scope | Estimated lines | Verification in addition to the merge gate |
|---|---|---:|---|
| 1. Native-row word ABI | `lisp/nelisp-cc-fxir-native.el`, `lisp/nelisp-aot-compiler.el`, `lisp/nelisp-native-call-v2.el`, `lisp/nelisp-runtime-reload-abi.el`, `scripts/nelisp-fxir-native-install*.el`, and generated `lisp/nelisp-fxir-native*-data.el` | 450–1,000 | Exercise direct, late-bound, optional/rest and foreign entry paths. Verify stack maps and pinned providers after a fresh bake and runtime reinit. Reject stale native units before dispatch. |
| 2. Bytecode VM stack | `scripts/nelisp-standalone-build.el` bytecode interpreter and slow-opcode bridges, `lisp/nelisp-bytecode-native-compiler*.el`, `lisp/nelisp-bytecode-native-rooted-stack*.el` and dependent rooted CFG emitters | 300–700 | Compare GNU-produced bytecode results on fast and fallback opcodes, call/return, overflow and non-local exits. Check roots at safepoints and stale compiled-code rejection. Preserve GNU bytecode file input. |
| 3. Tree evaluator | `scripts/nelisp-standalone-build.el` tree evaluator and `nl_n4_*`/`nl_sb_*` paths, `lisp/nelisp-cc-evalport-*.el`, and affected `lisp/nelisp-cc-sf-*.el` | 400–950 | Route arguments, results and saved bindings through rooted words. Verify lexical evaluation, dynamic binding, alias and buffer-local selection, forwarded values, watcher order, throws and GC during callbacks. Coordinate changes to evaluator-owned functions with tree-eval3. |
| 4. `nelisp_eval_call` slots | `scripts/nelisp-standalone-build.el` evaluator entry and callers, `lisp/nelisp-cc-eval-inner.el`, `lisp/nelisp-cc-apply-lambda-inner.el`, `lisp/nelisp-native-call-v2.el` and the transitive caller inventory | 350–800 | Migrate status and result separately. Verify successful nil and fixnum zero, decline, unbound and stashed exits, plus backtrace and error text. Check that no published result carries a view address. |
| 5. Heap boxes and legacy tags | `lisp/nelisp-cc-val-load.el`, `lisp/nelisp-cc-sexp-clone-into.el`, `lisp/nelisp-sexp-layout.el`, `lisp/nelisp-heap-accessors.el`, typed helpers and the allocator/store generators in `scripts/nelisp-standalone-build.el` | 600–1,400 | Check symbol and cons identity, integer and character equality, bignum promotion and read/print round trips. Verify rooted stores and retained snapshots. Delete view allocators and view-only tags after their last reader, including image and native boundaries, has migrated. |
| 6. Dump and cold image | `scripts/nelisp-standalone-build.el` flatten, bias, relocate and restore paths, `lisp/nelisp-heap-image.el`, `tools/dev/nemacs-runtime-dump.py`, `scripts/nemacs-runtime-dump-reinit.el`, `tools/dev/nemacs-user-snapshot.py`, `scripts/gui-daily-build.py`, `bin/nemacs-xcb`, `bin/nemacs-win32.cmd`, `bin/nemacs-nw` and bake/cache manifests | 450–1,000 | Verify fresh bakes, address-independent and forced relocation, malformed input plus old-version rejection, sharing and object identity after restore. Boot batch, GUI and terminal images and check native provider coverage. |
| 7. `.eln` | `lisp/nelisp-eln-abi.el`, `lisp/nelisp-eln-objects.el`, `lisp/nelisp-eln-emitter*.el`, `lisp/nelisp-eln-registration*.el`, `lisp/nelisp-eln-system-loader.el`, `lisp/nelisp-eln-raw-call.el` and `lisp/nelisp-cc-eln-callback*.el` | 300–800 | Verify the approved producer-profile and layout checks, literals, identity, roots, handler chains and unsupported imports. Exercise callback unwind, active-unit retirement, and stale-artifact fallback. |
| 8. FFI marshalling | External-table generation in `scripts/nelisp-standalone-build.el`, `packages/nl-ffi/src/`, `packages/nl-libffi/src/`, native call and callback entry points | 250–650 | Consume words directly at the Lisp boundary and marshal each signature to the C machine ABI. Test signed widths, pointer ownership across GC and callbacks, float bit patterns, loader refusal and unload. Exercise SysV x86-64 and Win64 independently. |
| 9. GC mark and activation | `scripts/nelisp-standalone-build.el` mark, weak and relocation walkers, root-map and allocator helpers, and layout producers from stages 1–8 | 450–1,050 | Verify precise and conservative roots, weak references and ephemerons, forced compaction, symbol offset restoration, generation barriers and integer-address-root retirement. Activate the shared tag map and image/ABI IDs, rebuild all outputs, and run a static and runtime inventory for surviving legacy tags, view allocations and conversion APIs. |

Each numbered stage is a review unit and can contain separately gated commits. The merge gate applies to every commit and the activation build. Require full par with no LOST rows, all Ir rows (including `sk`) ≤ +0.3%, size and unsafe ratchets at or below the base, pinned native rows present, zero Rust, and a receipt against the actual parent tree. Pair targeted Ir checks with source, bytecode, native and rebaked-image parity. If readiness work alone cannot meet the merge gate, keep it local until the coordinated change can be tested as a unit.

Completion requires zero Lisp value round trips through legacy views, zero live legacy boxes or tags, and one 64-bit Lisp value at all runtime ownership boundaries. A C integer, pointer, or float still crosses a typed marshalling boundary when a foreign signature requires it. No such conversion creates a second internal Lisp value layout. Use the Doc 252 low-three-bit classes 000 symbol, 010/110 fixnum, 011 cons, 100 string, 101 vectorlike, and 111 float. Reserve 001 for non-value status and keep status outside published roots. Nil and t are pinned symbol offsets 0 and 48. Keep GNU's signed 62-bit fixnum range and promote overflow to bignum. Apply the same classification to literals, roots, and serialized words. Audit zero initialization and existing 0/2 failure and decline sentinels before activation.

### Value layout version

`nelisp-value-layout-version` in `lisp/nelisp-native-value-abi.el` is the
single version for value tags and object layouts. Version 1 identifies
the current WORD encoding and object layouts. The native-comp lane
(parity-r4) includes this constant in NeLisp's `.eln` ABI hash. Each
incompatible hash selects a separate cache directory. The loader must
reject incompatible artifacts even when loaded by explicit path.

| Stage | Version bump |
|---|---|
| 1–4 | Bump when a stage changes actual value tags or object layouts. Rooted-word routing and entry-point ABI work using the same layouts leave the version as is. |
| 5. Heap boxes and legacy tags | Bump when a new object layout or tag becomes effective. If the change is prepared here and activated at stage 9, bump at stage 9. |
| 6. Dump and cold image | Bump if the stage changes an object layout or tag. Changes limited to serialization use the image format version. |
| 7. `.eln` | Bump at the stage-7 cutover, including when the runtime tags and object layouts are still unchanged. Regenerate the ABI hash and verify that an old artifact is rejected. |
| 8. FFI marshalling | Bump if the stage changes an object layout or tag. Signature-only changes use the external ABI version. |
| 9. GC mark and activation | Bump in the activation commit alongside the tag map, image ID and native value ABI ID. Rebuild the affected native artifacts and images. |

## Owner decisions required before implementation

| Stage / contract | What breaks | Proposed migration |
|---|---|---|
| 1, 2, 4 and 9. Native-row, AOT, rooted call and reload ABI | Existing generated instructions contain old tags, root descriptors, view-slot offsets, result sentinels and linkage signatures. Native rows, prelinked units, reload clients and compiled bytecode-native artifacts can silently decode the wrong words. | Approve a value ABI/version and its export list. Regenerate all rows, manifests, stack maps, startup bindings and caches together. Refuse old ABI IDs before publication and replay from source or GNU bytecode where supported. Version or retire any published `nelisp_eval_call` slot entry with identified clients. |
| 5, 6 and 9. Dump/cold image and saved heap | Existing raw images contain the old tags, view/box records, legacy relocation types, root offsets and tag-specific object sizes. | Approve the new format version (Doc 252 proposes v6) and the existing-image policy. Validate format and ABI IDs first. Re-bake old raw images or migrate them through a separately validated semantic export. Preserve logical image schema compatibility only where semantic field reconstruction is sufficient. |
| 6–9. GUI, terminal, application and user dumps | Pinned provider records, GUI/terminal start images, application/runtime snapshots, reload state and pre-baked symbol cells carry executable layout assumptions. | Approve the deployment order and old-snapshot handling with image owners. Rebuild the executable and every matching image as a release set. Test native rows after reinit, ordinary and forced-relocation boot, GUI/terminal initialization and fallback on an incompatible stale dump. |
| 7. GNU/NeLisp `.eln` format and import ABI | GNU code assumes specific symbol-base layout, object offsets, calling conventions, handlers and import tables. NeLisp-emitted artifacts and temporary GNU views have existing profile IDs and lease contracts. | Approve the supported GNU producer/profile matrix and the NeLisp format version. Recompile NeLisp-owned artifacts. Admit GNU code only with validated direct layout and imports, otherwise use the supported fallback. Keep metadata and foreign-owner semantics explicit. |
| 8 and 9. FFI/extern-call and callback ABI | External modules passing old 32-byte slots, Lisp-word bits or root tickets break. Raw pointer borrows may point into movable storage. | Approve the public signature inventory, versions and module compatibility policy. Preserve typed C machine signatures. Version and rebuild clients of changed Lisp entry points. Validate handles, pin foreign borrows and retire legacy callback entry points once their clients move. |

For every boundary that changes value decoding, run the same checks in source evaluation, GNU bytecode, native code and a rebaked image. Compare `eq` and `eql` for identical and distinct fixnums, including zero and negatives, and for independently read ASCII and non-ASCII characters. At ±2^61 check both last in-range values and first bignums, signed results, arithmetic overflow and conversion back into range. Run `read` of `prin1-to-string` for both endpoints, adjacent bignums, characters, nil, t and symbols. Include deliberate stale layout IDs and a malformed tag to verify early rejection. Compare with GNU 31.1.

For the memory review, census live objects by type, bytes and count, including separately allocated boxes and full headers, occupied inline slots and root arrays. Record allocation volume separately using bytes allocated during each workload. Exclude transient garbage and string-property sidecars from the live estimate. Keep symbol offsets stable across GC or rewrite every offset root during compaction. Agree with the collector owner on that choice and use one tag predicate in the mark and relocation walkers. Check the same immediate predicate at remembered-set boundaries, including old-to-young pointer stores, and verify weak tracing and ephemerons.

## Owner decisions (2026-12-07)

All five decisions above are approved as proposed.

1. Native-row, AOT, rooted call and reload ABI: introduce a new value ABI version and export list. Regenerate all rows, manifests, stack maps and caches together. Refuse old ABI IDs. Version or retire published `nelisp_eval_call` slot entries.
2. Dump and cold image: format v6. Validate format and ABI IDs first. Re-bake existing images (they are build artifacts); use a semantic export only where a re-bake is impossible.
3. GUI, terminal, application and user dumps: the executable and all images ship as one release set, with fallback on a stale dump. The GUI and terminal image order is coordinated with the GUI session owner.
4. `.eln`: the GNU producer/profile matrix and a NeLisp `.eln` version are approved. NeLisp-owned artifacts are recompiled. GNU code is admitted only with a validated layout, otherwise it falls back.
5. FFI, extern-call and callback: C machine signatures stay. Changed Lisp entry points are versioned and their clients rebuilt. Publish the signature inventory and the compatibility policy.

Sequencing: phase B starts only after tree-eval3, call-edge2 and native-codegen1 land or are explicitly coordinated (stage 3 with tree-eval3; stages 1, 2 and 4 with call-edge2 and native-codegen1). Preparation commits keep the current encoding. One activation commit flips the tag map, image ID and ABI ID together. Every commit goes through integrate-receipt.sh with the full gate. Phase A continues meanwhile.
