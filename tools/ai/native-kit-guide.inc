## nkit6 selection and ownership

Counts below are distinct word names in `tools/ai/native-inventory.tsv`, not proven semantic duplicates. Name families include private adapters; ABI review is required before reuse. Platform copies count once. The source census remains the authority for callers and exact-body peers.

| Rank | Remaining helper family | Implementing word candidates |
|---|---|---:|
| 1 | Hash / obarray probe and hashing | 102 |
| 2 | Buffer gap access / scanning / mutation | 67 |
| 3 | UTF-8 / internal decode and encode | 15 |
| 4 | Byte / character access and classification | 14 |
| 5 | Raw memory / C strings | 9 |
| 6 | String compare and search | 6 |

Counts use the nkit5 base census, distinct names, with disjoint first-match name patterns in the order UTF/internal codec, gap, hash/obarray, compare/search, byte/char access, memory. They count implementations/adapters, not callers or platform copies. The TSV caller/body-hash columns distinguish reuse and proven exact duplicates. Allocation (112), tagged/bignum values (94 remaining after nkit5), and character-table/syntax/category adapters (50) are other broad candidates, not interchangeable primitives.

The next bounded extractions are the untouched raw byte-hash kernel and C string length. They preserve existing native words, instruction order and call edges. Byte/character access (`m5_byte_at`, `nl_gb_*`), internal decoding (`nl_gb_dec`, `nl_u8_clen_at`) and regexp subject adapters are excluded. String comparison remains a separate candidate; string search is pending SKK. Allocation and bignum adapters need a separate contract review.

Exclusions are deliberately conservative: every census word named on an added/deleted line in the inspected diffs is reserved, including called helpers. Entire regexp, completion/intern and evaluator families remain with their lanes. Bases and heads are recorded below; uncommitted edits were included.

- pending: owned by compl1 (base `dde45ee19`, head `dde45ee19`): `bf_commandp_common_w`, `bf_commandp_resolve_w`, `bf_commandp_w`, `m5_fx_take`, `wf_arg_word`, `wf_cmpl_ascii_p`, `wf_obarray_cache_init`, `wf_obarray_cached_next`, `wf_obarray_next_symbol_slot`, `wf_obarray_symbol`, `wf_slow_named_w`.
- pending: owned by evalcost1 (base `dde45ee19`, head `dde45ee19`): `bf_commandp_resolve_w`, `nl_cl_unwrap`, `nl_eic_builtin_name`, `nl_k23_name`, `nl_prof_clock_floor`, `nl_prof_fn`, `nl_val_tag`.
- pending: owned by natmb1 (base `da4f009fd`, head `c93f4bdad`): `bf_nemacs_char_table_owned_vector_p`, `m5_rx_bnd`, `m5_rx_bref`, `m5_rx_byte`, `m5_rx_cat_fold`, `m5_rx_cls`, `m5_rx_cp`, `m5_rx_dec`, `m5_rx_high_width`, `m5_rx_leads`, `m5_rx_prev`, `m5_rx_sy`, `m5_rx_u64`, `m5_rx_w`, `nl_cons_car_word`, `nl_cons_cdr_word`, `nl_ct_get_box_w`, `nl_gb_dec`, `nl_gb_leads`, `nl_imm_int`, `nl_lct_owner_ref`, `nl_u8_clen_at`, `nl_val_tag`, `nl_vector_length`, `nl_vector_slot_word`, `nl_word_payload`.
- pending: owned by natrx1 (base `da4f009fd`, head `8dbf5bc91`): `bf_eq2`, `bf_nemacs_char_table_owned_vector_p`, `bf_nemacs_char_table_vector_p`, `m5_rx_bnd`, `m5_rx_bref`, `m5_rx_byte`, `m5_rx_cls`, `m5_rx_cp`, `m5_rx_dec`, `m5_rx_high_width`, `m5_rx_leads`, `m5_rx_sy`, `m5_rx_u64`, `m5_rx_w`, `nl_char_table_get_raw_w`, `nl_cons_car_ptr`, `nl_cons_car_word`, `nl_cons_cdr_word`, `nl_env_lookup_val_w`, `nl_gb_dec`, `nl_gb_leads`, `nl_lct_owner_ref`, `nl_lct_ref`, `nl_pl_entry`, `nl_pl_get_w`, `nl_pl_read`, `nl_val_tag`, `nl_vector_length`, `nl_vector_slot_word`, `nl_word_payload`.
- pending: owned by skk2 (base `dde45ee19`, head `f8bf8e913`): `m5_byte_at`, `m5_fx_word_cons_p`, `m5_string_search_bytes`, `m5_strmatch_at`, `nl_bi_strptr`, `nl_gb_fscan`, `nl_gb_hasb`, `nl_gb_leads`, `nl_val_tag`.

## How to use the kit in a new native fast path

1. Write ordinary Lisp first; improve compall/natcost when its output is poor.
2. Search this catalog and the TSV for a compatible helper; check callers and ABI.
3. Load modules through `scripts/native/nk-loader.el`; loading only registers providers.
4. Request `(nk-registry-forms FAMILY)` at the original insertion site.
5. Preserve definition order; never append all providers globally or duplicate a word.
6. Use raw spans for byte hashing; split a gap/narrowed buffer in its owner adapter.
7. Keep scratch layouts in named constants; reuse character/syntax/category lookup.
8. Keep a Lisp reference twin and differential cases for every handwritten word.
9. For a pure move, capture forms/arena, authenticate executable slots, compare matched Ir.
10. Respect pending ownership above before changing a shared helper.

## Extracted API contracts

All arguments/results below are raw integers/pointers, not Lisp WORDs. No allocation, GC or signaling occurs. Callers supply readable spans; no bounds checks are added. Existing names are retained for ABI stability.

| Word / signature | Contract | Lisp reference twin / differential test |
|---|---|---|
| `nl_ht_str_hash_bytes(p,i,n,step,h)` | FNV-style multiply/xor over `[i,n)` at positive stride; 31-bit result after each sampled byte (empty span retains h); O(ceil((n-i)/step)). | `nk-ref-hash-bytes` / `nk-hash-differential` |
| `nl_ht_fold_bytes(h,w,k)` | Horner h*33+byte, low k bytes first, k=1..4; mask to 31 bits. | `nk-ref-fold` / `nk-hash-differential` |
| `nl_ht_fold_tail(h,w,k)` | Same fold, k=1..7. | `nk-ref-fold` / `nk-hash-differential` |
| `nl_ht_hash_words(p,begin,end,h)` | Full 8-byte chunks use xor of halves then h*33; remaining bytes use Horner fold. `[begin,end)` readable; page-safe speculative tail loads retain original contract. | `nk-ref-hash-words` / `nk-hash-differential` |
| `nl_ht_str_hash_raw(p,n)` | n>=0: full hash through 128 bytes, otherwise first/last 32 plus bounded strided middle, seeded with length. | `nk-ref-hash` / `nk-hash-differential` |
| `nl_cstr_len_loop(ptr,n)` | First zero byte offset at/after n; readable NUL-terminated span; O(length-n). | `nk-ref-cstr-length` / `nk-cstr-differential` |
| `nl_cstr_len(ptr)` | Null pointer gives 0, otherwise length excluding NUL. | `nk-ref-cstr-length` / `nk-cstr-differential` |

Reference twins and differential cases: `test/nelisp-native-kit-test.el`. These host tests interpret unchanged emitted DSL forms; binary equivalence is checked separately with the nkit5 acceptance tool. Hash helpers share `heap-read-u8/u64`, `ptr-read-u64`, `nl_ht_fold_tail`, `nl_ht_hash_words`, and `nl_ht_str_hash_bytes`. C-string entry shares its single loop provider across reader/eval insertion sites. No reader builtin or native capability is added.

Existing nkit5 words keep the contracts/reference expressions in their module headers:

| Word / signature | Contract | Reference twin / differential evidence |
|---|---|---|
| `nl_align_up(n,a)` | Nonnegative extent, power-of-two a>0, sum fits; aligned raw extent. | `(logand (+ n (1- a)) (- a))`; nkit5 ordered forms / authenticated executable comparison |
| `nl_val_is_imm(v)` | Valid WORD; raw low bit 0/1. | `(logand v 1)`; nkit5 value acceptance |
| `nl_val_int(v)` | Fixnum WORD; signed raw integer. | `(ash v -2)`; nkit5 value acceptance |
| `nl_imm_int(n)` | Representable signed i62; encoded WORD. | `(logior (ash n 2) 1)` via canonical layout emitter; nkit5 value acceptance |
| `nl_imm_nil()` | Current WORD layout; returns 3. | `3` via canonical layout constant; nkit5 value acceptance |
| `nl_imm_t()` | Current WORD layout; returns 7. | `7` via canonical layout constant; nkit5 value acceptance |

These six use arithmetic/bitwise IR and the canonical value-layout emitters, have no effects and constant cost. The hash and C-string providers preserve all old call edges; they add no private allocator or layout. Other discovery rows above are unextracted candidates, not kit APIs.
