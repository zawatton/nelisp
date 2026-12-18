# Native kit catalog

## Live syntax and subject access

These helpers are internal native words, not additional Lisp builtins. They
perform tagged object access (native surface clause 1). The VM keeps raw
subject cursors and cannot call allocating Lisp while those cursors are live.
Ordinary callers should continue using the compiled Lisp property API.

| Word | Contract | Shared dependencies | Lisp reference / differential |
| --- | --- | --- | --- |
| `nl_interval_plist_at` | Tagged interval root, zero-based character position -> tagged plist or nil; no allocation | `nl_vector_slot_word`, `nl_word_payload` | `rxn-syntax-at-pos`, `par-regexp-inline-syntax-properties` |
| `nl_syntax_at_pos` | Root, character position, character, base syntax code, live syntax table, call-local defaults, ASCII-code cache and generation, environment -> effective code or -2 | `nl_interval_plist_at`, `nl_pl_get_w`, `nl_pl_entry`, `nl_pl_read`, `nk_chars_table_ref` | `rxn-syntax-at-pos`, same differential |
| `nk_text_read_u8` | String pointer or negative gap descriptor, logical byte position -> byte | `heap-read-u8`, `ptr-read-u64` | Existing regexp VM differential suite |
| `nk_text_read_u64` | Same subject, logical byte position -> unaligned 64-bit read across gap | `nk_text_read_u8` | Existing regexp VM differential suite |
| `nk_text_decode` | Same subject, logical byte position and limit -> packed character / width | `nl_gb_dec` | Existing regexp VM differential suite |
| `nk_text_count_chars` | Same subject, logical byte range -> character count | `nl_gb_leads` | Existing regexp VM differential suite |
| `m5_rx_syntax_at` | Regexp adapter: byte position and live capture context -> syntax code | `nl_syntax_at_pos`, `nk_text_count_chars` | `rxn-syntax-at`, same differential |

The four `nk_text_*` words replace the former private `m5_rx_byte`,
`m5_rx_u64`, `m5_rx_dec` and `m5_rx_leads` definitions. String and gap VM
callers use the same definitions. Capture slot 471 (`nelisp-rx-context-syntax-state-slot`) roots `[intervals, last-byte, last-character, syntax-table, default-syntax, ASCII-codes, generation]`; tagged -1
disables properties. Multibyte lookup counts only the byte range since the
last query, including backward queries after a VM rewind. The existing context environment field
at scratch offset 3160016 is shared with category lookup.

Property aliases retain the equivalence proof for syntax atoms/assertions.
GNU POSIX word/space bitmaps use global syntax and need no property proof.
Inline syntax reads reread live category symbol plists and syntax conses.
Candidate fastmaps remain conservative for property-enabled syntax programs.
The default property is captured once per callback-free VM call. ASCII table
codes are packed as `(generation << 5) | (code + 2)` in the caller-owned cache;
only immediate values are stored. Callers provide a cache covering their input
character range; the current regexp adapter uses 128 ASCII entries.
Preparation advances the generation, clearing
the cache only on wrap at 0x1000000. This invalidates raw table-cons edits between
calls without clearing 128 slots on every search. With property lookup disabled,
the Lisp entry skips syntax preparation entirely.

The VM borrows the interval root, syntax table and default property only for one
call; after validation captures the context, `m5_rx_search` clears these
references and resets capture slot 471 on either result. The Lisp entry
releases a real context left by an earlier validation decline. An absent or
already released context needs no further clearing.
Plain helper searches preserve a context prepared by their caller. `rxn-exec` mirrors
this lifetime so killed buffers are not retained by the reusable cursor.

For context-free calls, the build derives `m5_rx_plain_bnd`,
`m5_rx_plain_bnd_wide`, `m5_rx_plain_cls`, `m5_rx_plain_run`, `m5_rx_plain_scan_buffer`, and
`m5_rx_plain_scan`, plus their `m5_rx_g_plain_*` gap variants, from the same
opcode forms. Dispatch selects the family once per search. The derivation
folds the absent property context and retains `m5_rx_sy` for ASCII and
`m5_rx_syntax` for wide table lookup; it
duplicates neither opcode definitions nor subject access helpers. Lisp twins
remain `rxn-bnd`, `rxn-cls`, `rxn-run`, and `rxn-exec` with properties disabled.

The compiler's first-map is already conservative for live syntax: leading
syntax consumers admit every ASCII character, assertions consume no byte,
and leading literals/sets remain required regardless of later properties.
The VM therefore retains that map for property-enabled programs, avoiding
both extra candidates and a whole-tree absence proof. `rxn-exec` mirrors this
rule. `par-regexp-map-witnesses` keeps initial/refill/restore and late
syntax/category witnesses against GNU. Only the unrefilled raw-cons observation
is omitted for the documented pre-existing divergence; restoration uses `aset`. Ordinary compiled Lisp caches repeated
capture-vector reads; no property proof runs on the nil entry.
An empty buffer/string interval root with nil default properties also selects
that body directly. The property-only entry is used only when a context can
exist, and its fallback release runs only when validation left a real context.

Decline diagnostics write only the opcode, on the declining edge. The
scratch offset is declared once as `nelisp-rx-scratch-decline-opcode-offset`
in `nelisp-regexp-native-layout.el`;
successful VM runs perform no diagnostic check or write.

Buffer calls reuse the existing buffer-argument ABI of `nelisp--rx-exec`.
`m5_rx_buffer_search` derives its complete search plan and ownership scope
from `m5_rx_search`, preserving high-byte and wide-literal shortcuts. It uses
the contiguous family at a gap edge and the shared `nk_text_*` family
across a gap. Its logical end comes from the native record; character/byte
conversion uses `nl_gb_c2b` and `nl_gb_cache`. Lisp no longer stages and clears
a buffer hint or computes a redundant encoded character count.

Integrated layout: the former `nl_subject_*` aliases have no duplicate bodies.
Both lanes use the `nk_text_*` definitions and the shared `nk_chars_table_ref`
owner lookup. Slot 465 retains the wide syntax root; slots 466..470 retain
script/category/word-boundary/case roots; slot 471 holds property state, in a
472-slot capture vector. Scratch layout and opcode numbers are shared without
renumbering. ASCII plain boundaries remain inlinable; their wide continuation
remains a shared call.
