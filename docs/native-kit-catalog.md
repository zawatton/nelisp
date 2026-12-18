# Native kit catalog

## Live syntax and subject access

These helpers are internal native words, not additional Lisp builtins. They
perform tagged object access (native surface clause 1). The VM keeps raw
subject cursors and cannot call allocating Lisp while those cursors are live.
Ordinary callers should continue using the compiled Lisp property API.

| Word | Contract | Shared dependencies | Lisp reference / differential |
| --- | --- | --- | --- |
| `nl_interval_plist_at` | Tagged interval root, zero-based character position -> tagged plist or nil; no allocation | `nl_vector_slot_word`, `nl_word_payload` | `rxn-syntax-at-pos`, `par-regexp-inline-syntax-properties` |
| `nl_syntax_at_pos` | Root, character position, character, base syntax code, live syntax table, environment -> effective code or -2 | `nl_interval_plist_at`, `nl_pl_get_w`, `nl_pl_entry`, `nl_pl_read`, `nl_char_table_get_raw_w`, `nl_lct_owner_ref`, `nl_lct_ref` | `rxn-syntax-at-pos`, same differential |
| `nl_subject_byte` | String pointer or negative gap descriptor, logical byte position -> byte | `heap-read-u8`, `ptr-read-u64` | Existing regexp VM differential suite |
| `nl_subject_u64` | Same subject, logical byte position -> unaligned 64-bit read across gap | `nl_subject_byte` | Existing regexp VM differential suite |
| `nl_subject_decode` | Same subject, logical byte position and limit -> packed character / width | `nl_gb_dec` | Existing regexp VM differential suite |
| `nl_subject_char_count` | Same subject, logical byte range -> character count | `nl_gb_leads` | Existing regexp VM differential suite |
| `m5_rx_syntax_at` | Regexp adapter: byte position and live capture context -> syntax code | `nl_syntax_at_pos`, `nl_subject_char_count` | `rxn-syntax-at`, same differential |

The four `nl_subject_*` words replace the former private `m5_rx_byte`,
`m5_rx_u64`, `m5_rx_dec` and `m5_rx_leads` definitions. String and gap VM
callers use the same definitions. Capture slot 465 roots `[intervals, last-byte, last-character, syntax-table]`; tagged -1
disables properties. Multibyte lookup counts only the byte range since the
last query, including backward queries after a VM rewind. The existing context environment field
at scratch offset 3160016 is shared with category lookup.

Property aliases retain the equivalence proof for syntax atoms/assertions.
GNU POSIX word/space bitmaps use global syntax and need no property proof.
Inline syntax reads reread live category symbol plists and syntax conses.
Candidate fastmaps are bypassed for property-enabled syntax programs.

The VM borrows the interval root and syntax table only for one call; `m5_rx_search`
clears both references when a syntax program returns, including declines.
Plain helper searches preserve a context prepared by their caller. `rxn-exec` mirrors
this lifetime so killed buffers are not retained by the reusable cursor.

Integration naming: natmb1 now publishes the equivalent accessors as
`nk_text_read_u8`, `nk_text_read_u64`, `nk_text_decode`, and
`nk_text_count_chars`. The four `nl_subject_*` bodies in this lane are
identical after symbol renaming; retain one definition when integrating
the lanes and map the names accordingly.
