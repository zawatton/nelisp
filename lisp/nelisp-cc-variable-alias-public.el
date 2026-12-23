;;; nelisp-cc-variable-alias-public.el --- Runtime variable redirects -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Symbol-entry access qualifies under minimal-native clause 1. Public
;; policy and docstrings remain Lisp definitions. prim-globals owns watchers.

(defconst nelisp-cc-variable-alias-public--source
  '(seq
    (defun nl_pa_terminal (env entry name forbidden)
      ;; Brent's cycle detector: one mirror lookup per edge, no transport
      ;; allocation and no finite chain-length limit. FORBIDDEN is the name
      ;; about to acquire an edge during installation (0 on ordinary reads).
      (let ((current name) (checkpoint name) (power 1) (distance 0)
            (done 0) (result 0))
        (while (= done 0)
          (if (and (/= forbidden 0) (= (nelisp_symbol_key_equal current forbidden) 1))
              (seq (nelisp_env_makunbound_alias_signal_cycle name 0)
                   (setq done 1))
            (if (= entry 0)
                (seq (setq result current) (setq done 1))
              (if (and (= (nl_so_p entry) 0)
                       (or (/= (nl_val_tag entry) 12)
                           (/= (nl_sp_eq_lit (nl_record_type_word entry) 12
                                            7290602597431212403 2037544046) 1)))
                  (seq (nelisp_env_makunbound_alias_signal_malformed name 0) (setq done 1))
              (if (<= (nl_ent_n entry) 4)
                  (seq (setq result current) (setq done 1))
              (let ((target (nl_ent_w entry 4)))
                (if (= (nl_val_tag target) 0)
                    (seq (setq result current) (setq done 1))
                  (if (and (/= (nl_val_tag target) 4) (/= (nl_val_tag target) 16))
                      (seq (nelisp_env_makunbound_alias_signal_malformed name 0)
                           (setq done 1))
                    (setq current target)
                    (setq distance (+ distance 1))
                    (if (= (nelisp_symbol_key_equal current checkpoint) 1)
                        (seq (nelisp_env_makunbound_alias_signal_cycle name 0)
                             (setq done 1))
                      (seq
                       (if (= distance power)
                           (seq (setq checkpoint current) (setq power (* power 2))
                                (setq distance 0)) 0)
                       (setq entry (nelisp_mirror_lookup_entry env current))))))))))))
        result))
    (defun nl_pa_canonical (env name)
      (nl_pa_terminal env (nelisp_mirror_lookup_entry env name) name 0))
    (defun nl_pa_read_cell_w (env name buffer mode)
      ;; Modes 0/1 read or test the default. Modes 2/3 read or test the
      ;; binding in BUFFER. Keep the original name for void-variable.
      (let ((tag (nl_val_tag name)))
        (cond
         ;; GNU local-variable-p resolves its optional buffer before
         ;; checking the variable. buffer-local-value checks the symbol first.
         ((and (= mode 3) (/= (nl_val_tag buffer) 0)
               (/= (bf_bufferp_value_w buffer) 7))
          (nl_abi_fail (bf_wrong_type_named (wf_word_view buffer)
                                           31650977226847586 0 0 7) 0))
         ((and (/= tag 0) (/= tag 1) (/= tag 4) (/= tag 16))
          (if (and (= tag 19) (= (nl_positioned_flag 0) 1))
              (nl_pa_read_cell_w env (heap-read-u64 (wf_word_view name) 8) buffer mode)
            (nl_abi_fail (bf_wrong_type_symbolp (wf_word_view name)) 0)))
         ((and (= mode 2) (/= (bf_bufferp_value_w buffer) 7))
          (nl_abi_fail (bf_wrong_type_named (wf_word_view buffer)
                                           31650977226847586 0 0 7) 0))
         ((or (= tag 0) (= tag 1) (= (bf_keyword_raw name) 1))
          (if (= mode 3) 3 (if (= mode 1) 7 name)))
         (t
          (let* ((entry (nelisp_mirror_lookup_entry_owned env name))
                 (canonical
                  (if (and (/= entry 0) (/= (nelisp_env_alias_slot_candidate entry 0) 3))
                      (nl_pa_terminal env entry name 0)
                    name)))
            (if (= canonical 0) 0
              (nl_pa_read_selected_cell env name canonical
               (if (= canonical name) entry (nelisp_mirror_lookup_entry_owned env canonical))
               buffer mode)))))))
    (defun nl_pa_read_selected_cell (env name canonical entry buffer mode)
      (let* ((redirect (if (and (>= mode 2) (/= entry 0) (> (nl_ent_n entry) 5))
                           (nl_ent_w entry 5) 3))
             (localized (and (= (nl_val_tag redirect) 8) (>= (vector-len redirect) 2)))
             (local (if (= localized 1) (nl_pa_read_local_cell env redirect buffer) 0)))
        (if (= mode 3)
            (if (or (/= local 0)
                    (and (= (nl_val_tag canonical) 4)
                         (= (sexp-name-eq canonical "enable-multibyte-characters") 1)))
                7 3)
          (let ((value (if (= local 0) (nl_pa_read_default_cell env canonical entry)
                         (nl_sym_find_value_w env local 0))))
            (if (= value 0) 0
              (if (or (= value 2) (= (wf_bytecode_w_unbound_p env value) 1))
                  (if (= mode 1) 3
                    ;; A localized symbol without a cell in BUFFER uses
                    ;; the canonical name when its default is void.
                    (seq (nl_stash_void_variable env
                          (if (and (= localized 1) (= local 0)) canonical name))
                         0))
                (if (= mode 1) 7 value)))))))
    (defun nl_pa_read_default_cell (env name entry)
      (let ((cell (nelisp_frame_stack_find_kind (+ env 32) name 1 0)))
        (if (/= cell 0) (nl_cell_get_value_w cell 0)
          (if (= entry 0) 2 (nl_ent_w entry 0)))))
    (defun nl_pa_read_local_cell (env redirect buffer)
      ;; Look in the requested buffer without selecting it. With a nil
      ;; buffer only the predicate can get here; use the redirect's
      ;; dynamically bound current buffer.
      (let ((selected (if (= (nl_val_tag buffer) 0)
                          (nl_sym_find_value_w env (nl_vector_slot_word redirect 0) 0)
                        buffer))
            (locals (nl_vector_slot_word redirect 1))
            (cell 0))
        (while (and (= (nl_val_tag locals) 7) (= cell 0))
          (let ((pair (nl_cons_car_word locals)))
            (if (and (= (nl_val_tag pair) 7) (= (bf_eq2 (nl_cons_car_word pair) selected) 1))
                (setq cell (nl_cons_cdr_word pair))
              (setq locals (nl_cons_cdr_word locals)))))
        cell))
    (defun nl_pa_public_name (name _pad)
      (if (and (= (nl_val_tag name) 4) (= (sexp-name-eq name "nil") 1)) 3
        (if (and (= (nl_val_tag name) 4) (= (sexp-name-eq name "t") 1)) 7 name)))
    (defun nl_pa_alias_read_w (mirror frames entry validated)
      ;; The usual single redirect needs one additional hash, not a full
      ;; canonicalization followed by two more terminal lookups. 6 requests
      ;; the general chain/local resolver; it is not a valid Lisp WORD.
      ;; Use the same mirror entry-identity trust as the plain path; keep
      ;; full record/type-name authentication in the general resolver.
      ;; VALIDATED is set only by the shared slot-4 checkpoint. Both read
      ;; paths retain full validation when that checkpoint rejects ENTRY.
      ;; Raw-v2 frame bindings remain deep through every callback.
      (if (and (= (heap-read-u64 (data-addr nl_root_pin_control) 48) 2)
                     (= (atomic-fetch-add (data-addr nl_root_pin_control) 0) 1)
                     (= (heap-read-u64 (data-addr nl_root_pin_control) 8) mirror))
          6
        (if (or (= validated 1)
              (and (= (nl_ent_p entry) 1) (> (nl_ent_n entry) 4)))
          (let ((target (nl_ent_w entry 4)))
            (if (or (= (nl_val_tag target) 4) (= (nl_val_tag target) 16))
                ;; TARGET is the symbol WORD owned by the live mirror entry.
                ;; No allocation/safepoint occurs before the owned lookup.
                (let ((terminal (nelisp_mirror_lookup_entry_owned mirror target)))
                  (if (if (= terminal 0) 1
                        ;; The shared predicate already rejects non-records.
                        (= (nl_sb_plain_entry_p terminal) 1))
                      ;; Alias bases are declared special. Their dynamic
                      ;; bindings are shallow outside workers; pre-existing
                      ;; lexical bindings of the base do not bind the alias.
                      (let ((cell (if (= (nl_sb_worker_p mirror) 0) 0
                                    (if (= frames 0) 0
                                      (nelisp_frame_stack_find_kind frames target 1 0)))))
                        (if (= cell 0)
                            (if (= terminal 0) 2 (nl_ent_w terminal 0))
                          (nl_cell_get_value_w cell 0)))
                    6))
              6))
        6)))
    (defun nl_pa_binding_name (env frames name)
      (let ((entry (nelisp_mirror_lookup_entry env name)))
        (if (= entry 0) name
          (let* ((address (alloc-bytes 8 8))
                 (status (nelisp_env_variable_canonicalize env frames entry name address 0))
                 (canonical (if (or (= status 0) (= status 3))
                                (heap-read-u64 address 0) 0)))
            (seq (dealloc-bytes address 8 8)
                 (if (= canonical 0) 0
                   (if (= (nelisp_mirror_is_constant env canonical) 1)
                       (seq (bf_setting_constant (nl_pa_public_name canonical 0)) 0) canonical)))))))
    (defun nl_pa_source_kind (env name)
      ;; 1=let-bound source, 2=buffer-local source, 0=ordinary variable.
      (let* ((frames (+ env 32)) (entry (nelisp_mirror_lookup_entry env name))
             (depth (nl_word_payload (nl_record_slot_word frames 1))) (kind 0))
        (if (and (/= entry 0) (> (nl_ent_n entry) 5)
                 (= (nelisp_env_entry_slot_tag entry 5) 8))
            (setq kind 2)
          (if (/= (nelisp_frame_stack_find_kind frames name 1 0) 0) (setq kind 1)
            (while (and (> depth 0) (= kind 0))
              (let* ((frame (nl_vector_slot_word (nl_record_slot_word frames 0) (- depth 1)))
                     (names (nl_record_slot_word frame 1)))
                (while (and (= (nl_val_tag names) 7) (= kind 0))
                  (let ((item (nl_cons_car_word names)))
                    (if (and (= (nl_val_tag item) 8)
                             (= (nelisp_symbol_key_equal (nl_vector_slot_word item 0) name) 1))
                        (setq kind 1) 0))
                  (setq names (nl_cons_cdr_word names))))
              (setq depth (- depth 1)))))
        (if (and (= kind 0) (/= (nl_ps_outer_saved env name) 0))
            (setq kind 1) 0)
        ;; GNU considers the target let-bound while its pre-write watcher
        ;; runs. Each raw link points to a rooted canonical symbol view.
        (let ((pending (heap-read-u64 (nl_n4_state env) 24)))
          (while (and (= kind 0) (/= pending 0))
            (if (= (nelisp_symbol_key_equal (heap-read-u64 pending 8) name) 1)
                (setq kind 1) 0)
            (setq pending (heap-read-u64 pending 0))))
        (+ (* kind 4) 1)))
    (defun nl_pa_entry (env name)
      (let ((entry (nelisp_mirror_lookup_entry env name)))
        (if (/= entry 0) entry
          (let ((scratch (alloc-bytes 32 8)))
            (seq (nl_env_build_scratch (+ env 64) (+ env 64) scratch)
                 (nelisp_mirror_set_value_or_insert env name scratch 0)
                 (nelisp_mirror_lookup_entry env name))))))
    (defun nl_pa_constant_name (value)
      ;; A private Symbol key for the constant's mirror entry. The ordinary
      ;; symbol allocator canonicalizes these names to nil/t, which are
      ;; immediate WORDs and cannot be used as symbol-entry addresses.
      (let ((bytes (alloc-bytes 8 1)) (symbol (alloc-bytes 32 8)))
        (seq (ptr-write-u64 bytes 0 (if (= (nl_val_tag value) 0) 7104878 116))
             (nl_alloc_symbol_plain bytes (if (= (nl_val_tag value) 0) 3 1) symbol)
             symbol)))
    (defun nl_pa_local_entry (env name)
      ;; Ordinary entries have five slots. Explicit locals need the sixth;
      ;; publish a complete shadow entry rather than reading the type trailer
      ;; as slot 5. Redirects follow names, preserving existing aliases.
      (if (or (= (nl_val_tag name) 0) (= (nl_val_tag name) 1)
              (= (bf_keyword_raw (wf_word_view name)) 1))
          (seq (bf_setting_constant (wf_word_view name)) 0)
      (if (and (/= (nl_val_tag name) 4) (/= (nl_val_tag name) 16))
          (seq (bf_wrong_type_symbolp (wf_word_view name)) 0)
      (if (= (nl_thread_mirror_mutation_guard env name) 1) 0
        (let ((old (nl_pa_entry env name)))
          (if (> (nl_ent_n old) 5) old
            (let ((entry (alloc-bytes 32 8)) (scratch (alloc-bytes 32 8)) (i 0))
              (seq
               (record-make (nl_record_type_word old) 9 entry)
               (while (< i (record-slot-count old))
                 (record-slot-set entry i (nl_record_slot_word old i))
                 (setq i (+ i 1)))
               (nl_env_build_scratch (+ env 64) (+ env 64) scratch)
               (nl_function_epoch_bump)
               (nelisp_mirror_bucket_prepend env name entry scratch)
               ;; A shadow entry replaces the exact cached record identity.
               ;; Do not allocate N4 state for unrelated local creation.
               (let ((state (heap-read-u64 env 176)))
                 (if (and (/= state 0)
                          (= (heap-read-u64 state 32) (+ (nl_word_payload old) 6)))
                     (ptr-write-u64 state 32 0) 0))
               entry))))))))
    (defun nl_n3_defvaralias_raw_w (alias base env _pad)
      ;; Callbacks can replace either cell and collect. Root all borrowed
      ;; operands, including private nil/t keys and the migrating old value.
      (let* ((mark (nl_root_mark env))
             (roots (nl_anchor_views env 5)) (result 0))
        (seq
         (if (= roots 0) (wf_bytecode_root_exhausted)
           (seq (wf_word_store_out (heap-read-u64 roots 0) alias)
                (wf_word_store_out (heap-read-u64 roots 8) base)
                (setq result (nl_pa_install_w (heap-read-u64 roots 0) (heap-read-u64 roots 8) env roots))))
         (nl_root_release env mark)
         result)))
    (defun nl_pa_install_w (alias base env roots)
      (if (and (/= (nl_val_tag alias) 4) (/= (nl_val_tag alias) 16))
          (seq (bf_wrong_type_symbolp alias) 0)
        (if (= (nl_thread_mirror_mutation_guard env alias) 1) 0
          (let* ((base-name
                  (seq (wf_word_store_out (heap-read-u64 roots 16)
                         (if (or (= (nl_val_tag base) 0) (= (nl_val_tag base) 1))
                             (nl_pa_constant_name base) base))
                       (heap-read-u64 roots 16)))
                 (terminal (nl_pa_terminal env (nelisp_mirror_lookup_entry env base-name)
                                           base-name alias)))
            (if (= terminal 0) 0
              (let* ((alias-entry (nl_pa_entry env alias))
                     (base-entry (nl_pa_entry env terminal))
                     (saved (bf_dynamic_lookup_w env alias 0))
                     (migration 0))
                (seq
                 (wf_word_store_out (heap-read-u64 roots 24) terminal)
                 (setq terminal (heap-read-u64 roots 24))
                 (if (and (/= saved 0) (/= saved 2))
                     (seq (wf_word_store_out (heap-read-u64 roots 32) saved)
                          (setq saved (heap-read-u64 roots 32))) 0)
                 (if (or (= (nl_val_tag base) 0) (= (nl_val_tag base) 1)
                         (= (bf_keyword_raw base-name) 1))
                     (seq (nl_ent_set base-entry 0 base)
                          (nl_ent_set base-entry 3 7)) 0)
                 (if (and (/= saved 0) (/= saved 2)
                          (= (bf_dynamic_lookup_w env terminal 0) 2))
                     (seq
                      ;; GNU calls this initialization a let notification.
                      (if (/= (logand (heap-read-u64 env 112) 1048576) 0)
                          ;; GNU calls this `let', but it installs a value,
                          ;; not a dynamic binding. Its watcher may alias BASE.
                          (setq migration (nl_n3_notify env terminal saved 7)) 0)
                      (if (= migration 0)
                          (setq migration (nl_n3_set_dynamic_raw env terminal saved)) 0)) 0)
                 (if (and (= migration 0)
                          (/= (logand (heap-read-u64 env 112) 1048576) 0))
                     (setq migration (nl_n3_notify env alias base 5)) 0)
                 (if (/= migration 0) 0
                   ;; A watcher can reenter, resize the source entry or alter
                   ;; the proposed chain. Never publish through a cached record.
                   (if (= (nl_pa_terminal env (nelisp_mirror_lookup_entry env base-name)
                                           base-name alias) 0) 0
                   (seq (setq alias-entry (nl_pa_entry env alias))
                        (wf_dirty)
                        (nl_ent_set alias-entry 4 base-name)
                        (if (> (nl_ent_n alias-entry) 5)
                            (nl_ent_set alias-entry 5 3) 0)
                        (bf_declare_special env alias)
                        (bf_declare_special env base-name)
                        ;; The result outlives the wrapper's temporary roots.
                        (if (= (nl_val_tag base) 0) 3
                          (if (= (nl_val_tag base) 1) 7
                            (nl_word_clone base)))))))))))))
    (defun nl_pa_alias_pairs_w (env _pad)
      ;; Read native routing, including uninterned names. Shadowed entries
      ;; from a five-to-six-slot upgrade must not appear twice.
      (let* ((buckets (nl_record_slot_word (nl_record_slot_word env 0) 1))
             (i 0) (result 3))
        (while (< i (vector-len buckets))
          (let ((chain (nl_vector_slot_word buckets i)))
            (while (= (nl_val_tag chain) 7)
              (let* ((pair (nl_cons_car_word chain)) (key (nl_cons_car_word pair))
                     (entry (nl_cons_cdr_word pair)))
                (if (and (> (nl_ent_n entry) 4)
                         (/= (nl_val_tag (nl_ent_w entry 4)) 0))
                    (let ((name (if (= (nl_val_tag key) 16) key
                                  (bf_intern_w key 0))))
                      (if (= entry (nelisp_mirror_lookup_entry env name))
                          (setq result
                                (nelisp_cons_construct_w
                                 (nelisp_cons_construct_w name
                                  (nl_pa_public_name (nl_ent_w entry 4) 0) 0)
                                 result 0)) 0)) 0))
              (setq chain (nl_cons_cdr_word chain))))
          (setq i (+ i 1)))
        ;; Doc 226 D9 stage 2: an uninterned symbol is its own object and
        ;; never enters the buckets, so its aliases come from the symbol
        ;; blocks.
        (nl_pa_uninterned_alias_pairs result 0)))
    ;; The uninterned half of `nelisp--native-variable-alias-pairs', a
    ;; NeLisp enumerator with no GNU twin (GNU's mapatoms never reaches an
    ;; uninterned symbol).  The walk visits every symbol_block cell (48
    ;; bytes each); a live kind-16 cell whose redirect (header bits 8-9) is
    ;; SYMBOL_VARALIAS adds (SYMBOL . TARGET) to RESULT.  A swept cell keeps
    ;; its kind, so its dead marker (#xdead0 at +24) excludes it.  Symbols
    ;; taken from the general heap in a parallel section, and symbols
    ;; restored from an image, are not in a symbol_block and are not seen.
    (defun nl_pa_uninterned_alias_pairs (result _pad)
      (let* ((blk (nl_symbol_block_first)) (n 0) (i 0) (c 0) (h 0))
        (while (> blk 0)
          (setq n (nl_symbol_block_cells blk))
          (setq i 0)
          (while (< i n)
            (setq c (+ blk (* i 48)))
            (setq h (heap-read-u64 c 0))
            (if (and (= (logand h 63) 16) (= (logand (sar h 8) 3) 1)
                     (/= (heap-read-u64 c 24) 912080))
                (setq result
                      (nelisp_cons_construct_w
                       (nelisp_cons_construct_w
                        (+ c 6) (nl_pa_public_name (nl_ent_w (+ c 6) 4) 0) 0)
                       result 0))
              0)
            (setq i (+ i 1)))
          (setq blk (nl_symbol_block_next blk)))
        result))
    (defun nl_pa_dirty_default (name frame-entry)
      ;; Ordinary symbol-cell writes already guard the FX table binding.
      ;; A default written straight to a saved frame cell bypasses that store.
      (if (or (= (nl_fx_guard_symbol_p (nl_word_canon name)) 1)
              (and (/= frame-entry 0)
                   (= (nl_word_canon frame-entry)
                      (ptr-read-u64 (data-addr nl_fx_tbl_cache) 0))))
          (wf_dirty)
        (wf_dirty_escape)))
    (defun nl_pa_default_w (op name value env)
      (let ((canonical (nl_pa_canonical env name)))
        (if (= canonical 0)
            (if (and (= (nl_val_tag name) 19)
                     (= (nl_positioned_flag 0) 1))
                (nl_pa_default_w op (heap-read-u64 (wf_word_view name) 8) value env)
              0)
          (let* ((entry (nelisp_mirror_lookup_entry env canonical))
                 (cell (nelisp_frame_stack_find_kind (+ env 32) canonical 1 0))
                 (old (if (/= cell 0) (nl_cell_get_value_w cell 0)
                        (if (= entry 0) 2 (nl_ent_w entry 0))))
                 (void (if (= old 2) 1 (wf_bytecode_w_unbound_p env old))))
            (if (= (sexp-name-eq op "variable-default-boundp") 1)
                (if (= void 1) 3 7)
              (if (= (sexp-name-eq op "variable-set-default") 1)
                  (if (= (nelisp_mirror_is_constant env canonical) 1)
                      (seq (bf_setting_constant name) 0)
                    (if (= (nl_thread_mirror_mutation_guard env canonical) 1) 0
                      (if (/= (logand (heap-read-u64 env 112) 1048576) 0)
                          ;; Preserve the source across callbacks: GNU set
                          ;; follows a watcher-retargeted alias afterwards.
                          (nl_pa_watched_default_w env name value 0)
                        (seq (nl_pa_dirty_default canonical (if (= cell 0) 0 entry))
                             (if (/= cell 0) (nl_cell_set_w cell value)
                               (nelisp_env_setv_mirror_lazy env canonical value (+ env 64)))
                             value))))
                (if (= void 1)
                    (if (and (= entry 0) (= (nl_val_tag name) 19)
                             (= (nl_positioned_flag 0) 1))
                        (nl_pa_default_w op
                         (heap-read-u64 (wf_word_view name) 8) value env)
                      (seq (nl_stash_void_variable env name) 0))
                  old)))))))
    (defun nl_pa_watched_default_w (env name value _pad)
      (let* ((mark (nl_root_mark env)) (roots (nl_anchor_views env 2))
             (result (alloc-bytes 8 8)))
        (seq
         (ptr-write-u64 result 0 0)
         (if (= roots 0) (wf_bytecode_root_exhausted)
           (seq
            (wf_word_store_out (heap-read-u64 roots 0) name)
            (wf_word_store_out (heap-read-u64 roots 8) value)
            (if (= (nl_n3_notify env (heap-read-u64 roots 0) (heap-read-u64 roots 8) 6) 0)
                (let* ((canonical (nl_pa_canonical env (heap-read-u64 roots 0)))
                       (cell (if (= canonical 0) 0
                               (nelisp_frame_stack_find_kind (+ env 32) canonical 1 0))))
                  (if (= canonical 0) 0
                    (if (= (nelisp_mirror_is_constant env canonical) 1)
                        (bf_setting_constant (heap-read-u64 roots 0))
                      (if (= (nl_thread_mirror_mutation_guard env canonical) 1) 0
                        (seq (nl_pa_dirty_default
                              canonical (if (= cell 0) 0 (nelisp_mirror_lookup_entry env canonical)))
                             (if (= (if (/= cell 0)
                                        (seq (nl_cell_set_w cell (heap-read-u64 roots 8)) 0)
                                      (nelisp_env_setv_mirror_lazy env canonical (heap-read-u64 roots 8) (+ env 64))) 0)
                                 (nl_val_clone_into (heap-read-u64 roots 8) result) 0)))))) 0)))
         (nl_root_release env mark)
         (heap-read-u64 result 0))))
    (defun nl_pa_operation_w (args env _pad)
      (let* ((op (nl_apply_list_nth args 0)) (name (nl_apply_list_nth args 1)))
        (if (= (sexp-name-eq op "variable-aliases") 1) (nl_pa_alias_pairs_w env 0)
        ;; Doc 226 D5: GNU Fdefvaralias refuses a FORWARDED new alias.
        (if (= (sexp-name-eq op "variable-forwarded-p") 1)
            (if (= (extern-call nl_sym_forwarded_p env name) 1) 7 3)
        (if (= (sexp-name-eq op "variable-special-p") 1)
            (if (= (extern-call bf_declared_special_p env name) 1) 7 3)
        ;; GNU eval.c:889 internal--define-uninitialized-variable sets the
        ;; declared_special bit; internal-make-var-non-special clears it.
        (if (= (sexp-name-eq op "variable-declare-special") 1)
            (seq (extern-call bf_declare_special env name) 3)
        (if (= (sexp-name-eq op "variable-make-non-special") 1)
            (seq (extern-call nl_sym_set_special env name 0) 3)
        ;; GNU add-variable-watcher / remove: trapped_write of NAME's own cell.
        (if (= (sexp-name-eq op "variable-set-trapped") 1)
            (seq (extern-call nl_sym_set_trapped env name
                              ;; 0 off, 1 on, 2 (the fixnum) on with nil writes unnotified.
                              (let* ((on (nl_apply_list_nth args 2)))
                                (if (= (nl_val_tag on) 0) 0
                                  (if (= (nl_val_tag on) 2) 2 1)))) 3)
        (if (or (= (sexp-name-eq op "variable-default-value") 1)
                (= (sexp-name-eq op "variable-default-boundp") 1)
                (= (sexp-name-eq op "variable-set-default") 1))
            (nl_pa_default_w op name (nl_apply_list_nth args 2) env)
        ;; Doc 226 D9: Lisp reads and writes D1's entry slots by number;
        ;; the symbol object itself never reaches Lisp.  NAME K reads slot K
        ;; (`-create' makes the canonical variable's object first); NAME
        ;; (K . VALUE) stores VALUE and answers the slot's new value.
        (if (or (= (sexp-name-eq op "variable-entry-slot") 1)
                (= (sexp-name-eq op "variable-entry-slot-create") 1))
            ;; The list accessor answers a view, so K is read as an Int.
            (let* ((canonical (nl_pa_canonical env name))
                   (kv (nl_apply_list_nth args 2))
                   (k (if (= (logand kv 3) 1) (sar kv 2) (heap-read-u64 kv 8))))
              (if (= canonical 0) 0
                (let ((entry (if (= (sexp-name-eq op "variable-entry-slot") 1)
                                 (nelisp_mirror_lookup_entry env canonical)
                               (nl_pa_local_entry env canonical))))
                  (if (= entry 0) 3 (nl_ent_w entry k)))))
        (if (= (sexp-name-eq op "variable-entry-slot-set") 1)
            (let ((canonical (nl_pa_canonical env name))
                  (cell (nl_apply_list_nth args 2)))
              (if (= canonical 0) 0
                (let ((entry (nl_pa_local_entry env canonical))
                      (k (sar (nl_cons_car_word cell) 2)))
                  (if (= entry 0) 0
                    (seq (wf_dirty)
                         (nl_ent_set entry k (nl_cons_cdr_word cell))
                         (nl_ent_w entry k))))))
        (if (= (sexp-name-eq op "variable-alias-source-kind") 1)
            (nl_pa_source_kind env name)
        (if (= (sexp-name-eq op "variable-alias-set") 1)
            (nl_sf_defvaralias_apply_w name (nl_apply_list_nth args 2) env 0)
          (if (= (sexp-name-eq op "variable-alias-delete") 1)
              (let* ((entry (nelisp_mirror_lookup_entry env name))
                     (was-alias (if (= entry 0) 0
                                  (= (nelisp_env_alias_slot_candidate entry 0) 0))))
                (if (= (nl_thread_mirror_mutation_guard env name) 1) 0
                  (seq (if (/= entry 0)
                           (seq (wf_dirty) (nl_ent_set entry 4 3)
                                (nl_ent_set entry 0 (+ env 64))
                                (if (= was-alias 1) (bf_fx_special_bump env) 0)) 0)
                       name)))
            (let ((canonical (if (or (= (nl_val_tag name) 4) (= (nl_val_tag name) 16))
                                 (nl_pa_canonical env name) name)))
              (if (= canonical 0) 0
                (if (= (sexp-name-eq op "constant-variable-p") 1)
                    (if (= (nelisp_mirror_is_constant env canonical) 1) 7 3)
              (nl_pa_public_name canonical 0)))))))))))))))))))
  "WORD-only variable alias operations; no additional public native entry.")

(provide 'nelisp-cc-variable-alias-public)
;;; nelisp-cc-variable-alias-public.el ends here
