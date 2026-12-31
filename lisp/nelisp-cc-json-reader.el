;;; nelisp-cc-json-reader.el --- rooted JSON input workspace -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst nelisp-cc-json-reader--source
  '(seq
    (defun nl_json_byte (data pos limit gap skip)
      (if (< pos limit)
          (ptr-read-u8 data (if (< pos gap) pos (+ pos skip)))
        -1))
    (defun nl_json_source_data (source)
      (if (vw-is string source)
          (nl_bi_strptr source)
        (ptr-read-u64 (vw-addr string (ptr-read-u64 (vw-addr vectorlike-only source) 24)) 24)))

    ;; The input is indexed in bytes across a possible gap. The context
    ;; holds only raw counters and borrowed addresses. Its root frame owns
    ;; the source, object workspace, options, result, escape workspace
    ;; and hash-table marker.
    ;; Context words: roots, limit, gap, gap size, cursor, error, number of
    ;; workspace words, workspace capacity, bytes, escape capacity, env,
    ;; physical source offset, logical byte origin, character origin (or -1),
    ;; gap and gap size before `nl_json_read_rebase', address up to which new
    ;; table memory is mapped, the size of the next such step, and the number
    ;; of symbol keys read before the key cache was made.
    (defun nl_json_read_peek (p)
      (nl_json_byte (ptr-read-u64 p 64) (ptr-read-u64 p 32)
                    (ptr-read-u64 p 8) (ptr-read-u64 p 16) (ptr-read-u64 p 24)))
    (defun nl_json_read_take (p)
      (let* ((c (nl_json_read_peek p)))
        (seq
         (if (>= c 0)
             (ptr-write-u64 p 32 (+ (ptr-read-u64 p 32) 1))
           0)
         c)))
    (defun nl_json_read_required (p)
      (let* ((c (nl_json_read_take p)))
        (seq (if (< c 0) (ptr-write-u64 p 40 1) 0) c)))
    (defun nl_json_read_space (p)
      (let* ((pos (ptr-read-u64 p 32))
             (c (if (and (< pos (ptr-read-u64 p 8)) (< pos (ptr-read-u64 p 16)))
                    (ptr-read-u8 (ptr-read-u64 p 64) pos)
                  0)))
        ;; Any other byte, a gap or the end of input takes the general loop.
        (if (> c 32)
            (seq (ptr-write-u64 p 32 (+ pos 1)) c)
          (nl_json_read_space_slow p))))
    (defun nl_json_read_space_slow (p)
      (let* ((c (nl_json_read_required p)))
        (seq
         (while (or (= c 32) (= c 9) (= c 10) (= c 13))
           (setq c (nl_json_read_required p)))
         c)))
    (defun nl_json_read_copy (p start end out)
      (let* ((gap (ptr-read-u64 p 16))
             (skip (ptr-read-u64 p 24))
             (source (ptr-read-u64 p 64))
             (split (if (< gap end) gap end)))
        (seq
         (if (< start split)
             (seq (nl_gb_mcopy (+ source start) out (- split start))
                  (setq out (+ out (- split start)))
                  (setq start split))
           0)
         (if (< start end) (nl_gb_mcopy (+ source (+ skip start)) out (- end start)) 0))))
    (defun nl_json_read_error (p code)
      (seq (if (= (ptr-read-u64 p 40) 0) (ptr-write-u64 p 40 code) 0) 0))

    ;; The object workspace contains tagged Lisp words, including the small
    ;; fixnums that link active container frames. A poll can move the input
    ;; string's data. Reacquire its address before reading another token.
    (defun nl_json_read_source_address (p)
      (let* ((source (ptr-read-u64 (ptr-read-u64 p 0) 0)))
        (if (< (ptr-read-u64 p 104) 0) (nl_bi_strptr source)
          (+ (nl_json_source_data source) (ptr-read-u64 p 88)))))
    (defun nl_json_read_poll (p)
      (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0)
          (seq
           (wf_bytecode_poll)
           (ptr-write-u64 p 64 (nl_json_read_source_address p)))
        0))
    ;; Between tokens, once the cursor has passed the gap, the rest of the
    ;; input is contiguous again.  Describe it as such.  Cached keys name
    ;; positions before the gap, so the cache is dropped.
    (defun nl_json_read_rebase (p)
      (let* ((gap (ptr-read-u64 p 16)) (skip (ptr-read-u64 p 24)))
        (if (if (< gap (ptr-read-u64 p 8)) (< (ptr-read-u64 p 32) gap) 1) 0
          (seq
           (ptr-write-u64 p 112 gap)
           (ptr-write-u64 p 120 skip)
           (ptr-write-u64 p 16 (ptr-read-u64 p 8))
           (ptr-write-u64 p 24 0)
           (ptr-write-u64 p 64 (+ (ptr-read-u64 p 64) skip))
           (ptr-write-u64 p 88 (+ (ptr-read-u64 p 88) skip))
           (ptr-write-u64 (ptr-read-u64 p 0) 48 (vw-nil))))))
    (defun nl_json_read_slots (p)
      (+ (ptr-read-u64 (ptr-read-u64 p 0) 8) (vw-off vectorlike-only 8)))
    ;; Every word in the workspace is canonical, so the constructors below
    ;; can copy it as it is.
    (defun nl_json_read_push (p word)
      (let* ((roots (ptr-read-u64 p 0))
             (value (if (vw-is view word) (nl_word_canon word) word))
             (count (ptr-read-u64 p 48))
             (cap (ptr-read-u64 p 56)))
        (seq
         (if (= count cap)
             (let* ((next (if (= cap 0)
                              (if (< (ptr-read-u64 p 8) 128) 16 128)
                            (* cap 2)))
                    (old (nl_json_read_slots p)) (box (nl_alloc_vector next)))
               (seq (if (> count 0) (nl_gb_mcopy old (+ box 8) (* count 8)) 0)
                    (ptr-write-u64 roots 8 (vw-ref vectorlike box))
                    (ptr-write-u64 p 56 next)))
           0)
         (ptr-write-u64 (nl_json_read_slots p) (* count 8) value)
         (ptr-write-u64 p 48 (+ count 1)))))
    (defun nl_json_read_scratch (p used need)
      (let* ((roots (ptr-read-u64 p 0)) (cap (ptr-read-u64 p 72)))
        (if (<= need cap)
            (nl_bi_strptr (ptr-read-u64 roots 32))
          (let* ((room (if (= cap 0) 256 (* cap 2)))
                 (next (if (> need room) need room))
                 (text (nl_string_new 0 next 1)))
            (if (= text 0) (nl_json_read_error p 8)
              (let* ((out (nl_bi_strptr text)))
                (seq
                 (if (> used 0)
                     (nl_gb_mcopy (nl_bi_strptr (ptr-read-u64 roots 32)) out used) 0)
                 (ptr-write-u64 roots 32 text)
                 (ptr-write-u64 p 72 next)
                 out)))))))
    ;; Find the interesting bytes in a word. Borrows may mark additional
    ;; bytes after the first interesting byte, so use the lowest set bit.
    (defun nl_json_plain_mask (word)
      (logand -9187201950435737472
              (logior (logior word (- word 2314885530818453536))
                      (logior (- (logxor word 2459565876494606882) 72340172838076673)
                              (- (logxor word 6655295901103053916) 72340172838076673)))))
    (defun nl_json_first_marked_byte (mask)
      (let* ((bits mask) (off 0))
        (seq
         (if (= (logand bits 4294967295) 0)
             (seq (setq bits (shr bits 32)) (setq off 4)) 0)
         (if (= (logand bits 65535) 0)
             (seq (setq bits (shr bits 16)) (setq off (+ off 2))) 0)
         (if (= (logand bits 255) 0) (+ off 1) off))))
    (defun nl_json_read_plain_end (p start)
      (let* ((data (ptr-read-u64 p 64))
             (gap (ptr-read-u64 p 16)) (skip (ptr-read-u64 p 24))
             (limit (ptr-read-u64 p 8)) (i start) (go 1))
        (seq
         (while (and (< i limit) (= go 1))
           (let* ((before (< i gap))
                  (end (if (and (= before 1) (< gap limit)) gap limit))
                  (bytes (if (= before 1) data (+ data skip))))
             (seq
              (let* ((mask 0))
                (seq
                 (while (and (<= (+ i 8) end)
                             (seq (setq mask (nl_json_plain_mask (ptr-read-u64 bytes i))) (= mask 0)))
                   (setq i (+ i 8)))
                 (if (/= mask 0)
                     (seq (setq i (+ i (nl_json_first_marked_byte mask))) (setq go 0))
                   0)))
              (while (and (< i end) (= go 1))
                (let* ((c (ptr-read-u8 bytes i)))
                  (if (and (>= c 32) (< c 128) (/= c 34) (/= c 92))
                      (setq i (+ i 1))
                    (setq go 0)))))))
         i)))
    (defun nl_json_read_hex (p)
      (let* ((i 0) (value 0))
        (seq
         (while (and (< i 4) (= (ptr-read-u64 p 40) 0))
           (let* ((c (nl_json_read_required p)) (lc (logior c 32))
                  (digit (if (and (>= c 48) (<= c 57)) (- c 48)
                           (if (and (>= lc 97) (<= lc 102)) (- lc 87) -1))))
             (seq
              (if (< digit 0) (nl_json_read_error p 3)
                (setq value (+ (shl value 4) digit)))
              (setq i (+ i 1)))))
         value)))
    (defun nl_json_read_surrogate (p)
      (let* ((hi (nl_json_read_hex p)))
        (if (and (>= hi 55296) (< hi 56320))
            (if (/= (nl_json_read_required p) 92)
                (nl_json_read_error p 5)
              (if (/= (nl_json_read_required p) 117)
                  (nl_json_read_error p 5)
                (let* ((lo (nl_json_read_hex p)))
                  (if (and (>= lo 56320) (< lo 57344))
                      (+ 65536 (+ (shl (- hi 55296) 10) (- lo 56320)))
                    (nl_json_read_error p 5)))))
          (if (and (>= hi 56320) (< hi 57344))
              (nl_json_read_error p 5)
            hi))))
    (defun nl_json_read_escape (p)
      (let* ((c (nl_json_read_required p)))
        (cond
         ((or (= c 34) (= c 92) (= c 47)) c)
         ((= c 98) 8) ((= c 102) 12) ((= c 110) 10)
         ((= c 114) 13) ((= c 116) 9)
         ((= c 117) (nl_json_read_surrogate p))
         (t (nl_json_read_error p 3)))))
    (defun nl_json_read_cont_p (c)
      (and (>= c 128) (< c 192)))
    (defun nl_json_read_utf8 (p c)
      (let* ((b (nl_json_read_required p)))
        (if (or (= (nl_json_read_cont_p b) 0) (< c 194) (> c 247))
            (nl_json_read_error p 4)
          (if (< c 224)
              (+ (shl (logand c 31) 6) (- b 128))
            (let* ((d (nl_json_read_required p))
                   (extra (if (>= c 240) 1 0))
                   (e (if (= extra 1) (nl_json_read_required p) 128))
                   (code (+ (+ (shl (logand c (if (= extra 1) 7 15)) 12)
                               (shl (- b 128) 6))
                            (- d 128)))
                   (value (if (= extra 1) (+ (shl code 6) (- e 128)) code)))
              (if (or (= (nl_json_read_cont_p d) 0) (= (nl_json_read_cont_p e) 0)
                      (if (= extra 1) (or (< value 65536) (> value 1114111))
                        (or (< value 2048) (and (>= value 55296) (< value 57344)))))
                  (nl_json_read_error p 4)
                value))))))
    (defun nl_json_read_emit_char (out n c)
      (cond
       ((< c 128) (seq (ptr-write-u8 out n c) (+ n 1)))
       ((< c 2048)
        (seq (ptr-write-u8 out n (+ 192 (shr c 6)))
             (ptr-write-u8 out (+ n 1) (+ 128 (logand c 63))) (+ n 2)))
       ((< c 65536)
        (seq (ptr-write-u8 out n (+ 224 (shr c 12)))
             (ptr-write-u8 out (+ n 1) (+ 128 (logand (shr c 6) 63)))
             (ptr-write-u8 out (+ n 2) (+ 128 (logand c 63))) (+ n 3)))
       (t
        (seq (ptr-write-u8 out n (+ 240 (shr c 18)))
             (ptr-write-u8 out (+ n 1) (+ 128 (logand (shr c 12) 63)))
             (ptr-write-u8 out (+ n 2) (+ 128 (logand (shr c 6) 63)))
             (ptr-write-u8 out (+ n 3) (+ 128 (logand c 63))) (+ n 4)))))
    (defun nl_json_read_boot_obarray (p)
      (let* ((ob (wf_intern_default_obarray (ptr-read-u64 p 80))))
        (or (= ob (vw-exit)) (= ob (vw-decline)) (= (wf_obarray_init_p ob) 1)
            (and (= (nl_val_tag ob) 8) (> (nl_vector_length ob) 0)
                 (= (wf_obarray_init_p (nl_vector_slot_word ob 0)) 1)))))
    (defun nl_json_read_custom_obarray_p (ob)
      (or (/= (wf_obarray_table_w ob) 0)
          (and (= (nl_val_tag ob) 8) (> (nl_vector_length ob) 0)
               (let* ((head (nl_vector_slot_word ob 0)))
                 (or (= head 1) (/= (wf_obarray_table_w head) 0)
                     (= (wf_obarray_init_p head) 1))))))
    (defun nl_json_read_bad_obarray (p env ob)
      ;; lread.c restores the initial obarray before signaling this error.
      (let* ((initial (nl_env_lookup_val_w 'nelisp--initial-obarray env 0))
             (args (wf_bytecode_w_cons2 'obarray (wf_bytecode_w_cons2 initial (vw-nil)))))
        (seq
         (ptr-write-u64 (ptr-read-u64 p 0) 24 ob)
         (bf_set_w args env 0)
         (nl_json_read_error p -1)
         (nl_abi_fail (bf_wrong_type_named
                       (wf_word_view (ptr-read-u64 (ptr-read-u64 p 0) 24))
                       8104616148603069039 0 0 8) 0))))
    (defun nl_json_read_intern (p text)
      (let* ((data (nl_bi_strptr text))
             (n (nl_bi_strlen text))
             (env (ptr-read-u64 p 80)))
        (if (= (nl_json_read_boot_obarray p) 1)
            (if (= (nl_name_is_nil data n) 1) (vw-nil)
              (if (= (nl_name_is_t data n) 1) (vw-t)
                (let* ((old (bf_intern_find_w data n)))
                  (if (/= old (vw-nil)) old
                    (nl_alloc_symbol_named_w data n (wf_word_view text) 0)))))
          ;; GNU intern_c_multibyte respects the current obarray but does
          ;; not perform the reader's symbol-shorthand translation.
          (let* ((ob (wf_intern_default_obarray env)))
            (if (= (nl_json_read_custom_obarray_p ob) 0)
                (nl_json_read_bad_obarray p env ob)
              (let* ((result (wf_intern_ob_raw_w (wf_bytecode_w_cons2 text (vw-nil)) env)))
                (seq
                 (if (= result 0) (nl_json_read_error p -1) 0)
                 (ptr-write-u64 p 64 (nl_json_read_source_address p))
                 result)))))))
    (defun nl_json_read_copy_name (p start end used colon out)
      (seq
       (if (= colon 1) (ptr-write-u8 out 0 58) 0)
       (if (< used 0) (nl_json_read_copy p start end (+ out colon))
         (nl_gb_mcopy (nl_bi_strptr (ptr-read-u64 (ptr-read-u64 p 0) 32))
                      (+ out colon) used))))
    (defun nl_json_read_find_name (data size)
      (cond
       ((= (nl_name_is_nil data size) 1) (vw-nil))
       ((= (nl_name_is_t data size) 1) (vw-t))
       (t (let* ((symbol (bf_intern_find_w data size)))
            (if (= symbol (vw-nil)) 0 symbol)))))
    (defun nl_json_read_find_key (p start end used colon bytes n)
      (if (/= bytes 0) (nl_json_read_find_name bytes n)
        ;; A split key or a plist prefix needs bytes contiguous for intern.
        ;; Most keys fit on the stack. Only a new name needs a Lisp string.
        (let* ((out (if (<= n 128) (frame-alloc-or-heap 128) (alloc-bytes n 1))))
          (seq (nl_json_read_copy_name p start end used colon out)
               (nl_json_read_find_name out n)))))
    ;; Keys repeat.  A cache for this one parse, held in the root frame, maps
    ;; the source bytes of a key to its symbol, or for hash tables to its hash
    ;; code: 64 rows of [source start, length, symbol or hash, next, child].
    ;; NEXT is the row of the key that followed this one in its object, CHILD
    ;; the first key inside its value, both as tagged byte offsets.  They only
    ;; predict: a row is used after its text was compared with the source.
    ;; Row 64 has no key and stands for the outside of the outermost object.
    ;; No Lisp runs during a parse, so the obarray cannot change.  Rows are
    ;; made for the initial obarray only, and only for keys that lie wholly
    ;; before the gap.  A small input does not repay the allocation, so the
    ;; first keys do without.
    (defun nl_json_read_cache_make (p)
      (let* ((v (vw-ref vectorlike (nl_alloc_vector 325))))
        (seq (ptr-write-u64 (ptr-read-u64 p 0) 48 v) v)))

    (defun nl_json_read_cache_match (p entry start n)
      (let* ((data (ptr-read-u64 p 64))
             (a (+ data (vw-fixnum-sar (ptr-read-u64 entry 0))))
             (b (+ data start))
             (i 0) (ok 1))
        (seq
         (while (and (= ok 1) (< i n))
           (if (<= (+ i 8) n)
               (if (= (ptr-read-u64 a i) (ptr-read-u64 b i))
                   (setq i (+ i 8))
                 (setq ok 0))
             (if (= (ptr-read-u8 a i) (ptr-read-u8 b i))
                 (setq i (+ i 1))
               (setq ok 0))))
         ok)))
    (defun nl_json_read_string_finish (p start end used nchars mode)
      ;; A repeated key of at most eight contiguous bytes is one masked word
      ;; compare, without further calls.
      (if (if (= mode 0) 1
            (if (< used 0)
                (if (<= end (ptr-read-u64 p 16))
                    (if (<= (+ start 8) (ptr-read-u64 p 16))
                        (if (<= (+ start 8) (ptr-read-u64 p 8))
                            (if (< (ptr-read-u64 p 144) 8)
                                (seq (ptr-write-u64 p 144 (+ (ptr-read-u64 p 144) 1)) 1)
                              0)
                          1)
                      1)
                  1)
              1))
          (nl_json_read_string_make p start end used nchars mode)
        (let* ((n (- end start))
               (data (ptr-read-u64 p 64))
               (mask (if (< n 8) (- (shl 1 (* n 8)) 1) -1))
               (word (logand (ptr-read-u64 data start) mask))
               (held (ptr-read-u64 (ptr-read-u64 p 0) 48))
               (cache (if (= held (vw-nil)) (nl_json_read_cache_make p) held))
               (entry (+ (+ cache (vw-off vectorlike-only 8))
                         (* (logand (+ (shr (* word 2654435761) 24) n) 63) 40))))
          (if (if (= (ptr-read-u64 entry 8) (vw-fixnum-shl n))
                  (if (<= n 8)
                      (= (logand (ptr-read-u64 data (vw-fixnum-sar (ptr-read-u64 entry 0))) mask)
                         word)
                    (= (nl_json_read_cache_match p entry start n) 1))
                0)
              (ptr-read-u64 entry 16)
            (let* ((symbol (nl_json_read_string_make p start end used nchars mode)))
              (seq
               (if (and (/= symbol 0) (= (ptr-read-u64 p 40) 0)
                        (= (nl_json_read_boot_obarray p) 1))
                   (seq (ptr-write-u64 entry 0 (vw-fixnum-shl start))
                        (ptr-write-u64 entry 8 (vw-fixnum-shl n))
                        (wf_dirty_escape)
                        (ptr-write-u64 entry 16 symbol))
                 0)
               symbol))))))
    (defun nl_json_read_string_make (p start end used nchars mode)
      (let* ((roots (ptr-read-u64 p 0))
             (colon (if (= mode 2) 1 0))
             (n (+ (if (< used 0) (- end start) used) colon))
             (direct (and (< used 0) (= colon 0)
                          (or (<= end (ptr-read-u64 p 16))
                              (>= start (ptr-read-u64 p 16)))))
             (bytes (if (= direct 1)
                        (+ (ptr-read-u64 p 64) (+ start (if (< start (ptr-read-u64 p 16))
                                                         0 (ptr-read-u64 p 24))))
                      (if (and (>= used 0) (= colon 0))
                          (nl_bi_strptr (ptr-read-u64 roots 32)) 0)))
             (old (if (and (/= mode 0) (= (nl_json_read_boot_obarray p) 1))
                      (nl_json_read_find_key p start end used colon bytes n)
                    0)))
        (if (/= old 0) old
          (let* ((text (nl_string_new 0 n 0)))
            (if (= text 0) (nl_json_read_error p 8)
              (let* ((data (nl_bi_strptr text)))
                (seq
                 (ptr-write-u64 (vw-addr string text) 0 (+ nchars colon))
                 (if (/= bytes 0) (nl_gb_mcopy bytes data n)
                   (nl_json_read_copy_name p start end used colon data))
                 (if (= mode 0) text (nl_json_read_intern p text)))))))))
    (defun nl_json_read_plain_string (p start end)
      (let* ((gap (ptr-read-u64 p 16)) (n (- end start))
             (text (nl_string_new 0 n 0)))
        (if (= text 0) (nl_json_read_error p 8)
          (let* ((out (ptr-read-u64 (vw-addr string text) 24)))
            (seq
             (if (or (<= end gap) (>= start gap))
                 (nl_gb_mcopy (+ (ptr-read-u64 p 64)
                                 (+ start (if (< start gap) 0 (ptr-read-u64 p 24))))
                              out n)
               (nl_json_read_copy p start end out))
             text)))))
    (defun nl_json_read_string (p mode)
      (let* ((start (ptr-read-u64 p 32))
             (mask (if (and (<= (+ start 8) (ptr-read-u64 p 8))
                            (<= (+ start 8) (ptr-read-u64 p 16)))
                       (nl_json_plain_mask (ptr-read-u64 (ptr-read-u64 p 64) start))
                     0))
             (end (if (= mask 0) (nl_json_read_plain_end p start)
                    (+ start (nl_json_first_marked_byte mask)))))
        (seq
         (ptr-write-u64 p 32 end)
         (if (= (nl_json_read_peek p) 34)
             (seq (ptr-write-u64 p 32 (+ end 1))
                  (if (= mode 0) (nl_json_read_plain_string p start end)
                    (nl_json_read_string_finish p start end -1 (- end start) mode)))
           (let* ((value (if (< start (ptr-read-u64 p 16))
                             (nl_json_read_string_decode p start mode) 0)))
             (if (= value 0) (nl_json_read_string_complex p mode start end) value))))))
    ;; Decode a string with escapes or non-ASCII characters that ends in the
    ;; same contiguous source into the scratch workspace, in one pass.  The
    ;; loop contains no call.  0 with the cursor unchanged means that the
    ;; general decoder must read the string, which includes every error.
    (defun nl_json_read_string_fresh (from n chars)
      ;; A string of the N bytes at FROM, which has at least eight more, cut
      ;; from the current block of `nl_string_new' as that function does it,
      ;; or 0.  Only for a caller which knows that no other thread runs.
      (let* ((st (data-addr nl_strings_state))
             (d (ptr-read-u64 st 8)) (e (ptr-read-u64 st 24)))
        (if (or (> n 1024) (or (= d 0) (= e 0))) 0
          (let* ((word (ptr-read-u64 e 8))
                 (size (logand (+ (if (< n 7) 16 (+ n 9)) 7) -8)))
            (if (> (+ word size) (+ e 8192)) 0
              (seq
               (ptr-write-u64 st 8 (ptr-read-u64 d 0))
               (ptr-write-u64 st 136 d)
               (ptr-write-u64 st 88 (+ (ptr-read-u64 st 88) (+ size 32)))
               (ptr-write-u64 (data-addr nl_gc_until) 0
                              (- (ptr-read-u64 (data-addr nl_gc_until) 0) (+ size 32)))
               (ptr-write-u64 e 8 (+ word size))
               (ptr-write-u64 word 0 d)
               (setq word (+ word 8))
               (ptr-write-u64 d 0 chars)
               (ptr-write-u64 d 8 n)
               (ptr-write-u64 d 16 0)
               (ptr-write-u64 d 24 word)
               (while (>= n 8)
                 (seq (ptr-write-u64 word 0 (ptr-read-u64 from 0))
                      (setq word (+ word 8)) (setq from (+ from 8)) (setq n (- n 8))))
               ;; The mask also writes the final NUL.
               (ptr-write-u64 word 0 (logand (ptr-read-u64 from 0) (- (shl 1 (* n 8)) 1)))
               (vw-ref string d)))))))

    (defun nl_json_read_string_decode (p start mode)
      (let* ((data (ptr-read-u64 p 64))
             (lim (if (< (ptr-read-u64 p 16) (ptr-read-u64 p 8))
                      (ptr-read-u64 p 16) (ptr-read-u64 p 8)))
             (i start) (n 0) (chars 0) (state 0) (out 0) (cap 0)
             (c 0) (w 0) (k 0) (u 0) (d 0) (j 0) (s 0) (o 0) (e 0))
        (seq
         (while (= state 0)
           (seq
            (setq out (nl_json_read_scratch p n (+ n 16)))
            (setq cap (- (ptr-read-u64 p 72) 16))
            (if (= out 0) (setq state 3) 0)
            ;; The common characters.  S and O are the read and write
            ;; addresses; seven variables, so all of them have a register.
            ;; E is the last S for which every access below is inside both
            ;; texts (no character is longer than its source), 0 to leave
            ;; the character at S to the general step, -1 for the end quote.
            (if (= out 0) 0
              (seq
               (setq s (+ data i)) (setq o (+ out n))
               (setq e (+ data (- lim 12)))
               (if (> e (+ s (- cap n))) (setq e (+ s (- cap n))) 0)
               (while (<= s e)
                 (seq
                  (setq w (ptr-read-u64 s 0))
                  (setq c (logand w 255))
                  (cond
                   ;; Two characters of three bytes.
                   ((if (>= c 224)
                        (if (= (logand w 211934905417968) 141291010687200)
                                   (seq
                                    (setq u (logand w 137690619919))
                                    (if (or (= (logand u 8207) 0) (= (logand u 8207) 8205)
                                            (= (shr u 24) 0) (= (shr u 24) 8205))
                                        0 1))
                                 0) 0)
                    (seq (ptr-write-u64 o 0 w)
                         (setq s (+ s 6)) (setq o (+ o 6)) (setq chars (+ chars 2))))
                   ((>= c 128)
                    (seq
                     (ptr-write-u32 o 0 (logand w 4294967295))
                     ;; The length of a well formed character, else 0.
                     (setq c (if (= (logand w 12632304) 8421600)
                                 (seq (setq u (logand w 8207))
                                      (if (or (= u 0) (= u 8205)) 0 3))
                               (if (= (logand w 49376) 32960)
                                   (if (>= c 194) 2 0)
                                 (if (= (logand w 3233857784) 2155905264)
                                     (seq (setq u (+ (shl (logand w 7) 2) (logand (shr w 12) 3)))
                                          (if (and (> u 0) (<= u 16)) 4 0))
                                   0))))
                     (if (= c 0) (setq e 0)
                       (seq (setq s (+ s c)) (setq o (+ o c)) (setq chars (+ chars 1))))))
                   ((= c 92)
                    (seq
                     (setq c (logand (shr w 8) 255))
                     (if (= c 117)
                         (seq
                          ;; Four hexadecimal digits at once.
                          (setq w (logand (shr w 16) 4294967295))
                          (setq u (logior w 538976288))
                          (if (and (= (logand w 2155905152) 0)
                                   (= (logand (logior (logxor (+ w 1347440720) (+ w 1179010630))
                                                      (logxor (+ u 522133279) (+ u 421075225)))
                                              2155905152)
                                      2155905152))
                              (seq
                               (setq w (+ (logand w 252645135) (* 9 (logand (shr w 6) 16843009))))
                               (setq w (logior (shl w 4) (shr w 8)))
                               (setq c (logior (shl (logand w 255) 8) (logand (shr w 16) 255)))
                               (if (= (logand c 63488) 55296) (setq e 0)
                                 (seq
                                  (setq s (+ s 6)) (setq chars (+ chars 1))
                                  (if (< c 128)
                                      (seq (ptr-write-u8 o 0 c) (setq o (+ o 1)))
                                    (if (< c 2048)
                                        (seq (ptr-write-u8 o 0 (+ 192 (shr c 6)))
                                             (ptr-write-u8 o 1 (+ 128 (logand c 63)))
                                             (setq o (+ o 2)))
                                      (seq (ptr-write-u8 o 0 (+ 224 (shr c 12)))
                                           (ptr-write-u8 o 1 (+ 128 (logand (shr c 6) 63)))
                                           (ptr-write-u8 o 2 (+ 128 (logand c 63)))
                                           (setq o (+ o 3))))))))
                            (setq e 0)))
                       (seq
                        (setq c (if (= c 110) 10
                                  (if (if (= c 34) 1 (if (= c 92) 1 (= c 47))) c
                                    (if (= c 116) 9 (if (= c 114) 13
                                      (if (= c 98) 8 (if (= c 102) 12 -1)))))))
                        (if (< c 0) (setq e 0)
                          (seq (ptr-write-u8 o 0 c) (setq s (+ s 2)) (setq o (+ o 1))
                               (setq chars (+ chars 1))))))))
                   ((= c 34) (setq e -1))
                   ((< c 32) (setq e 0))
                   (t
                    (seq
                     (ptr-write-u64 o 0 w)
                     (setq u (logand -9187201950435737472
                                     (logior (logior w (- w 2314885530818453536))
                                             (logior (- (logxor w 2459565876494606882) 72340172838076673)
                                                     (- (logxor w 6655295901103053916) 72340172838076673)))))
                     (setq c 8)
                     (if (= u 0) 0
                       (seq
                        (setq c 0)
                        (if (= (logand u 4294967295) 0) (seq (setq u (shr u 32)) (setq c 4)) 0)
                        (if (= (logand u 65535) 0) (seq (setq u (shr u 16)) (setq c (+ c 2))) 0)
                        (if (= (logand u 255) 0) (setq c (+ c 1)) 0)))
                     (setq s (+ s c)) (setq o (+ o c)) (setq chars (+ chars c)))))))
               (setq i (- s data)) (setq n (- o out))
               (if (= e -1) (setq state 2) 0)))
            ;; One general step: near the end of the text, a surrogate pair,
            ;; or an error.
            (if (and (= state 0) (<= n cap))
              (seq
               ;; Copy the plain bytes up to the next interesting one, C.
               (if (<= (+ i 8) lim)
                   (seq
                    (setq w (ptr-read-u64 data i))
                    (ptr-write-u64 out n w)
                    (setq u (logand -9187201950435737472
                                    (logior (logior w (- w 2314885530818453536))
                                            (logior (- (logxor w 2459565876494606882) 72340172838076673)
                                                    (- (logxor w 6655295901103053916) 72340172838076673)))))
                    (setq k 8) (setq c -1)
                    (if (/= u 0)
                        (seq
                         (setq k 0)
                         (if (= (logand u 4294967295) 0)
                             (seq (setq u (shr u 32)) (setq k 4)) 0)
                         (if (= (logand u 65535) 0)
                             (seq (setq u (shr u 16)) (setq k (+ k 2))) 0)
                         (if (= (logand u 255) 0) (setq k (+ k 1)) 0)
                         (setq c (ptr-read-u8 data (+ i k))))
                      0))
                 (seq
                  (setq k 0)
                  (setq c (if (< i lim) (ptr-read-u8 data i) 0))
                  (if (and (>= c 32) (< c 128) (/= c 34) (/= c 92))
                      (seq (ptr-write-u8 out n c) (setq k 1) (setq c -1)) 0)))
               (setq i (+ i k)) (setq n (+ n k)) (setq chars (+ chars k))
               (cond
                ((< c 0) 0)
                ((= c 34) (setq state 2))
                ((= c 92)
                 (seq
                  (setq d (if (< (+ i 1) lim) (ptr-read-u8 data (+ i 1)) 0))
                  (setq k 2)
                  (setq u (cond
                           ((or (= d 34) (= d 92) (= d 47)) d)
                           ((= d 110) 10) ((= d 116) 9) ((= d 114) 13)
                           ((= d 98) 8) ((= d 102) 12) (t -1)))
                  (if (= d 117)
                      (seq
                       ;; K counts the bytes read, J the digits of one unit,
                       ;; W is a pending high surrogate.
                       (setq u 0) (setq j 0) (setq w 0)
                       (while (< j 4)
                         (seq
                          (setq c (if (< (+ i k) lim) (ptr-read-u8 data (+ i k)) 0))
                          (setq d (logior c 32))
                          (setq c (if (and (>= c 48) (<= c 57)) (- c 48)
                                    (if (and (>= d 97) (<= d 102)) (- d 87) -1)))
                          (setq k (+ k 1)) (setq j (+ j 1))
                          (if (< c 0) (seq (setq u -1) (setq j 9))
                            (setq u (+ (shl u 4) c)))
                          (if (= j 4)
                              (if (= w 0)
                                  (if (= (logand u 63488) 55296)
                                      (if (and (< u 56320) (<= (+ i 12) lim)
                                               (= (ptr-read-u8 data (+ i 6)) 92)
                                               (= (ptr-read-u8 data (+ i 7)) 117))
                                          (seq (setq w u) (setq u 0) (setq j 0) (setq k 8))
                                        (setq u -1))
                                    0)
                                (setq u (if (= (logand u 64512) 56320)
                                            (+ 65536 (+ (shl (- w 55296) 10) (- u 56320)))
                                          -1)))
                            0))))
                    0)
                  (if (< u 0) (setq state 3)
                    (seq
                     (setq i (+ i k)) (setq chars (+ chars 1))
                     (cond
                      ((< u 128) (seq (ptr-write-u8 out n u) (setq n (+ n 1))))
                      ((< u 2048)
                       (seq (ptr-write-u8 out n (+ 192 (shr u 6)))
                            (ptr-write-u8 out (+ n 1) (+ 128 (logand u 63)))
                            (setq n (+ n 2))))
                      ((< u 65536)
                       (seq (ptr-write-u8 out n (+ 224 (shr u 12)))
                            (ptr-write-u8 out (+ n 1) (+ 128 (logand (shr u 6) 63)))
                            (ptr-write-u8 out (+ n 2) (+ 128 (logand u 63)))
                            (setq n (+ n 3))))
                      (t
                       (seq (ptr-write-u8 out n (+ 240 (shr u 18)))
                            (ptr-write-u8 out (+ n 1) (+ 128 (logand (shr u 12) 63)))
                            (ptr-write-u8 out (+ n 2) (+ 128 (logand (shr u 6) 63)))
                            (ptr-write-u8 out (+ n 3) (+ 128 (logand u 63)))
                            (setq n (+ n 4)))))))))
                ((< c 128) (setq state 3))
                (t
                 ;; A run of well formed characters of two to four bytes.
                 (while (and (>= c 128) (<= n cap))
                   (seq
                    (setq k 0)
                    (if (<= (+ i 4) lim)
                        (seq
                         (setq w (ptr-read-u32 data i))
                         (setq d (logand (shr w 8) 255))
                         (if (= (logand w 12632064) 8421376)
                             (if (< c 240)
                                 (if (< c 224) 0
                                   (if (if (= c 224) (< d 160) (if (= c 237) (>= d 160) 0)) 0
                                     (setq k 3)))
                               (if (and (< c 245) (= (logand (shr w 24) 192) 128))
                                   (if (if (= c 240) (< d 144) (if (= c 244) (>= d 144) 0)) 0
                                     (setq k 4))
                                 0))
                           0)
                         (if (and (>= c 194) (< c 224) (= (logand d 192) 128)) (setq k 2) 0))
                      0)
                    (if (= k 0) (seq (setq state 3) (setq c 0))
                      (seq
                       (ptr-write-u32 out n w)
                       (setq i (+ i k)) (setq n (+ n k)) (setq chars (+ chars 1))
                       (setq c (if (< i lim) (ptr-read-u8 data i) 0)))))))))) ))
         (if (/= state 2) 0
           (seq
            (ptr-write-u64 p 32 (+ i 1))
            (setq u 0)
            (if (= mode 3)
                (seq (setq u (nl_json_read_string_fresh (nl_bi_strptr (ptr-read-u64 (ptr-read-u64 p 0) 32))
                                                        n chars))
                     (setq mode 0))
              0)
            (if (/= u 0) u (nl_json_read_string_finish p start i n chars mode)))))))
    ;; Three-byte characters without range restrictions (E1-EC, EE, EF)
    ;; in contiguous source; anything else returns to the general loop.
    (defun nl_json_read_utf8_run (p)
      (let* ((data (ptr-read-u64 p 64))
             (pos (ptr-read-u64 p 32))
             (limit (ptr-read-u64 p 8))
             (gap (ptr-read-u64 p 16))
             (end (if (< gap limit) (if (< pos gap) gap limit) limit))
             (base (if (< pos gap) data (+ data (ptr-read-u64 p 24))))
             (n 0) (go 1))
        (seq
         (while (and (= go 1) (<= (+ pos 4) end))
           (let* ((w (ptr-read-u32 base pos))
                  (lead (logand w 255)))
             (if (and (= (logand w 12632064) 8421376)
                      (> lead 224) (< lead 240) (/= lead 237))
                 (seq (setq pos (+ pos 3)) (setq n (+ n 1)))
               (setq go 0))))
         (ptr-write-u64 p 32 pos)
         n)))
    (defun nl_json_read_string_complex (p mode start prefix_end)
      (let* ((end prefix_end) (count (- prefix_end start)) (used -1) (done 0))
        (seq
         (while (and (= done 0) (= (ptr-read-u64 p 40) 0))
           (let* ((a (ptr-read-u64 p 32))
                  (b (nl_json_read_plain_end p a))
                  (len (- b a)))
             (seq
              (setq count (+ count len))
              (if (and (>= used 0) (> len 0))
                  (let* ((out (nl_json_read_scratch p used (+ used len))))
                    (if (/= out 0)
                        (seq (nl_json_read_copy p a b (+ out used))
                             (setq used (+ used len))) 0))
                0)
              (ptr-write-u64 p 32 b)
              (let* ((c (nl_json_read_required p)))
                (cond
                 ((= c 34) (seq (setq end b) (setq done 1)))
                 ((= c 92)
                  (let* ((value (nl_json_read_escape p))
                         (prefix (if (< used 0) (- b start) used))
                         (out (nl_json_read_scratch p (if (< used 0) 0 used) (+ prefix 4))))
                    (if (and (/= out 0) (= (ptr-read-u64 p 40) 0))
                        (seq
                         (if (< used 0) (nl_json_read_copy p start b out) 0)
                         (setq used (nl_json_read_emit_char out prefix value))
                         (setq count (+ count 1)))
                      0)))
                 ((>= c 128)
                  (seq
                   (nl_json_read_utf8 p c)
                   (setq count (+ count 1))
                   (if (= (ptr-read-u64 p 40) 0)
                       (setq count (+ count (nl_json_read_utf8_run p)))
                     0)
                   (if (and (>= used 0) (= (ptr-read-u64 p 40) 0))
                       (let* ((finish (ptr-read-u64 p 32))
                              (out (nl_json_read_scratch p used (+ used (- finish b)))))
                         (if (/= out 0)
                             (seq (nl_json_read_copy p b finish (+ out used))
                                  (setq used (+ used (- finish b)))) 0))
                     0)))
                 (t (nl_json_read_error p 2)))))))
         (if (= (ptr-read-u64 p 40) 0)
             (nl_json_read_string_finish p start end used count mode)
           0))))
    (defun nl_json_read_digit_p (c)
      (< (logand (- c 48) 255) 10))
    (defun nl_json_read_digits (p)
      (let* ((c (nl_json_read_required p)))
        (if (= (nl_json_read_digit_p c) 0)
            (seq (nl_json_read_error p 2) -1)
          (seq
           (setq c (nl_json_read_peek p))
           (while (= (nl_json_read_digit_p c) 1)
             (seq (ptr-write-u64 p 32 (+ (ptr-read-u64 p 32) 1))
                  (setq c (nl_json_read_peek p))))
           c))))
    (defun nl_json_read_float (p bytes n)
      (let* ((result (frame-alloc-or-heap 32)))
        (if (= (extern-call nl_str_to_float bytes n result) 1)
            (let* ((bits (ptr-read-u64 result 8)))
              (if (= (logand (shr bits 52) 2047) 2047)
                  (nl_json_read_error p 6)
                (nl_float_object bits)))
          (nl_json_read_error p 9))))
    (defun nl_json_read_at (p i)
      (nl_json_byte (ptr-read-u64 p 64) i (ptr-read-u64 p 8)
                    (ptr-read-u64 p 16) (ptr-read-u64 p 24)))
    ;; Retain 800 significant decimal digits plus a sticky digit. Every
    ;; exact binary64 midpoint has fewer significant decimal digits, so
    ;; this preserves the side of every rounding boundary. Normalize the
    ;; exponent before calling the bounded binary64 converter.
    (defun nl_json_read_big_float (p start end)
      (let* ((out (frame-alloc-or-heap 848)) (i start)
             (sign 0) (n 0) (c 0) (digits 0) (before 0)
             (leading 0) (started 0) (dot 0) (sticky 0)
             (exp 0) (negative 0))
        (seq
         (if (= (nl_json_read_at p i) 45)
             (seq (ptr-write-u8 out 0 45) (setq sign 1) (setq i (+ i 1))) 0)
         (setq c (nl_json_read_at p i))
         (while (and (< i end) (/= c 69) (/= c 101))
           (seq
            (if (= c 46) (setq dot 1)
              (seq
               (if (= dot 0) (setq before (+ before 1)) 0)
               (setq digits (+ digits 1))
               (if (and (= started 0) (= c 48))
                   (setq leading (+ leading 1))
                 (seq
                  (setq started 1)
                  (if (< n 800)
                      (seq (ptr-write-u8 out (+ n sign) c) (setq n (+ n 1)))
                    (if (/= c 48) (setq sticky 1) 0))))))
            (setq i (+ i 1))
            (setq c (nl_json_read_at p i))))
         (if (= started 0)
             (seq (ptr-write-u8 out sign 48) (setq n 1))
           (seq
            (if (= sticky 1) (seq (ptr-write-u8 out (+ n sign) 49) (setq n (+ n 1))) 0)
            (if (< i end)
                (let* ((cap (+ digits 4096)))
                  (seq
                   (setq i (+ i 1))
                   (setq c (nl_json_read_at p i))
                   (if (or (= c 43) (= c 45))
                       (seq (setq negative (if (= c 45) 1 0)) (setq i (+ i 1))) 0)
                   (while (and (< i end) (< exp cap))
                     (seq (setq exp (+ (* exp 10) (- (nl_json_read_at p i) 48)))
                          (setq i (+ i 1))))
                   (if (> exp cap) (setq exp cap) 0)
                   (if (= negative 1) (setq exp (- 0 exp)) 0)))
              0)
            (setq exp (+ exp (- (- before leading) n)))))
         (setq i (+ n sign))
         (ptr-write-u8 out i 101)
         (setq i (+ i 1))
         (if (< exp 0)
             (seq (ptr-write-u8 out i 45) (setq i (+ i 1)) (setq exp (- 0 exp))) 0)
         (m5_declead exp out i)
         (nl_json_read_float p out (+ i (m5_idigits exp))))))
    ;; A validated float with at most 18 significant digits goes straight to
    ;; the Eisel-Lemire entry; leading zeros are not significant.  Result 0
    ;; with no error pending means the exact general parser must decide.
    (defun nl_json_read_fast_float (p start end)
      (let* ((data (ptr-read-u64 p 64)) (limit (ptr-read-u64 p 8))
             (gap (ptr-read-u64 p 16)) (skip (ptr-read-u64 p 24))
             (i start) (neg 0) (mant 0) (sig 0) (net 0) (dot 0)
             (exp 0) (eneg 0) (go 1) (c 0))
        (seq
         (if (= (nl_json_byte data i limit gap skip) 45)
             (seq (setq neg 1) (setq i (+ i 1))) 0)
         (while (and (< i end) (= go 1))
           (seq
            (setq c (nl_json_byte data i limit gap skip))
            (setq i (+ i 1))
            (if (and (>= c 48) (<= c 57))
                (if (or (< sig 18) (and (= mant 0) (= c 48)))
                    (seq
                     (setq mant (+ (* mant 10) (- c 48)))
                     (if (/= mant 0) (setq sig (+ sig 1)) 0)
                     (if (= dot 1) (setq net (- net 1)) 0))
                  (seq (setq go 0) (setq sig 19)))
              (if (= c 46) (setq dot 1)
                (seq
                 (setq c (nl_json_byte data i limit gap skip))
                 (if (or (= c 43) (= c 45))
                     (seq (setq eneg (if (= c 45) 1 0)) (setq i (+ i 1))) 0)
                 (while (< i end)
                   (seq
                    (if (< exp 100000)
                        (setq exp (+ (* exp 10) (- (nl_json_byte data i limit gap skip) 48)))
                      0)
                    (setq i (+ i 1)))))))))
         (if (> sig 18) 0
           (let* ((result (frame-alloc-or-heap 32)))
             (if (= (extern-call nlf_fast mant (+ net (if (= eneg 1) (- 0 exp) exp))
                                 neg result)
                    1)
                 (let* ((bits (ptr-read-u64 result 8)))
                   (if (= (logand (shr bits 52) 2047) 2047)
                       (nl_json_read_error p 6)
                     (nl_float_object bits)))
               0))))))
    (defun nl_json_read_number_fast (p start floatp)
      (let* ((value (if (= floatp 1)
                        (nl_json_read_fast_float p start (ptr-read-u64 p 32))
                      0)))
        (if (and (= value 0) (= (ptr-read-u64 p 40) 0))
            (nl_json_read_number_slow p start floatp)
          value)))
    (defun nl_json_read_number_slow (p start floatp)
      (let* ((end (ptr-read-u64 p 32))
             (n (- end start)))
        (if (and (= floatp 1) (> n 2048)) (nl_json_read_big_float p start end)
          (let* ((bytes (nl_json_read_scratch p 0 n)))
            (if (= bytes 0) 0
              (seq
               (nl_json_read_copy p start end bytes)
               (if (= floatp 1) (nl_json_read_float p bytes n)
                 (let* ((view (frame-alloc-or-heap 32)))
                   (seq (ptr-write-u64 view 0 5)
                        (ptr-write-u64 view 8 n)
                        (ptr-write-u64 view 16 bytes)
                        (ptr-write-u64 view 24 n)
                        (nl_read_int_or_bignum_w view 0))))))))))
    ;; One pass over a plain number in contiguous source: an integer of at
    ;; most 18 digits, or a float with at most 18 digits and a three digit
    ;; exponent.  Result 0 means nothing was consumed and the general parser
    ;; must decide (including every syntax error).
    (defun nl_json_read_number_quick (p first)
      (let* ((pos (ptr-read-u64 p 32))
             (limit (ptr-read-u64 p 8))
             (gap (ptr-read-u64 p 16))
             (end (if (< gap limit) gap limit))
             (data (ptr-read-u64 p 64))
             (neg (if (= first 45) 1 0))
             (c first) (mant 0) (digits 0) (net 0) (floatp 0)
             (exp 0) (eneg 0) (edigits 0) (ok 1))
        (if (> (+ pos 40) end) 0
          (seq
           (if (= neg 1)
               (seq (setq c (ptr-read-u8 data pos)) (setq pos (+ pos 1)))
             0)
           (if (< (logand (- c 48) 255) 10)
               (seq
                (setq mant (- c 48))
                (setq digits 1)
                (setq c (ptr-read-u8 data pos))
                (if (= mant 0)
                    (if (< (logand (- c 48) 255) 10) (setq ok 0) 0)
                  (while (and (< (logand (- c 48) 255) 10) (< digits 18))
                    (seq (setq mant (+ (* mant 10) (- c 48)))
                         (setq digits (+ digits 1))
                         (setq pos (+ pos 1))
                         (setq c (ptr-read-u8 data pos))))))
             (setq ok 0))
           (if (and (= ok 1) (= c 46))
               (seq
                (setq floatp 1)
                (setq pos (+ pos 1))
                (setq c (ptr-read-u8 data pos))
                (if (< (logand (- c 48) 255) 10) 0 (setq ok 0))
                (while (and (< (logand (- c 48) 255) 10) (< digits 18))
                  (seq (setq mant (+ (* mant 10) (- c 48)))
                       (setq digits (+ digits 1))
                       (setq net (- net 1))
                       (setq pos (+ pos 1))
                       (setq c (ptr-read-u8 data pos)))))
             0)
           (if (and (= ok 1) (or (= c 101) (= c 69)))
               (seq
                (setq floatp 1)
                (setq pos (+ pos 1))
                (setq c (ptr-read-u8 data pos))
                (if (or (= c 43) (= c 45))
                    (seq (setq eneg (if (= c 45) 1 0))
                         (setq pos (+ pos 1))
                         (setq c (ptr-read-u8 data pos)))
                  0)
                (while (and (< (logand (- c 48) 255) 10) (< edigits 4))
                  (seq (setq exp (+ (* exp 10) (- c 48)))
                       (setq edigits (+ edigits 1))
                       (setq pos (+ pos 1))
                       (setq c (ptr-read-u8 data pos))))
                (if (or (= edigits 0) (= edigits 4)) (setq ok 0) 0))
             0)
           ;; A further digit means the digit bound was reached.
           (if (or (= ok 0) (< (logand (- c 48) 255) 10)) 0
             (if (= floatp 0)
                 (seq (ptr-write-u64 p 32 pos)
                      (vw-fixnum-shl (if (= neg 1) (- 0 mant) mant)))
               (let* ((result (frame-alloc-or-heap 32)))
                 (if (= (extern-call nlf_fast mant
                                     (+ net (if (= eneg 1) (- 0 exp) exp))
                                     neg result)
                        1)
                     (let* ((bits (ptr-read-u64 result 8)))
                       (if (= (logand (shr bits 52) 2047) 2047) 0
                         (seq (ptr-write-u64 p 32 pos)
                              (nl_float_object bits))))
                   0))))))))
    (defun nl_json_read_number (p first)
      (let* ((pos (ptr-read-u64 p 32)) (start (- pos 1))
             (data (ptr-read-u64 p 64)) (limit (ptr-read-u64 p 8))
             (gap (ptr-read-u64 p 16)) (skip (ptr-read-u64 p 24))
             (neg (if (= first 45) 1 0))
             (c (if (= neg 1) (nl_json_byte data pos limit gap skip) first))
             (value (- c 48)) (big 0) (floatp 0))
        (seq
         (if (and (= neg 1) (>= c 0)) (setq pos (+ pos 1)) 0)
         (if (= (nl_json_read_digit_p c) 0)
             (seq (ptr-write-u64 p 32 pos)
                  (nl_json_read_error p (if (< c 0) 1 2)))
           (seq
            (setq c (nl_json_byte data pos limit gap skip))
            (if (/= value 0)
                (while (= (nl_json_read_digit_p c) 1)
                  (seq
                   (if (and (= big 0) (< value 230584300921369395))
                       (setq value (+ (* value 10) (- c 48)))
                     (setq big 1))
                   (setq pos (+ pos 1))
                   (setq c (nl_json_byte data pos limit gap skip))))
              0)
            (ptr-write-u64 p 32 pos)
            (if (= c 46)
                (seq (nl_json_read_take p) (setq floatp 1) (setq c (nl_json_read_digits p)))
              0)
            (if (or (= c 101) (= c 69))
                (seq
                 (nl_json_read_take p)
                 (setq floatp 1)
                 (setq c (nl_json_read_peek p))
                 (if (or (= c 43) (= c 45)) (nl_json_read_take p) 0)
                 (nl_json_read_digits p))
              0)
            (if (/= (ptr-read-u64 p 40) 0) 0
              (if (or (= big 1) (= floatp 1)) (nl_json_read_number_fast p start floatp)
                (vw-fixnum-shl (if (= neg 1) (- 0 value) value)))))))))
    (defun nl_json_read_literal (p text n value)
      (let* ((i 0) (ok 1))
        (seq
         (while (and (< i n) (= ok 1))
           (if (= (nl_json_read_take p) (logand (shr text (* i 8)) 255))
               (setq i (+ i 1))
             (setq ok 0)))
         (if (= ok 0) (nl_json_read_error p 2)
           (let* ((c (nl_json_read_peek p)) (lower (logior c 32)))
             (if (or (= c 45) (= (nl_json_read_digit_p c) 1)
                     (and (>= lower 97) (<= lower 122)))
                 (seq (nl_json_read_take p) (nl_json_read_error p 2))
               value))))))
    ;; Consume a literal tail of N bytes held in contiguous source and
    ;; followed by a delimiter.  0 leaves the cursor for the general test.
    (defun nl_json_read_word (p text n)
      (let* ((pos (ptr-read-u64 p 32))
             (stop (+ pos n))
             (data (ptr-read-u64 p 64)))
        (if (if (< stop (ptr-read-u64 p 8)) (if (< stop (ptr-read-u64 p 16)) 0 1) 1)
            0
          (if (/= (logand (ptr-read-u32 data pos) (- (shl 1 (* n 8)) 1)) text) 0
            (let* ((c (ptr-read-u8 data stop)))
              (if (or (= c 44) (= c 125) (= c 93) (= c 32) (= c 10))
                  (seq (ptr-write-u64 p 32 stop) 1)
                0))))))
    ;; The token scan leaves each float of at most 53 bits and a power of ten
    ;; that a double holds as a cell with its decimal digits, and links the
    ;; cells: previous cell in bits 0-47 of the kind word, exponent + 64 in
    ;; bits 48-55, sign in bit 56.  One correctly rounded operation finishes
    ;; each (Clinger).  Nothing can collect between the two steps.
    (defun nl_json_read_floats (chain)
      (let* ((cell chain) (last 1000) (power 0))
        (while (/= cell 0)
          (let* ((link (ptr-read-u64 cell 0))
                 (digits (ptr-read-u64 cell 8))
                 (net (- (logand (shr link 48) 255) 64)))
            (seq
             (if (= net last) 0
               (seq (setq last net)
                    (setq power (nl_stf_pow10hi (if (< net 0) (- 0 net) net)))))
             (ptr-write-u64
              cell 8
              (logior (shl (logand (shr link 56) 1) 63)
                      (if (< net 0)
                          (f64-bits (f64-div (i64-to-f64 digits) (bits-to-f64 power)))
                        (f64-bits (f64-mul (i64-to-f64 digits) (bits-to-f64 power))))))
             (ptr-write-u64 cell 0 3)
             (setq cell (logand link 281474976710655)))))))
    ;; A scanned float outside that range, or 0 for the general parser.
    (defun nl_json_read_scanned_float (digits net neg)
      (let* ((result (frame-alloc-or-heap 32)))
        (if (= (extern-call nlf_fast digits net neg result) 1)
            (let* ((bits (ptr-read-u64 result 8)))
              (if (= (logand (shr bits 52) 2047) 2047) 0
                (nl_float_object bits)))
          0)))
    (defun nl_json_read_atom (p c)
      (cond
       ((= c 34) (nl_json_read_string p 0))
       ((or (= c 45) (< (logand (- c 48) 255) 10))
        (let* ((value (nl_json_read_number_quick p c)))
          (if (= value 0) (nl_json_read_number p c) value)))
       ((= c 116)
        (if (= (nl_json_read_word p 6649202 3) 1) (vw-t)
          (nl_json_read_literal p 6649202 3 7)))
       ((= c 102)
        (let* ((value (nl_vector_slot_word (ptr-read-u64 (ptr-read-u64 p 0) 16) 3)))
          (if (= (nl_json_read_word p 1702063201 4) 1) value
            (nl_json_read_literal p 1702063201 4 value))))
       ((= c 110)
        (let* ((value (nl_vector_slot_word (ptr-read-u64 (ptr-read-u64 p 0) 16) 2)))
          (if (= (nl_json_read_word p 7105653 3) 1) value
            (nl_json_read_literal p 7105653 3 value))))
       (t (nl_json_read_error p 2))))

    ;; Frame kinds: array vector, array list, hash table, alist, plist.
    (defun nl_json_read_table_marker (p)
      (let* ((roots (ptr-read-u64 p 0))
             (marker (ptr-read-u64 roots 40)))
        (if (/= marker (vw-nil)) marker
          (let* ((fresh (nl_ht_marker_sym_w 0)))
            (seq (ptr-write-u64 roots 40 fresh) fresh)))))
    ;; Write the block header of a vector carved from a larger reservation
    ;; and return its backing address.  HDR starts BT bytes of zeroed memory.
    (defun nl_json_read_carve (hdr bt n)
      (seq (ptr-write-u64 hdr 0 bt)
           (ptr-write-u64 (+ hdr 8) 0 (+ 8 (* n 256)))
           (+ hdr 8)))
    (defun nl_json_read_table_make (p capacity equal)
      ;; These vectors are private until construction returns. Write all
      ;; metadata slots once. Only unpublished spare pairs need a nil fill.
      ;; A small table takes its blocks from one reservation: they are
      ;; ordinary contiguous blocks (BT, mark 0, zeroed payload), so the
      ;; collector sees what six separate allocations would have produced.
      ;; A vector of N slots is a block of 16+8N bytes.  No safepoint runs
      ;; before the headers are written.  The checked and diagnostic
      ;; allocators keep separate allocations.
      (let* ((buckets (nl_ht_index_size capacity))
             (bt-pairs (+ 16 (* capacity 16)))
             (bt-side (if (= capacity 0) 0 (+ 16 (* capacity 8))))
             (bt-index (+ 16 (* buckets 8)))
             (total (+ 136 (+ bt-pairs (+ (* 2 bt-side) (+ bt-index 32)))))
             (raw (if (> total 472) 0
                    (if (= (heap-read-u64 (data-addr nl_alloc_check) 0) 0)
                        (if (= (heap-read-u64 (data-addr nl_alloc_diag) 0) 0)
                            (alloc-bytes (- total 8) 8)
                          0)
                      0)))
             (hdr (- raw 8))
             ;; The last block takes whatever the allocator's block has left.
             (bt-obj (if (= raw 0) 0
                       (- (logand (heap-read-u64 hdr 0) 4294967288) (- total 32))))
             (meta (if (= raw 0) (nl_alloc_vector_uninit 15)
                     (nl_json_read_carve hdr 136 15)))
             (pairs (if (= raw 0) (nl_alloc_vector_uninit (* capacity 2))
                      (nl_json_read_carve (+ hdr 136) bt-pairs (* capacity 2))))
             (empty (nl_alloc_vector 0))
             (hashes (if (= capacity 0) empty
                       (if (= raw 0) (nl_alloc_vector_uninit capacity)
                         (nl_json_read_carve (+ hdr (+ 136 bt-pairs)) bt-side capacity))))
             (next (if (= capacity 0) empty
                     (if (= raw 0) (nl_alloc_vector_uninit capacity)
                       (nl_json_read_carve (+ hdr (+ 136 (+ bt-pairs bt-side)))
                                           bt-side capacity))))
             (index (if (= raw 0) (nl_alloc_vector_uninit buckets)
                      (nl_json_read_carve (+ hdr (- total (+ bt-index 32)))
                                          bt-index buckets)))
             (obj (if (= raw 0) (nl_alloc_vector_uninit 2)
                    (nl_json_read_carve (+ hdr (- total 32)) bt-obj 2)))
             (i 0))
        (seq
         ;; The same consing charge `nl_alloc_vector_uninit' makes per vector.
         (if (= raw 0) 0
           (ptr-write-u64 (data-addr nl_gc_policy) 40
                          (+ (heap-read-u64 (data-addr nl_gc_policy) 40)
                             (- total (if (= capacity 0) 32 48)))))
         (while (< i buckets)
           (seq (ptr-write-u64 index (+ 8 (* i 8)) -3)
                (setq i (+ i 1))))
         (setq i 0)
         (while (< i capacity)
           (seq (ptr-write-u64 hashes (+ 8 (* i 8)) -3)
                (ptr-write-u64 next (+ 8 (* i 8))
                               (if (< (+ i 1) capacity) (vw-fixnum-shl (+ i 1)) -3))
                (setq i (+ i 1))))
         (ptr-write-u64 meta 8 (nl_json_read_table_marker p))
         (ptr-write-u64 meta 16 1)
         (ptr-write-u64 meta 24 equal)
         (ptr-write-u64 meta 32 (vw-fixnum-shl capacity))
         (ptr-write-u64 meta 40 (vw-nil))
         (ptr-write-u64 meta 48 -403)
         (ptr-write-u64 meta 56 (vw-fixnum-shl (heap-read-u64 268436376 0)))
         (ptr-write-u64 meta 64 (vw-fixnum-shl meta))
         (ptr-write-u64 meta 72 (vw-nil))
         (ptr-write-u64 meta 80 (vw-nil))
         (ptr-write-u64 meta 88 1)
         (ptr-write-u64 meta 96 (vw-ref vectorlike pairs))
         (ptr-write-u64 meta 104 (vw-ref vectorlike hashes))
         (ptr-write-u64 meta 112 (if (= capacity 0) -3 1))
         (ptr-write-u64 meta 120 (vw-ref vectorlike next))
         (ptr-write-u64 obj 0 278)
         (ptr-write-u64 obj 8 (vw-ref vectorlike meta))
         (ptr-write-u64 obj 16 (vw-ref vectorlike index))
         (vw-ref vectorlike obj))))
    ;; The table is fresh and already has its final size, so fill its pairs,
    ;; hashes, chains and index here as `puthash' on each pair in turn would:
    ;; entries in order of first appearance, the last value of a key wins.
    ;; The N workspace words at OFF are triples of key, hash code and value.
    (defun nl_json_read_table (p off n equal)
      (let* ((capacity (/ n 3))
             (table (nl_json_read_table_make p capacity equal))
             (meta (vw-addr vectorlike-only (ptr-read-u64 (vw-addr vectorlike-only table) 8)))
             (index (ptr-read-u64 (vw-addr vectorlike-only table) 16))
             (buckets (sar (ptr-read-u64 (vw-addr vectorlike-only index) 0) 8))
             (pairs (+ (ptr-read-u64 meta 96) (vw-off vectorlike-only 8)))
             (hashes (+ (ptr-read-u64 meta 104) (vw-off vectorlike-only 8)))
             (next (+ (ptr-read-u64 meta 120) (vw-off vectorlike-only 8)))
             (slots (+ (nl_json_read_slots p) (* off 8)))
             (i 0) (used 0))
        (seq
         (while (< i n)
           (let* ((key (ptr-read-u64 slots (* i 8)))
                  (hash (vw-fixnum-sar (ptr-read-u64 slots (* (+ i 1) 8))))
                  (value (ptr-read-u64 slots (* (+ i 2) 8)))
                  (bucket (* 8 (nl_ht_hash_index hash buckets)))
                  (head (ptr-read-u64 (+ index (vw-off vectorlike-only 8)) bucket))
                  (j (vw-fixnum-sar head))
                  (found -1))
             (seq
              (while (and (>= j 0) (< found 0))
                (if (and (= hash (vw-fixnum-sar (ptr-read-u64 hashes (* 8 j))))
                         (= (nl_ht_key_match key (ptr-read-u64 pairs (* 16 j)) 0) 1))
                    (setq found j)
                  (setq j (vw-fixnum-sar (ptr-read-u64 next (* 8 j))))))
              (if (< found 0)
                  (seq (nl_val_clone_into key (+ pairs (* used 16)))
                       (nl_val_clone_into value (+ pairs (+ 8 (* used 16))))
                       (ptr-write-u64 hashes (* 8 used) (vw-fixnum hash))
                       (ptr-write-u64 next (* 8 used) head)
                       (ptr-write-u64 (+ index (vw-off vectorlike-only 8)) bucket (vw-fixnum used))
                       (setq used (+ used 1)))
                (nl_val_clone_into value (+ pairs (+ 8 (* found 16)))))
              (setq i (+ i 3)))))
         (ptr-write-u64 meta 16 (vw-fixnum used))
         (ptr-write-u64 meta 112 (if (< used capacity) (vw-fixnum used) -3))
         (nl_alloc_vector_fill pairs (* used 2) (* capacity 2))
         table)))
    ;; Objects of at most 15 members: one or two reservations hold all blocks
    ;; of the table, and one loop fills it.  0 leaves an unpublished table
    ;; behind and means that the general constructor must decide; it does so
    ;; for equal hash codes, thus for every duplicate key.
    ;; The first reservation holds metadata, pairs and table object, the
    ;; second hashes, chains and index.  See `nl_json_read_table_make'.
    (defun nl_json_read_table_small (p slots n equal)
      (let* ((capacity (if (> n 45) 0 (shr (* n 11) 5))))
        (if (if (= capacity 0) 1
              (if (> capacity 15) 1
                (if (/= (heap-read-u64 (data-addr nl_alloc_check) 0) 0) 1
                  (/= (heap-read-u64 (data-addr nl_alloc_diag) 0) 0))))
            0
          (let* ((marker (nl_json_read_table_marker p))
                 (buckets (if (< capacity 4) (if (< capacity 2) 2 4)
                            (if (< capacity 8) 8 16)))
                 (size1 (+ 184 (shl capacity 4)))
                 (size2 (+ 48 (+ (shl capacity 4) (shl buckets 3))))
                 (single (<= (+ size1 size2) 472))
                 (raw (alloc-bytes (- (if (= single 1) (+ size1 size2) size1) 8) 8))
                 (meta raw)
                 (extra (- (logand (ptr-read-u64 raw -8) 4294967288)
                           (if (= single 1) (+ size1 size2) size1)))
                 (hashes (if (= single 1) (+ raw size1) (alloc-bytes (- size2 8) 8)))
                 (extra2 (if (= single 1) extra
                           (- (logand (ptr-read-u64 hashes -8) 4294967288) size2)))
                 (pairs (+ raw 136))
                 (obj (+ pairs (+ 16 (shl capacity 4))))
                 (next (+ hashes (+ 16 (shl capacity 3))))
                 (index (+ next (+ 16 (shl capacity 3)))))
            (seq
             (if (> raw (ptr-read-u64 p 128)) (nl_json_read_warm p raw) 0)
             (ptr-write-u64 (data-addr nl_gc_policy) 40
                            (+ (heap-read-u64 (data-addr nl_gc_policy) 40)
                               (- (+ size1 size2) 48)))
             (ptr-write-u64 meta 8 marker)
             (nl_json_read_table_fill slots capacity buckets equal
                                      meta pairs hashes next index obj
                                      (if (= single 1) 0 extra) extra2))))))
    (defun nl_json_read_table_fill
        (slots capacity buckets equal meta pairs hashes next index obj extra extra2)
      (let* ((i 0) (at 0) (w 0) (j 0) (head 0) (from slots) (to (+ pairs 8)) (bad 0))
        (seq
         (ptr-write-u64 meta -8 136)
         (ptr-write-u64 meta 0 3848)
         (ptr-write-u64 pairs -8 (+ 16 (shl capacity 4)))
         (ptr-write-u64 pairs 0 (+ 8 (shl capacity 9)))
         (ptr-write-u64 obj -8 (+ 32 extra))
         (ptr-write-u64 hashes -8 (+ 16 (shl capacity 3)))
         (ptr-write-u64 hashes 0 (+ 8 (shl capacity 8)))
         (ptr-write-u64 next -8 (+ 16 (shl capacity 3)))
         (ptr-write-u64 next 0 (+ 8 (shl capacity 8)))
         (ptr-write-u64 index -8 (+ 16 (+ (shl buckets 3) extra2)))
         (ptr-write-u64 index 0 (+ 8 (shl buckets 8)))
         (while (< i buckets)
           (seq (setq i (+ i 1)) (ptr-write-u64 index (* i 8) -3)))
         (setq i 0)
         (while (< i capacity)
           (seq
            (setq w (ptr-read-u64 from 8))
            ;; `nl_ht_hash_index' of a hash code from its tagged word.
            (setq at (+ index (+ 8 (* 8 (shr (* (logand (* (vw-fixnum-shr w) 2654435769) 4294967295) buckets) 32)))))
            (setq head (ptr-read-u64 at 0))
            (setq j (vw-fixnum-sar head))
            (while (>= j 0)
              (if (= (ptr-read-u64 hashes (+ 8 (* 8 j))) w)
                  (seq (setq bad 1) (setq j -1))
                (setq j (vw-fixnum-sar (ptr-read-u64 next (+ 8 (* 8 j)))))))
            (ptr-write-u64 to 0 (ptr-read-u64 from 0))
            (ptr-write-u64 to 8 (ptr-read-u64 from 16))
            (setq from (+ from 24))
            (setq to (+ to 16))
            (ptr-write-u64 hashes (+ 8 (* i 8)) w)
            (ptr-write-u64 next (+ 8 (* i 8)) head)
            (ptr-write-u64 at 0 (vw-fixnum i))
            (setq i (+ i 1))))
         (ptr-write-u64 meta 16 (vw-fixnum-shl capacity))
         (ptr-write-u64 meta 24 equal)
         (ptr-write-u64 meta 32 (vw-fixnum-shl capacity))
         (ptr-write-u64 meta 40 (vw-nil))
         (ptr-write-u64 meta 48 -403)
         (ptr-write-u64 meta 56 (vw-fixnum-shl (heap-read-u64 268436376 0)))
         (ptr-write-u64 meta 64 (vw-fixnum-shl meta))
         (ptr-write-u64 meta 72 (vw-nil))
         (ptr-write-u64 meta 80 (vw-nil))
         (ptr-write-u64 meta 88 1)
         (ptr-write-u64 meta 96 (vw-ref vectorlike pairs))
         (ptr-write-u64 meta 104 (vw-ref vectorlike hashes))
         (ptr-write-u64 meta 112 -3)
         (ptr-write-u64 meta 120 (vw-ref vectorlike next))
         (ptr-write-u64 obj 0 278)
         (ptr-write-u64 obj 8 (vw-ref vectorlike meta))
         (ptr-write-u64 obj 16 (vw-ref vectorlike index))
         (if (= bad 1) 0 (vw-ref vectorlike obj)))))
    ;; RAW, the block just reserved, lies past the memory this parse has
    ;; prepared.  When it was cut from the end of the current chunk, map the
    ;; pages behind it in one request instead of by one fault each.  The step
    ;; doubles with the memory used, so a small parse requests nothing and a
    ;; large one at most as much again as it uses.
    (defun nl_json_read_warm (p raw)
      (let* ((chunk (heap-read-u64 268436168 0))
             (base (if (= chunk 0) 0 (heap-read-u64 chunk 0)))
             (used (if (= chunk 0) 0 (heap-read-u64 (nl_chunk_cursor_addr chunk) 0)))
             (end (if (= chunk 0) 0 (+ base (heap-read-u64 chunk 8))))
             (step (ptr-read-u64 p 136))
             (from (logand (+ raw 4095) -4096)))
        (if (or (< raw base) (> raw (+ base used)) (< (+ raw 1024) (+ base used)))
            ;; The block came from a free list.
            (ptr-write-u64 p 128 4611686018427387904)
          (seq
           (ptr-write-u64 p 128 (+ raw (if (= step 0) 8192 step)))
           (ptr-write-u64 p 136 (if (= step 0) 16384
                                  (if (< step 524288) (* step 2) step)))
           (if (= step 0) 0
             (if (< (+ from step) end) (nl_os_prefault from step) 0))))))
    ;; Link the N conses of one list or alist in a single carved run, or in
    ;; the first N free cells.  0 means that neither exists.
    (defun nl_json_read_link_free (slots n kind)
      (let* ((st (data-addr nl_typed_alloc))
             (first (if (= (heap-read-u64 st 80) 1) 0
                      (if (= (heap-read-u64 268435624 0) 1) 0 (heap-read-u64 st 0))))
             (cell first) (i 0) (value 0))
        (if (<= first 0) 0
          (seq
           (while (and (< i n) (> cell 0))
             (seq (setq cell (ptr-read-u64 cell 8)) (setq i (+ i 1))))
           (if (< i n) 0
             (seq
              (ptr-write-u64 st 0 cell)
              (ptr-write-u64 (data-addr nl_gc_until) 0
                             (- (heap-read-u64 (data-addr nl_gc_until) 0) (* n 16)))
              (ptr-write-u64 st 88 (+ (heap-read-u64 st 88) n))
              (setq i 0)
              (setq cell first)
              (while (< i n)
                (seq
                 (if (= kind 3)
                     (seq
                      (setq value (ptr-read-u64 cell 8))
                      (ptr-write-u64 cell 0 (vw-ref cons value))
                      (setq i (+ i 2))
                      (ptr-write-u64 cell 8 (if (< i n) (vw-ref cons (ptr-read-u64 value 8)) (vw-nil)))
                      (setq cell value)
                      (setq value (ptr-read-u64 cell 8))
                      (ptr-write-u64 cell 0 (ptr-read-u64 slots (- (* i 8) 16)))
                      (ptr-write-u64 cell 8 (ptr-read-u64 slots (- (* i 8) 8))))
                   (seq
                    (setq value (ptr-read-u64 cell 8))
                    (ptr-write-u64 cell 0 (ptr-read-u64 slots (* i 8)))
                    (setq i (+ i 1))
                    (ptr-write-u64 cell 8 (if (< i n) (vw-ref cons value) (vw-nil)))))
                 (setq cell value)))
              (vw-ref cons first)))))))
    (defun nl_json_read_link_run (slots n kind)
      (let* ((i 0) (run (nl_cons_alloc_run n)))
        (seq
         (if (= run 0) (nl_json_read_link_free slots n kind)
           (seq
            (setq i 0)
            (if (= kind 3)
                (while (< i n)
                  (let* ((cell (+ run (* i 16))))
                    (seq
                     (ptr-write-u64 cell 0 (vw-ref cons cell 16))
                     (ptr-write-u64 cell 8 (if (< (+ i 2) n) (vw-ref cons cell 32) (vw-nil)))
                     (ptr-write-u64 cell 16 (ptr-read-u64 slots (* i 8)))
                     (ptr-write-u64 cell 24 (ptr-read-u64 slots (* (+ i 1) 8)))
                     (setq i (+ i 2)))))
              (while (< i n)
                (let* ((cell (+ run (* i 16))))
                  (seq
                   (ptr-write-u64 cell 0 (ptr-read-u64 slots (* i 8)))
                   (ptr-write-u64 cell 8 (if (< (+ i 1) n) (vw-ref cons cell 16) (vw-nil)))
                   (setq i (+ i 1))))))
            (vw-ref cons run))))))
    (defun nl_json_read_close (p slots off n kind equal)
      (let* ((i (+ off n)) (value (vw-nil)))
        (cond
         ((= kind 0)
          (let* ((vec (if (= n 0) (nl_alloc_vector 0) (nl_alloc_vector_uninit n))))
            (seq
             (if (> n 0) (nl_gb_mcopy (+ slots (* off 8)) (+ vec 8) (* n 8)) 0)
             (vw-ref vectorlike vec))))
         ((= kind 2)
          (let* ((table (nl_json_read_table_small p (+ slots (* off 8)) n equal)))
            (if (/= table 0) table (nl_json_read_table p off n equal))))
         (t
          (seq
           (if (> n 0)
               (let* ((head (nl_json_read_link_run (+ slots (* off 8)) n kind)))
                 (if (= head 0) 0 (seq (setq value head) (setq i off))))
             0)
           (while (> i off)
             (seq
              (setq i (- i 1))
              (let* ((element (ptr-read-u64 slots (* i 8))))
                (seq
                 (if (= kind 3)
                     (seq (setq i (- i 1))
                          (setq element (wf_bytecode_w_cons2 (ptr-read-u64 slots (* i 8)) element)))
                   0)
                 (setq value (wf_bytecode_w_cons2 element value))))))
           value)))))
    (defun nl_json_read_stop (kind)
      (if (< kind 2) 93 125))
    (defun nl_json_read_value (p opts equal)
      (let* ((roots (ptr-read-u64 p 0))
             (object (nl_vector_slot_word opts 0)) (array (nl_vector_slot_word opts 1))
             (object_kind (if (= (sexp-name-eq object "alist") 1) 3
                            (if (= (sexp-name-eq object "plist") 1) 4 2)))
             (array_kind (if (= (sexp-name-eq array "list") 1) 1 0))
             (frame -1) (kind 0) (depth 0) (phase 0) (done 0)
             (vfalse (ptr-read-u64 roots 56))
             (vnull (ptr-read-u64 roots 64))
             (data 0) (pos 0) (lim 0) (slots 0) (count 0) (cap 0) (cache 0)
             (c 0) (q 0) (start 0) (e 0) (n 0) (word 0) (entry 0)
             (old 0) (i 0) (same 0) (neg 0) (m 0) (digits 0) (d 0) (nk 0) (tail 0)
             (fresh 0) (fast 0) (charge 0) (chain 0) (net 0) (hash 0)
             ;; Row of the current key, and offset of the word that predicts
             ;; the next one.
             (owner 2560) (hint 2592) (tables 0))
        (seq
         (while (and (= done 0) (= (ptr-read-u64 p 40) 0))
           (let* ((value 0))
             (seq
              (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0)
                  (seq
                   (if (= fresh 1)
                       (seq (ptr-write-u64 p 32 pos) (ptr-write-u64 p 48 count) (setq fresh 0)) 0)
                   (nl_json_read_poll p))
                0)
              ;; Token scan.  The loop below contains no call, so the compiler
              ;; keeps its most used variables in registers (Doc 224 CG3).  It
              ;; consumes only well formed tokens: white space, commas,
              ;; container openings, literals, integers, floats of at most 18
              ;; digits, cached keys, and plain strings.  Strings and floats
              ;; are cut from the current blocks of `nl_string_new' and
              ;; `nl_float_alloc' as those functions do it; when a block is
              ;; exhausted the general step calls them.  Anything else ends
              ;; the loop with the cursor at the start of the token, and the
              ;; general step below handles it, including every error.
              (setq c -1)
              (if (>= frame 0)
                  (seq
                   (if (= fresh 0)
                       (seq
                        (nl_json_read_rebase p)
                        (setq data (ptr-read-u64 p 64))
                        (setq pos (ptr-read-u64 p 32))
                        (setq lim (ptr-read-u64 p 8))
                        (if (< (ptr-read-u64 p 16) lim) (setq lim (ptr-read-u64 p 16)) 0)
                        (setq slots (nl_json_read_slots p))
                        (setq count (ptr-read-u64 p 48))
                        (setq cap (ptr-read-u64 p 56))
                        (setq cache (ptr-read-u64 roots 48))
                        (setq cache (if (= cache (vw-nil)) 0 (+ cache (vw-off vectorlike-only 8 cache))))
                        ;; The blocks have a single writer only while no other
                        ;; thread runs and typed cells are enabled.
                        (setq fast
                              (if (= (heap-read-u64 (data-addr nl_thread_registry) 0) 0)
                                  (if (= (heap-read-u64 (data-addr nl_thread_parallel_ctx) 16) 0)
                                      (if (= (heap-read-u64 268435624 0) 1) 0
                                        (if (= (heap-read-u64 (data-addr nl_typed_alloc) 80) 1) 0 1))
                                    0)
                                0))
                        (setq fresh 1))
                     0)
                   (setq c 0)
                   ;; A negative C ends the loop: -1 general step, -2 end of
                   ;; the container at POS, -3 float scanned up to Q,
                   ;; -4 string value at START that needs decoding.
                   (while (>= c 0)
                     (seq
                      (setq c (if (< pos lim) (ptr-read-u8 data pos) 0))
                      (cond
                       ((<= c 32)
                        (if (or (= c 32) (= c 10) (= c 9) (= c 13))
                            (setq pos (+ pos 1))
                          (setq c -1)))
                       ((= phase 2)
                        (if (= c 44)
                            (seq (setq pos (+ pos 1))
                                 (setq phase (if (< kind 2) 0 1)))
                          (setq c (if (= c (if (< kind 2) 93 125)) -2 -1))))
                       ((>= (+ count 1) cap) (setq c -1))
                       ((= c 34)
                        (seq
                         (setq start (+ pos 1)) (setq q 0) (setq old 0) (setq hash 0)
                         (setq entry (if (if (= phase 1) (/= cache 0) 0)
                                         (ptr-read-u64 cache hint) (vw-nil)))
                         ;; The predicted key: N bytes and the closing quote
                         ;; are equal to those of its row, and a colon follows.
                         (if (= entry (vw-nil)) 0
                           (seq
                            (setq entry (+ cache (vw-fixnum-sar entry)))
                            (setq n (vw-fixnum-sar (ptr-read-u64 entry 8)))
                            (setq word (+ data start))
                            (if (> (+ start (+ n 8)) lim) 0
                              (seq
                               (setq d (+ data (vw-fixnum-sar (ptr-read-u64 entry 0))))
                               (if (< n 8)
                                   (setq i (shl (logxor (ptr-read-u64 d 0) (ptr-read-u64 word 0))
                                                (* 8 (- 7 n))))
                                 (seq
                                  (setq i 0)
                                  (while (> (- n i) 7)
                                    (if (= (ptr-read-u64 d i) (ptr-read-u64 word i))
                                        (setq i (+ i 8))
                                      (setq i 1073741824)))
                                  (setq i (if (> i n) 1
                                            (- (ptr-read-u64 d (- n 7)) (ptr-read-u64 word (- n 7)))))))
                               (if (= i 0)
                                   (if (= (ptr-read-u8 word (+ n 1)) 58)
                                       (setq q (+ start (+ n 1))) 0)
                                 0)))))
                         ;; A value that starts with an escape or beyond ASCII
                         ;; needs no search for the first such character.
                         (if (if (/= q 0) 1
                               (if (= phase 0)
                                   (if (< start lim)
                                       (seq (setq c (ptr-read-u8 data start))
                                            (if (= c 92) 1 (>= c 128)))
                                     0)
                                 0))
                             0
                           (seq
                            (setq e start)
                            (while (and (= q 0) (<= (+ e 8) lim))
                              (seq
                               (setq word (ptr-read-u64 data e))
                               (setq q
                                     (logand -9187201950435737472
                                             (logior (logior word (- word 2314885530818453536))
                                                     (logior (- (logxor word 2459565876494606882) 72340172838076673)
                                                             (- (logxor word 6655295901103053916) 72340172838076673)))))
                               (if (= q 0) (setq e (+ e 8)) 0)))
                            (setq entry 0)
                            (if (/= q 0)
                                (seq
                                 (if (= (logand q 4294967295) 0)
                                     (seq (setq q (shr q 32)) (setq e (+ e 4))) 0)
                                 (if (= (logand q 65535) 0)
                                     (seq (setq q (shr q 16)) (setq e (+ e 2))) 0)
                                 (if (= (logand q 255) 0) (setq e (+ e 1)) 0)
                                 (setq n (- e start))
                                 (setq q (if (= (ptr-read-u8 data e) 34) e 0))
                                 ;; A key: Q is its colon, or 0.
                                 (if (if (= phase 1) (/= q 0) 0)
                                     (seq
                                      (setq q (+ e 1))
                                      (while (and (< q lim)
                                                  (seq (setq c (ptr-read-u8 data q))
                                                       (or (= c 32) (= c 10) (= c 9) (= c 13))))
                                        (setq q (+ q 1)))
                                      (if (if (< q lim) (= c 58) 0) 0 (setq q 0))
                                      ;; The row of this key, or 0.
                                      (if (if (= q 0) 1 (= cache 0)) 0
                                        (seq
                                         (setq word (logand (ptr-read-u64 data start)
                                                            (if (< n 8) (- (shl 1 (* n 8)) 1) -1)))
                                         (setq entry (+ cache (* (logand (+ (shr (* word 2654435761) 24) n) 63) 40)))
                                         (setq same (if (= (ptr-read-u64 entry 8) (vw-fixnum-shl n)) 1 0))
                                         (if (= same 1)
                                             (seq
                                              (setq d (+ data (vw-fixnum-sar (ptr-read-u64 entry 0))))
                                              (setq i 0)
                                              (if (<= n 8)
                                                  (if (= (logand (ptr-read-u64 d 0)
                                                                 (if (< n 8) (- (shl 1 (* n 8)) 1) -1))
                                                         word)
                                                      0 (setq same 0))
                                                (seq
                                                 (while (and (= same 1) (< (+ i 8) n))
                                                   (if (= (ptr-read-u64 d i) (ptr-read-u64 (+ data start) i))
                                                       (setq i (+ i 8))
                                                     (setq same 0)))
                                                 (if (= (ptr-read-u64 d (- n 8)) (ptr-read-u64 data (- e 8)))
                                                     0 (setq same 0)))))
                                           0)
                                         (if (= same 1) 0
                                           (if (or (> kind 2) (> n 128)) (setq entry 0)
                                             ;; Take the row over for a table key.
                                             (seq (ptr-write-u64 entry 0 (vw-fixnum-shl start))
                                                  (ptr-write-u64 entry 8 (vw-fixnum-shl n))
                                                  (ptr-write-u64 entry 16 3)
                                                  (ptr-write-u64 entry 24 (vw-nil))
                                                  (ptr-write-u64 entry 32 (vw-nil)))))
                                         (if (= entry 0) 0
                                           (ptr-write-u64 cache hint (vw-fixnum-shl (- entry cache)))))))
                                   0))
                              0)))
                         ;; The word for the workspace, OLD, or 0.
                         (cond
                          ((= q 0) 0)
                          ((if (= phase 1) (> kind 2) 0)
                           (if (= entry 0) 0 (setq old (ptr-read-u64 entry 16))))
                          ((if (= fast 1) (<= n (if (= phase 1) 128 1024)) 0)
                           ;; A new string: header D from the free list, data
                           ;; from the current block E.
                           (seq
                            (setq d (ptr-read-u64 (data-addr nl_strings_state) 8))
                            (setq e (ptr-read-u64 (data-addr nl_strings_state) 24))
                            (if (or (= d 0) (= e 0)) 0
                              (seq
                               (setq word (ptr-read-u64 e 8))
                               (setq i (logand (+ (if (< n 7) 16 (+ n 9)) 7) -8))
                               (if (> (+ word i) (+ e 8192)) 0
                                 (seq
                                  ;; The hash code of a table key comes from its
                                  ;; row, or from its bytes as in
                                  ;; `nl_ht_hash_words'.
                                  (if (= phase 1)
                                      (seq
                                       (setq hash (if (= entry 0) (vw-nil) (ptr-read-u64 entry 16)))
                                       (if (/= hash 3) 0
                                         (seq
                                          (setq hash 2166136261)
                                          (setq m n)
                                          (setq same (+ data start))
                                          (while (>= m 8)
                                            (seq
                                             (setq net (ptr-read-u64 same 0))
                                             (setq hash (logand (+ (* hash 33) (logxor net (shr net 32))) 2147483647))
                                             (setq same (+ same 8))
                                             (setq m (- m 8))))
                                          (if (= m 0) 0
                                            (seq
                                             (setq net (ptr-read-u64 same 0))
                                             (while (> m 0)
                                               (seq (setq hash (+ (* hash 33) (logand net 255)))
                                                    (setq net (shr net 8))
                                                    (setq m (- m 1))))
                                             (setq hash (logand hash 2147483647))))
                                          (setq hash (vw-fixnum-shl hash))
                                          (if (= entry 0) 0 (ptr-write-u64 entry 16 hash)))))
                                    0)
                                  (ptr-write-u64 (data-addr nl_strings_state) 8 (ptr-read-u64 d 0))
                                  (ptr-write-u64 (data-addr nl_strings_state) 136 d)
                                  (ptr-write-u64 e 8 (+ word i))
                                  (setq charge (+ charge (+ i 32)))
                                  (ptr-write-u64 word 0 d)
                                  (setq word (+ word 8))
                                  (ptr-write-u64 d 0 n)
                                  (ptr-write-u64 d 8 n)
                                  (ptr-write-u64 d 16 0)
                                  (ptr-write-u64 d 24 word)
                                  (setq old (vw-ref string d))
                                  (setq start (+ data start))
                                  (while (>= n 8)
                                    (seq
                                     (ptr-write-u64 word 0 (ptr-read-u64 start 0))
                                     (setq word (+ word 8))
                                     (setq start (+ start 8))
                                     (setq n (- n 8))))
                                  ;; This whole word lies in the source.  The
                                  ;; mask also writes the final NUL.
                                  (ptr-write-u64 word 0
                                                 (logand (ptr-read-u64 start 0)
                                                         (- (shl 1 (* n 8)) 1)))))))))
                          (t 0))
                         (if (if (= old 0) 1 (= phase 0)) 0
                           (if (= entry 0) 0
                             (seq (setq owner (- entry cache)) (setq hint (+ owner 24)))))
                         ;; -4: a string value with an escape or a character
                         ;; beyond ASCII.
                         (setq c (if (and (= phase 0) (= q 0) (= fast 1)) -4 -1))
                         (if (= old 0) 0
                           (seq
                            (ptr-write-u64 slots (* count 8) old)
                            (setq count (+ count 1))
                            (if (= hash 0) 0
                              (seq (ptr-write-u64 slots (* count 8) hash)
                                   (setq count (+ count 1))))
                            (setq pos (+ q 1))
                            (setq phase (if (= phase 1) 0 2))
                            (setq c 0)))))
                       ((= phase 1) (setq c -1))
                       ((or (= c 45) (< (logand (- c 48) 255) 10))
                        ;; A number of at most 18 digits.
                        (seq
                         (setq neg (if (= c 45) 1 0)) (setq m 0) (setq digits 0)
                         (setq q (+ pos neg))
                         (setq c (if (< q lim) (- (ptr-read-u8 data q) 48) -1))
                         (while (and (< (logand c 255) 10) (< digits 18))
                           (seq (setq m (+ (* m 10) c))
                                (setq digits (+ digits 1))
                                (setq q (+ q 1))
                                ;; No digit may follow a leading zero.
                                (if (= m 0) (setq digits 18) 0)
                                (setq c (if (< q lim) (- (ptr-read-u8 data q) 48) -1))))
                         (setq c (+ c 48))
                         (if (or (= c 46) (= c 101) (= c 69))
                             (seq
                              (setq same (if (> digits 0) 1 0))
                              (if (= m 0) (setq digits 0) 0)
                              (setq net 0)
                              (if (= c 46)
                                  (seq
                                   (setq q (+ q 1))
                                   (setq c (if (< q lim) (- (ptr-read-u8 data q) 48) -1))
                                   (if (< (logand c 255) 10) 0 (setq same 0))
                                   (while (and (< (logand c 255) 10) (< digits 18))
                                     (seq (setq m (+ (* m 10) c))
                                          ;; Leading zeros are not significant.
                                          (if (= m 0) 0 (setq digits (+ digits 1)))
                                          (setq net (- net 1))
                                          (setq q (+ q 1))
                                          (setq c (if (< q lim) (- (ptr-read-u8 data q) 48) -1))))
                                   (setq c (+ c 48)))
                                0)
                              (if (or (= c 101) (= c 69))
                                  (seq
                                   ;; E is the exponent, N its digits, D its sign.
                                   (setq e 0) (setq n 0)
                                   (setq q (+ q 1))
                                   (setq c (if (< q lim) (ptr-read-u8 data q) 0))
                                   (setq d (if (= c 45) 1 0))
                                   (if (or (= c 43) (= c 45))
                                       (seq (setq q (+ q 1))
                                            (setq c (if (< q lim) (ptr-read-u8 data q) 0))) 0)
                                   (while (and (< (logand (- c 48) 255) 10) (< n 4))
                                     (seq (setq e (+ (* e 10) (- c 48)))
                                          (setq n (+ n 1))
                                          (setq q (+ q 1))
                                          (setq c (if (< q lim) (ptr-read-u8 data q) 0))))
                                   (if (or (= n 0) (= n 4)) (setq same 0) 0)
                                   (setq net (+ net (if (= d 1) (- 0 e) e))))
                                0)
                              (if (and (= same 1) (< q lim)
                                       (or (= c 44) (= c 93) (= c 125) (= c 32) (= c 10)))
                                  (seq
                                   (setq c -3)
                                   (setq entry 0)
                                   (if (and (= fast 1) (< m 9007199254740992) (>= net -22) (<= net 22))
                                       ;; A cell of the float blocks, finished
                                       ;; by `nl_json_read_floats'.
                                       (seq
                                        (setq entry (ptr-read-u64 (data-addr nl_float_state) 0))
                                        (if (> entry 0)
                                            (ptr-write-u64 (data-addr nl_float_state) 0 (ptr-read-u64 entry 8))
                                          (seq
                                           (setq entry (ptr-read-u64 (data-addr nl_float_state) 8))
                                           (setq i (ptr-read-u64 (data-addr nl_float_state) 16))
                                           (if (= i 2046) (setq entry 0) 0)
                                           (if (/= entry 0)
                                               (seq (setq entry (+ entry (* i 16)))
                                                    (ptr-write-u64 (data-addr nl_float_state) 16 (+ i 1)))
                                             0))))
                                     0)
                                   (if (= entry 0) 0
                                     (seq
                                      (ptr-write-u64 (data-addr nl_float_state) 48
                                                     (+ (ptr-read-u64 (data-addr nl_float_state) 48) 1))
                                      (ptr-write-u64 (data-addr nl_gc_until) 0
                                                     (- (ptr-read-u64 (data-addr nl_gc_until) 0) 16))
                                      (ptr-write-u64 entry 0
                                                     (+ chain (+ (shl (+ net 64) 48) (shl neg 56))))
                                      (ptr-write-u64 entry 8 m)
                                      (setq chain entry)
                                      (ptr-write-u64 slots (* count 8) (vw-ref vectorlike entry))
                                      (setq count (+ count 1))
                                      (setq pos q)
                                      (setq phase 2)
                                      (setq c 0))))
                                (setq c -1)))
                           (if (and (> digits 0) (< q lim)
                                    (or (= c 44) (= c 93) (= c 125) (= c 32) (= c 10)))
                               (seq
                                (ptr-write-u64 slots (* count 8)
                                               (vw-fixnum-shl (if (= neg 1) (- 0 m) m)))
                                (setq count (+ count 1))
                                (setq pos q)
                                (setq phase 2)
                                (setq c 0))
                             (setq c -1)))))
                       ((or (= c 91) (= c 123))
                        ;; Open a container which has at least one element.
                        (seq
                         (setq nk (if (= c 91) array_kind object_kind))
                         (setq q (+ pos 1))
                         (while (and (< q lim)
                                     (seq (setq c (ptr-read-u8 data q))
                                          (or (= c 32) (= c 10) (= c 9) (= c 13))))
                           (setq q (+ q 1)))
                         (if (and (< q lim) (< depth 10000)
                                  (/= c (if (< nk 2) 93 125)))
                             (seq
                              (ptr-write-u64 slots (* count 8)
                                             (+ (+ (shl (+ frame 1) 17) (+ (shl owner 5) (shl kind 2))) 1))
                              (setq frame count)
                              (setq count (+ count 1))
                              (setq depth (+ depth 1))
                              (setq hint (+ owner 32))
                              (setq kind nk)
                              (setq phase (if (< nk 2) 0 1))
                              (setq pos q)
                              (setq c 0))
                           (setq c -1))))
                       ((or (= c 116) (= c 102) (= c 110))
                        (seq
                         (setq q (+ pos (if (= c 102) 5 4)))
                         (if (< q lim)
                             (seq
                              (setq tail (ptr-read-u32 data (+ pos 1)))
                              (setq d (ptr-read-u8 data q))
                              (if (and (or (= d 44) (= d 125) (= d 93) (= d 32) (= d 10))
                                       (if (= c 102) (= tail 1702063201)
                                         (= (logand tail 16777215) (if (= c 116) 6649202 7105653))))
                                  (seq
                                   (ptr-write-u64 slots (* count 8)
                                                  (if (= c 116) (vw-t) (if (= c 102) vfalse vnull)))
                                   (setq count (+ count 1))
                                   (setq pos q)
                                   (setq phase 2))
                                (setq c -1)))
                           (setq c -1))))
                       (t (setq c -1)))))
                   (if (= charge 0) 0
                     (seq
                      (ptr-write-u64 (data-addr nl_gc_until) 0
                                     (- (heap-read-u64 (data-addr nl_gc_until) 0) charge))
                      (ptr-write-u64 (data-addr nl_strings_state) 88
                                     (+ (heap-read-u64 (data-addr nl_strings_state) 88) charge))
                      (setq charge 0)))
                   (if (= chain 0) 0
                     (seq (nl_json_read_floats chain) (setq chain 0)))
                   (if (= c -4)
                       (let* ((text (nl_json_read_string_decode p start 3)))
                         (if (= text 0) (setq c -1)
                           (seq (ptr-write-u64 slots (* count 8) text)
                                (setq count (+ count 1))
                                (setq pos (ptr-read-u64 p 32))
                                (setq phase 2))))
                     0)
                   (if (= c -3)
                       (let* ((number (nl_json_read_scanned_float m net neg)))
                         (if (= number 0) (setq c -1)
                           (seq (ptr-write-u64 slots (* count 8) number)
                                (setq count (+ count 1))
                                (setq pos q)
                                (setq phase 2))))
                     (if (= c -2)
                         (let* ((off (+ frame 1)) (link (ptr-read-u64 slots (* frame 8))))
                           (seq
                            (setq value (nl_json_read_close p slots off (- count off) kind equal))
                            (setq count frame)
                            (if (and (= kind 2) (= cache 0))
                                (seq (setq tables (+ tables 1))
                                     (if (= tables 2)
                                         (setq cache (+ (nl_json_read_cache_make p) (vw-off vectorlike-only 8))) 0))
                              0)
                            (setq pos (+ pos 1))
                            (setq depth (- depth 1))
                            (setq kind (logand (shr link 2) 7))
                            (setq frame (- (shr link 17) 1))
                            (setq owner (logand (shr link 5) 4095))
                            (setq hint (+ owner 24))
                            (if (= value 0) (nl_json_read_error p 8)
                              (if (< frame 0)
                                  (seq (ptr-write-u64 p 32 pos)
                                       (ptr-write-u64 roots 24 value)
                                       (setq done 1))
                                (seq (ptr-write-u64 slots (* count 8) value)
                                     (setq count (+ count 1))
                                     (setq phase 2))))))
                       0))
                   (if (= c -1)
                       (seq (ptr-write-u64 p 32 pos) (ptr-write-u64 p 48 count) (setq fresh 0))
                     0))
                0)
              (if (= c -1)
                  (seq
                   (setq value 0)
                   (if (= phase 2)
                       (let* ((c (nl_json_read_space p)))
                         (if (= c (nl_json_read_stop kind))
                             (let* ((off (+ frame 1))
                                    (link (ptr-read-u64 (nl_json_read_slots p) (* frame 8))))
                               (seq
                                (setq value (nl_json_read_close p (nl_json_read_slots p) off (- (ptr-read-u64 p 48) off) kind equal))
                                (ptr-write-u64 p 48 frame)
                                (setq depth (- depth 1))
                                (setq kind (logand (shr link 2) 7))
                                (setq frame (- (shr link 17) 1))
                                (setq owner (logand (shr link 5) 4095))
                                (setq hint (+ owner 24))))
                           (if (= c 44) (setq phase (if (< kind 2) 0 1))
                             (nl_json_read_error p 2))))
                     0)
                   (if (and (= value 0) (= (ptr-read-u64 p 40) 0))
                       (seq
                        (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0)
                            (nl_json_read_poll p) 0)
                        (if (= phase 1)
                            (if (= (nl_json_read_space p) 34)
                                (let* ((key (nl_json_read_string p (- kind 2))))
                                  (if (/= key 0)
                                      (seq
                                       (nl_json_read_push p key)
                                       (if (= kind 2)
                                           (nl_json_read_push p (vw-fixnum (nl_ht_hash key 0))) 0)
                                       (if (= (nl_json_read_space p) 58) (setq phase 0)
                                         (nl_json_read_error p 2)))
                                    (nl_json_read_error p 8)))
                              (nl_json_read_error p 2))
                          0)
                        (if (= (ptr-read-u64 p 40) 0)
                            (let* ((c (nl_json_read_space p)))
                              (if (or (= c 91) (= c 123))
                                  (let* ((next_kind (if (= c 91) array_kind object_kind))
                                         (next (nl_json_read_space p))
                                         (off (ptr-read-u64 p 48)))
                                    (if (= next (nl_json_read_stop next_kind))
                                        (setq value (nl_json_read_close p (nl_json_read_slots p) off 0 next_kind equal))
                                      (if (>= depth 10000) (nl_json_read_error p 7)
                                        (if (>= next 0)
                                            (seq
                                             (nl_json_read_push p (+ (+ (shl (+ frame 1) 17) (+ (shl owner 5) (shl kind 2))) 1))
                                             (ptr-write-u64 p 32 (- (ptr-read-u64 p 32) 1))
                                             (setq frame off)
                                             (setq depth (+ depth 1))
                                             (setq hint (+ owner 32))
                                             (setq kind next_kind)
                                             (setq phase (if (< kind 2) 0 1)))
                                          0))))
                                (seq (setq value (nl_json_read_atom p c))
                                     (if (= value 0) (nl_json_read_error p 8) 0))))
                          0))
                     0)
                   (if (= (ptr-read-u64 p 40) 0)
                       (if (/= value 0)
                           (if (< frame 0)
                               (seq (ptr-write-u64 roots 24 value) (setq done 1))
                             (seq (nl_json_read_push p value) (setq phase 2)))
                         0)
                     0))
                0))))
         (ptr-read-u64 roots 24))))
    (defun nl_json_read_buffer_position (p bytes)
      (let* ((record (vw-addr vectorlike-only (ptr-read-u64 (ptr-read-u64 p 0) 0)))
             (data (- (ptr-read-u64 p 64) (ptr-read-u64 p 88))))
        (nl_gb_b2c record data (+ (ptr-read-u64 p 96) bytes))))
    (defun nl_json_read_diagnostic (p multibyte)
      (let* ((i 0) (pos 0) (line 1) (end (ptr-read-u64 p 32))
             (moved (ptr-read-u64 p 120))
             (gap (ptr-read-u64 p (if (= moved 0) 16 112)))
             (skip (if (= moved 0) (ptr-read-u64 p 24) moved))
             (data (- (ptr-read-u64 p 64) moved)) (v (nl_alloc_vector_uninit 3)))
        (seq
         (while (< i end)
           (let* ((c (ptr-read-u8 data (if (< i gap) i (+ i skip)))))
             (seq
              (if (= c 10) (setq line (+ line 1)) 0)
              (if (or (= multibyte 0) (= (nl_json_read_cont_p c) 0))
                  (setq pos (+ pos 1)) 0)
              (setq i (+ i 1)))))
         (ptr-write-u64 v 8 (vw-fixnum-shl (ptr-read-u64 p 40)))
         (ptr-write-u64 v 16 (vw-fixnum-shl line))
         (ptr-write-u64 v 24
                        (vw-fixnum-shl (if (< (ptr-read-u64 p 104) 0) pos
                                         (- (nl_json_read_buffer_position p end)
                                            (ptr-read-u64 p 104)))))
         (vw-ref vectorlike v))))
    (defun nl_json_read_run (p roots opts equal whole multibyte)
      (let* ((value (nl_json_read_value p opts equal)))
        (seq
         (if (and (= whole 1) (= (ptr-read-u64 p 40) 0))
             (let* ((c (nl_json_read_take p)))
               (seq
                (while (or (= c 32) (= c 9) (= c 10) (= c 13))
                  (setq c (nl_json_read_take p)))
                (if (>= c 0) (nl_json_read_error p 10) 0)))
           0)
         (if (= (ptr-read-u64 p 40) 0)
             (wf_bytecode_w_cons2 value
                                  (vw-fixnum-shl (if (= whole 1) (ptr-read-u64 p 32)
                                                   (+ (nl_json_read_buffer_position p (ptr-read-u64 p 32)) 1))))
           ;; A bound obarray can itself signal from the runtime's intern
           ;; operation. Its condition has already been installed.
           (if (< (ptr-read-u64 p 40) 0) 0
             (nl_json_read_diagnostic p multibyte))))))
    (defun nl_json_read_string_source (p source)
      (let* ((limit (nl_bi_strlen source)))
        (seq
         (ptr-write-u64 p 8 limit)
         (ptr-write-u64 p 16 limit)
         (ptr-write-u64 p 24 0)
         (ptr-write-u64 p 88 0)
         (ptr-write-u64 p 96 0)
         (ptr-write-u64 p 104 -1)
         (if (vw-is string source)
             (if (< (ptr-read-u64 (vw-addr string source) 8) 0) 0 1)
           (- 1 (m5_observably_unibyte_p source))))))
    (defun nl_json_read_buffer_source (p source)
      (let* ((buffer (nl_gb_record source)))
        (if (= buffer 0) -1
          (let* ((record (vw-addr vectorlike-only buffer))
                 (h (nl_gb_ok record))
                 (pend (ptr-read-u64 record 104))
                 (narrow (ptr-read-u64 record 72))
                 (length (vw-fixnum-sar (ptr-read-u64 record 120)))
                 (from (if (vw-is nil pend) (vw-fixnum-sar (ptr-read-u64 record 112))
                         (- (vw-fixnum-sar pend) 1)))
                 (to (if (vw-is nil narrow) length (- (vw-fixnum-sar narrow) 1))))
            (if (or (= h 0) (and (vw-isnt nil pend) (vw-isnt fixnum pend))
                    (and (vw-isnt nil narrow) (vw-isnt fixnum narrow))
                    (< from 0) (< to from) (> to length))
                -1
              (let* ((data (ptr-read-u64 h 24))
                     (beg (nl_gb_c2b record data from))
                     (end (nl_gb_c2b record data to))
                     (gap (vw-fixnum-sar (ptr-read-u64 record 144)))
                     (skip (- (logand (ptr-read-u64 h 0) 9223372036854775807)
                              (vw-fixnum-sar (ptr-read-u64 record 152))))
                     (after (<= gap beg)))
                (seq
                 (ptr-write-u64 p 8 (- end beg))
                 (ptr-write-u64 p 16 (if (= after 1) (- end beg) (- gap beg)))
                 (ptr-write-u64 p 24 (if (= after 1) 0 skip))
                 (ptr-write-u64 p 88 (if (= after 1) (+ beg skip) beg))
                 (ptr-write-u64 p 96 beg)
                 (ptr-write-u64 p 104 from)
                 (if (= (ptr-read-u64 record 32) (vw-nil)) 1 0))))))))
    (defun nl_json_reader_w (args env)
      (let* ((source (nl_word_canon (wf_arg_word args 0)))
             (opts (nl_word_canon (wf_arg_word args 1))) (equal (wf_arg_word args 2))
             (whole (m5_string_tag_p (nl_val_tag source)))
             (mark (nl_root_mark env)) (roots (nl_root_frame env 9)))
        (if (= roots 0) (vw-nil)
          (let* ((p (frame-alloc-or-heap 152))
                 (multibyte (if (= whole 1) (nl_json_read_string_source p source)
                              (nl_json_read_buffer_source p source))))
            (if (< multibyte 0)
                (seq (nl_root_release env mark) (vw-nil))
              (seq
               (ptr-write-u64 roots 0 source)
               (ptr-write-u64 roots 16 opts)
               (ptr-write-u64 p 0 roots)
               (ptr-write-u64 p 32 0)
               (ptr-write-u64 p 40 0)
               (ptr-write-u64 p 48 0)
               (ptr-write-u64 p 56 0)
               (ptr-write-u64 p 64 (nl_json_read_source_address p))
               (ptr-write-u64 p 72 0)
               (ptr-write-u64 p 80 env)
               (ptr-write-u64 p 112 0)
               (ptr-write-u64 p 120 0)
               (ptr-write-u64 p 128 0)
               (ptr-write-u64 p 136 0)
               (ptr-write-u64 p 144 0)
               (ptr-write-u64 roots 56 (nl_word_canon (nl_vector_slot_word opts 3)))
               (ptr-write-u64 roots 64 (nl_word_canon (nl_vector_slot_word opts 2)))
               (let* ((result (nl_json_read_run p roots opts equal whole multibyte)))
                 (seq (nl_root_release env mark) result)))))))))
  "Native workspace operations and byte grammar for the JSON input entry.")

(provide 'nelisp-cc-json-reader)
;;; nelisp-cc-json-reader.el ends here
