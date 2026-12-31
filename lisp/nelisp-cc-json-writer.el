;;; nelisp-cc-json-writer.el --- byte output workspace for JSON -*- lexical-binding: t -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst nelisp-cc-json-writer--source
  '(seq
    (defun nl_json_decimal_digits (n)
      (if (< n 100)
          (if (< n 10) 1 2)
        (if (< n 10000)
            (if (< n 1000) 3 4)
          (m5_idigits n))))
    (defun nl_json_write_decimal (n data start)
      (if (< n 10000)
          (let* ((width (nl_json_decimal_digits n))
                 (pos (+ start width))
                 (value n))
            (seq
             (while (> pos start)
               ;; For unsigned 16-bit values this is exactly floor(value/10).
               (let* ((quotient (shr (* value 52429) 19)))
                 (seq
                  (setq pos (- pos 1))
                  (ptr-write-u8 data pos (+ 48 (- value (* quotient 10))))
                  (setq value quotient))))
             (+ start width)))
        (m5_declead n data start)))

    ;; Context: rooted operands, rooted byte builder, error, depth, excess
    ;; UTF-8 bytes, evaluator environment, the two sentinel kinds, the frames
    ;; of `nl_json_write_run', and whether its plain comparison of words can
    ;; recognize both sentinels, and the size of the buffer's own mapping.
    ;; Nothing exposed to Lisp points into the growing byte buffer.
    (defun nl_json_write_box (j)
      (ptr-read-u64 (ptr-read-u64 j 8) 8))
    (defun nl_json_write_error (j code value)
      (seq
       (if (= (ptr-read-u64 j 16) 0)
           (seq (ptr-write-u64 j 16 code)
                (ptr-write-u64 (ptr-read-u64 j 0) 24 value))
         0)
       0))
    ;; A buffer between 16 KiB and 1 MiB is a mapping of its own.  The last
    ;; one is kept in the string state (+296 address, +304 bytes) for the next
    ;; call, so that a program which writes again and again touches the same
    ;; pages.  j+80 is the size of such a mapping, 0 for a heap buffer; its
    ;; first 16 bytes stay zero, for the finisher reads the word before the
    ;; text.
    (defun nl_json_write_grow (j box need capacity length)
      (let* ((next (if (> need (* capacity 2)) need (* capacity 2)))
             (own (if (and (>= next 16384) (<= next 1048560))
                      (logand (+ next 65551) -65536) 0))
             (map (if (= own 0) 0 (nl_string_alloc_mapping own)))
             (fresh (if (= map 0) (alloc-bytes next 1) (+ map 16))))
        (seq
         (nl_gb_mcopy (ptr-read-u64 box 8) fresh length)
         (nl_json_write_drop j box)
         (ptr-write-u64 j 80 (if (= map 0) 0 own))
         (ptr-write-u64 box 0 (if (= map 0) next (- own 16)))
         (ptr-write-u64 box 8 fresh)
         (+ fresh length))))
    ;; Take the kept buffer.  Only while no other thread runs.
    (defun nl_json_write_take (j box)
      (let* ((st (data-addr nl_strings_state)) (map (heap-read-u64 st 296)))
        (if (if (= map 0) 1
              (if (/= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 1
                (/= (heap-read-u64 (data-addr nl_thread_parallel_ctx) 16) 0)))
            0
          (seq
           (ptr-write-u64 st 296 0)
           (ptr-write-u64 j 80 (heap-read-u64 st 304))
           (ptr-write-u64 box 0 (- (heap-read-u64 st 304) 16))
           (ptr-write-u64 box 8 (+ map 16))))))
    ;; 1 when a mapping of OWN bytes may take the kept buffer's place: no
    ;; other thread runs, and it is the larger one.
    (defun nl_json_write_keep_p (own)
      (let* ((st (data-addr nl_strings_state)))
        (if (= own 0) 0
          (if (/= (heap-read-u64 (data-addr nl_thread_registry) 0) 0) 0
            (if (/= (heap-read-u64 (data-addr nl_thread_parallel_ctx) 16) 0) 0
              (if (= (heap-read-u64 st 296) 0) 1
                (if (< (heap-read-u64 st 304) own) 1 0)))))))
    ;; Keep or release the mapping of BOX, which nothing uses any more.
    (defun nl_json_write_drop (j box)
      (let* ((own (ptr-read-u64 j 80)) (st (data-addr nl_strings_state))
             (map (- (ptr-read-u64 box 8) 16)))
        (if (= own 0) 0
          (seq
           (ptr-write-u64 j 80 0)
           (if (= (nl_json_write_keep_p own) 0) (nl_os_free_chunk map own)
             (seq
              (if (= (heap-read-u64 st 296) 0) 0
                (nl_os_free_chunk (heap-read-u64 st 296) (heap-read-u64 st 304)))
              (ptr-write-u64 st 304 own)
              (ptr-write-u64 st 296 map)))))))
    (defun nl_json_write_room (j bytes)
      (let* ((box (nl_json_write_box j)) (length (ptr-read-u64 box 16))
             (capacity (ptr-read-u64 box 0)) (need (+ length bytes)))
        (if (<= need capacity) (+ (ptr-read-u64 box 8) length)
          (nl_json_write_grow j box need capacity length))))
    (defun nl_json_write_claim (j bytes)
      (let* ((box (nl_json_write_box j)) (length (ptr-read-u64 box 16))
             (capacity (ptr-read-u64 box 0)) (need (+ length bytes))
             (out (if (<= need capacity) (+ (ptr-read-u64 box 8) length)
                    (nl_json_write_grow j box need capacity length))))
        (seq (ptr-write-u64 box 16 need) out)))
    (defun nl_json_write_span (j source bytes)
      (nl_gb_mcopy source (nl_json_write_claim j bytes) bytes))
    (defun nl_json_write_byte (j byte)
      (ptr-write-u8 (nl_json_write_claim j 1) 0 byte))
    (defun nl_json_write_literal (j word width)
      (let* ((out (nl_json_write_claim j width)))
        (seq
         (ptr-write-u32 out 0 word)
         (if (= width 5) (ptr-write-u8 out 4 (shr word 32)) 0))))
    (defun nl_json_write_fixnum (j word)
      (let* ((value (vw-fixnum-sar word)) (neg (if (< value 0) 1 0))
             (mag (if (= neg 1) (- 0 value) value))
             (len (+ neg (nl_json_decimal_digits mag)))
             (out (nl_json_write_claim j len)))
        (seq
         (if (= neg 1) (ptr-write-u8 out 0 45) 0)
         (nl_json_write_decimal mag out neg))))
    (defun nl_json_write_hex_digit (n)
      (if (< n 10) (+ n 48) (+ n 55)))
    (defun nl_json_write_escaped (j c)
      (let* ((escape (cond
                      ((or (= c 34) (= c 92)) c)
                      ((= c 8) 98) ((= c 9) 116) ((= c 10) 110)
                      ((= c 12) 102) ((= c 13) 114) (t -1)))
             (n (if (< escape 0) 6 2))
             (data (nl_json_write_claim j n)))
        (seq
         (ptr-write-u8 data 0 92)
         (if (< escape 0)
             (seq
              (ptr-write-u8 data 1 117)
              (ptr-write-u8 data 2 48)
              (ptr-write-u8 data 3 48)
              (ptr-write-u8 data 4 (nl_json_write_hex_digit (shr c 4)))
              (ptr-write-u8 data 5 (nl_json_write_hex_digit (logand c 15))))
           (ptr-write-u8 data 1 escape)))))
    (defun nl_json_write_plain_end (data start end)
      (let* ((i start) (go 1))
        (seq
         (let* ((mask 0))
           (seq
            (while (and (<= (+ i 8) end)
                        (seq (setq mask (nl_json_plain_mask (ptr-read-u64 data i))) (= mask 0)))
              (setq i (+ i 8)))
            (if (/= mask 0)
                (seq (setq i (+ i (nl_json_first_marked_byte mask))) (setq go 0))
              0)))
         (while (and (< i end) (= go 1))
           (let* ((c (ptr-read-u8 data i)))
             (if (and (>= c 32) (< c 128) (/= c 34) (/= c 92))
                 (setq i (+ i 1))
               (setq go 0))))
         i)))
    (defun nl_json_write_utf8_width (data i end)
      (let* ((c (ptr-read-u8 data i))
             (width (cond
                     ((< c 194) 0) ((< c 224) 2)
                     ((< c 240) 3) ((< c 245) 4) (t 0))))
        (if (or (= width 0) (> (+ i width) end)) 0
          (let* ((d (ptr-read-u8 data (+ i 1))))
            (if (or (and (= c 237) (>= d 160)) (and (= c 244) (>= d 144)))
                0 width)))))
    (defun nl_json_write_unibyte_p (str)
      (if (vw-is string str) (< (ptr-read-u64 (vw-addr string str) 8) 0)
        (m5_observably_unibyte_p str)))
    (defun nl_json_write_string (j str skip)
      (let* ((header (if (vw-is string str) (vw-addr string str) 0))
             (data (if (= header 0) (nl_bi_strptr str) (ptr-read-u64 header 24)))
             (end (if (= header 0) (nl_bi_strlen str) (nl_string_nbytes header)))
             (plain (nl_json_write_plain_end data skip end)))
        (if (= plain end)
            (let* ((n (- end skip)) (out (nl_json_write_claim j (+ n 2))))
              (seq
               (ptr-write-u8 out 0 34)
               (nl_gb_mcopy (+ data skip) (+ out 1) n)
               (ptr-write-u8 out (+ n 1) 34)))
          (nl_json_write_string_escaped j str data skip end plain))))
    (defun nl_json_write_string_escaped (j str data skip end plain)
      (let* ((i skip) (bytes 0))
        (seq
         ;; Reserve the usual unescaped span at once; growth still happens
         ;; during the walk if emitting escape sequences needs extra room.
         (nl_json_write_room j (+ (- end skip) 2))
         (nl_json_write_byte j 34)
         (if (> plain skip) (nl_json_write_span j (+ data skip) (- plain skip)) 0)
         (setq i plain)
         (while (and (< i end) (= (ptr-read-u64 j 16) 0))
           (let* ((plain (nl_json_write_plain_end data i end)))
             (if (> plain i)
                 (seq (nl_json_write_span j (+ data i) (- plain i)) (setq i plain))
               (let* ((c (ptr-read-u8 data i)))
                 (if (< c 128)
                     (seq (nl_json_write_escaped j c) (setq i (+ i 1)))
                   (seq
                    (setq bytes (if (= (nl_json_write_unibyte_p str) 1) 0
                                  (nl_json_write_utf8_width data i end)))
                    (if (= bytes 0) (nl_json_write_error j 1 str)
                      (let* ((stop i) (excess 0))
                        (seq
                         (while (> bytes 0)
                           (seq
                            (setq stop (+ stop bytes))
                            (setq excess (+ excess (- bytes 1)))
                            (setq bytes (if (and (< stop end) (>= (ptr-read-u8 data stop) 128))
                                            (nl_json_write_utf8_width data stop end)
                                          0))))
                         (nl_json_write_span j (+ data i) (- stop i))
                         (ptr-write-u64 j 32 (+ (ptr-read-u64 j 32) excess))
                         (setq i stop))))))))))
         (if (= (ptr-read-u64 j 16) 0) (nl_json_write_byte j 34) 0))))
    (defun nl_json_write_symbol_name (j key)
      (let* ((name (nl_symbol_name_fast key)))
        (if (/= name 0) name
          (if (or (= key (vw-nil)) (= key (vw-t))) (bf_str_or_name_w (wf_word_view key) 0)
            (let* ((out (alloc-bytes (vw-slot) 8)))
              (if (= (nl_symbol_name_value (ptr-read-u64 j 40) (wf_word_view key) out) 1)
                  (nl_symbol_name_result out)
                (nl_json_write_error j 8 3)))))))
    (defun nl_json_write_eq (a b)
      (if (= a b) 1 (bf_eq2 a b)))
    ;; Equal bit patterns in two Float objects do not make the objects eq.
    ;; Other legacy views still use the runtime's word identity operation.
    (defun nl_json_write_sentinel_p (object tag sentinel sentinel_tag)
      (or (= object sentinel)
          (and (/= tag 3)
               (or (= tag sentinel_tag) (= tag 19) (= sentinel_tag 19))
               (= (bf_eq2 object sentinel) 1))))
    (defun nl_json_write_enter (j)
      (let* ((depth (ptr-read-u64 j 24)))
        (if (>= depth 50) (nl_json_write_error j 5 3)
          (seq (ptr-write-u64 j 24 (+ depth 1)) 1))))
    (defun nl_json_write_end (j byte)
      (seq
       (ptr-write-u64 j 24 (- (ptr-read-u64 j 24) 1))
       (if (= (ptr-read-u64 j 16) 0) (nl_json_write_byte j byte) 0)))
    (defun nl_json_write_array (j vector)
      (if (= (nl_json_write_enter j) 0) 0
        (let* ((i 0) (n (nl_vector_length vector)))
          (seq
           (nl_json_write_byte j 91)
           (while (and (< i n) (= (ptr-read-u64 j 16) 0))
             (seq
              (if (> i 0) (nl_json_write_byte j 44) 0)
              (nl_json_write_value j (nl_vector_slot_word vector i))
              (setq i (+ i 1))))
           (nl_json_write_end j 93)))))
    (defun nl_json_write_pair (j key skip value first)
      (seq
       (if (= first 0) (nl_json_write_byte j 44) 0)
       (nl_json_write_string j key skip)
       (if (= (ptr-read-u64 j 16) 0)
           (seq (nl_json_write_byte j 58) (nl_json_write_value j value)) 0)))
    (defun nl_json_write_hash (j table)
      (if (= (nl_json_write_enter j) 0) 0
        (let* ((meta (nl_ht_meta_slot table))
               (pairs (nl_ht_marker_word meta 11))
               (hashes (nl_ht_marker_word meta 12))
               (n (nl_ht_int meta 3)) (i 0) (first 1))
          (seq
           (nl_json_write_byte j 123)
           (while (and (< i n) (= (ptr-read-u64 j 16) 0))
             (seq
              (if (>= (nl_ht_int hashes i) 0)
                  (let* ((key (nl_vector_slot_word pairs (* i 2))))
                    (if (= (m5_string_tag_p (nl_val_tag key)) 0)
                        (nl_json_write_error j 2 key)
                      (seq
                       (nl_json_write_pair j key 0 (nl_vector_slot_word pairs (+ (* i 2) 1)) first)
                       (setq first 0))))
                0)
              (setq i (+ i 1))))
           (nl_json_write_end j 125)))))
    (defun nl_json_write_seen (table key)
      (let* ((hash (nl_ht_hash key 2)))
        (if (< (nl_ht_find_index table key hash 2) 0)
            (seq (nl_ht_hash_put table key (vw-t) hash) 0)
          1)))
    (defun nl_json_write_object_list (j object)
      (if (= (nl_json_write_enter j) 0) 0
        (let* ((env (ptr-read-u64 j 40))
               (mark (nl_root_mark env))
               (root (nl_root_frame env 1))
               (alist (= (nl_val_tag (nl_cons_car_word object)) 7))
               (tail object) (slow object) (steps 0) (period 2)
               (first 1) (count 0) (seen (frame-alloc-or-heap 128)))
          (if (= root 0) (nl_json_write_error j 8 3)
            (seq
             (nl_json_write_byte j 123)
             (while (and (= (nl_val_tag tail) 7) (= (ptr-read-u64 j 16) 0))
               (let* ((entry (nl_cons_car_word tail)) (key 0) (value 0)
                      (dup 0) (i 0))
                 (seq
                  (if (= alist 1)
                      (if (= (nl_val_tag entry) 7)
                          (seq (setq key (nl_cons_car_word entry)) (setq value (nl_cons_cdr_word entry)))
                        (nl_json_write_error j 3 entry))
                    (seq
                     (setq key entry)
                     (setq tail (nl_cons_cdr_word tail))
                     (if (= (nl_val_tag tail) 7) (setq value (nl_cons_car_word tail))
                       (nl_json_write_error j 3 tail))))
                  (if (= (ptr-read-u64 j 16) 0)
                      (if (and (= (nl_val_tag key) 19) (= (nl_positioned_flag 0) 1))
                          (setq key (nl_word_payload key)) 0)
                    0)
                  (if (= (ptr-read-u64 j 16) 0)
                      (if (or (= key (vw-nil)) (= key (vw-t)) (= (nl_val_tag key) 4) (= (nl_val_tag key) 16))
                          (seq
                           (if (< count 16)
                               (seq
                                (while (and (< i count) (= dup 0))
                                  (seq (setq dup (nl_json_write_eq key (ptr-read-u64 seen (* i 8))))
                                       (setq i (+ i 1))))
                                (if (= dup 0)
                                    (seq (ptr-write-u64 seen (* count 8) key)
                                         (setq count (+ count 1))) 0))
                             (let* ((table (ptr-read-u64 root 0)))
                               (seq
                                (if (= table (vw-nil))
                                    (seq
                                     (setq table (nl_ht_make_w 0))
                                     (ptr-write-u64 root 0 table)
                                     (nl_ht_set_int (nl_ht_meta_slot table) 5 -103)
                                     (nl_ht_reserve table 32)
                                     (while (< i count)
                                       (seq (nl_json_write_seen table (ptr-read-u64 seen (* i 8)))
                                            (setq i (+ i 1))))) 0)
                                (setq dup (nl_json_write_seen table key)))))
                           (if (= dup 0)
                               (let* ((name (nl_json_write_symbol_name j key)))
                                 (if (/= name 0)
                                     (let* ((skip (if (and (= alist 0) (> (nl_bi_strlen name) 1)
                                                            (= (ptr-read-u8 (nl_bi_strptr name) 0) 58)) 1 0)))
                                       (seq (nl_json_write_pair j name skip value first)
                                            (setq first 0))) 0))
                             0))
                        (nl_json_write_error j 4 key))
                    0)
                  (if (= (ptr-read-u64 j 16) 0)
                      (seq
                       (setq tail (nl_cons_cdr_word tail))
                       (setq steps (+ steps 1))
                       (if (= steps period)
                           (seq (setq slow tail) (setq steps 0) (setq period (* period 2)))
                         (if (= (nl_json_write_eq tail slow) 1)
                             (nl_json_write_error j 7 tail) 0)))
                    0))))
             (if (and (= (ptr-read-u64 j 16) 0) (/= tail (vw-nil)))
                 (nl_json_write_error j 6 object) 0)
             (nl_root_release env mark)
             (nl_json_write_end j 125))))))
    ;; Fixed notation is written straight into the builder; zero takes the
    ;; same path, exponent notation keeps the shared printer.
    (defun nl_json_write_float (j object bits)
      (let* ((mag (logand bits 9223372036854775807))
             (qslot (frame-alloc-or-heap 16))
             (w (if (= mag 0) (seq (ptr-write-u64 qslot 0 0) 0)
                  (nl_shortest mag qslot)))
             (q (ptr-read-u64 qslot 0))
             (digits (nl_json_decimal_digits w))
             (de (- (+ q digits) 1)))
        (if (or (< de -4) (and (>= de 15) (>= q 1)))
            (seq (nl_json_write_room j 64) (m5_push_float (ptr-read-u64 j 8) object))
          (let* ((neg (if (< bits 0) 1 0))
                 (ip (+ de 1))
                 (size (+ neg (if (<= ip 0) (+ 2 (+ (- 0 ip) digits))
                                (if (>= ip digits) (+ ip 2) (+ digits 1)))))
                 (out (+ (nl_json_write_claim j size) neg))
                 (i 0))
            (seq
             (if (= neg 1) (ptr-write-u8 (- out 1) 0 45) 0)
             (if (<= ip 0)
                 (seq
                  (ptr-write-u8 out 0 48)
                  (ptr-write-u8 out 1 46)
                  (while (< i (- 0 ip))
                    (seq (ptr-write-u8 out (+ i 2) 48) (setq i (+ i 1))))
                  (nl_json_write_decimal w out (+ i 2)))
               (if (>= ip digits)
                   (seq
                    (nl_json_write_decimal w out 0)
                    (setq i digits)
                    (while (< i ip)
                      (seq (ptr-write-u8 out i 48) (setq i (+ i 1))))
                    (ptr-write-u8 out ip 46)
                    (ptr-write-u8 out (+ ip 1) 48))
                 (seq
                  (nl_json_write_decimal w out 1)
                  (while (< i ip)
                    (seq (ptr-write-u8 out i (ptr-read-u8 out (+ i 1)))
                         (setq i (+ i 1))))
                  (ptr-write-u8 out ip 46)))))))))
    (defun nl_json_write_slow (j object0)
      (let* ((roots (ptr-read-u64 j 0))
             (object (nl_word_canon object0))
             (tag (nl_val_tag object)))
        (seq
         (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
         (cond
          ((= (nl_json_write_sentinel_p object tag (ptr-read-u64 roots 8) (ptr-read-u64 j 48)) 1)
           (nl_json_write_literal j 1819047278 4))
          ((= (nl_json_write_sentinel_p object tag (ptr-read-u64 roots 16) (ptr-read-u64 j 56)) 1)
           (nl_json_write_literal j 435728179558 5))
          ((= tag 1) (nl_json_write_literal j 1702195828 4))
          ((= tag 0)
           (ptr-write-u16 (nl_json_write_claim j 2) 0 32123))
          ((= tag 2) (nl_json_write_fixnum j object))
          ((= (m5_string_tag_p tag) 1) (nl_json_write_string j object 0))
          ((= tag 7) (nl_json_write_object_list j object))
          ((= tag 3)
           (let* ((bits (nl_float_bits object)))
             (if (= (logand (shr bits 52) 2047) 2047)
                 (nl_json_write_error j 9 object)
               (nl_json_write_float j object bits))))
          ((= tag 22) (nl_json_write_hash j object))
          ((= tag 8) (nl_json_write_array j object))
          ((= tag 13)
           (let* ((view (wf_word_view object)))
             (seq
              (nl_json_write_room j (+ (* (ptr-read-u64 view 24) 10) 1))
              (m5_push_bignum (ptr-read-u64 j 8) view))))
          (t (nl_json_write_error j 1 object))))))
    ;; The writer proper.  Its inner loop contains no call, so the compiler
    ;; keeps the most used variables in registers (Doc 224 CG3).  Containers
    ;; are an explicit stack of frames at j+64, indexed by depth, 320 bytes:
    ;;   0 kind: 0 vector, 1 hash table, 2 alist, 3 plist, 9 outside
    ;;   8 next index   16 number of elements   24 address of the elements
    ;;   32 address of the hash codes, for a table   40 one after the first
    ;;   64 the pairs of a list: up to 16 keys and values.
    ;; A list is examined when it is entered, before any output: at most 16
    ;; pairs, a proper end, and ordinary symbols as keys.  Every other value,
    ;; and every error, is left to `nl_json_write_slow' with the output
    ;; standing at the start of that value, so the order in which errors are
    ;; found is that of the slow code.
    ;; PHASE: 0 write OBJ; 1 next element; 2 write the key STR; 3 write the
    ;; string STR.  C ends the inner loop: -1 slow value, -2 finished, -3
    ;; float, -5 more room, -6 slow string, -7 unusual table key.
    (defun nl_json_write_run (j obj0)
      (let* ((obj obj0) (depth (ptr-read-u64 j 24))
             (fp (+ (ptr-read-u64 j 64) (* depth 320)))
             (vnull (ptr-read-u64 (ptr-read-u64 j 0) 8))
             (vfalse (ptr-read-u64 (ptr-read-u64 j 0) 16))
             (box 0) (o 0) (lim 0) (phase 0) (c 0) (s 0) (u 0) (w 0) (e 0) (k 0)
             (excess 0) (str 0) (skip 0) (mark 0) (n 0) (i 0) (d 0) (top 0)
             (need 0) (go 1))
        (seq
         (ptr-write-u64 fp 0 9)
         (ptr-write-u64 fp 8 0)
         (ptr-write-u64 fp 16 0)
         (while (= go 1)
           (seq
            (if (< (heap-read-u64 (data-addr nl_gc_until) 0) 0) (wf_bytecode_poll) 0)
            (setq box (nl_json_write_box j))
            (setq o (+ (ptr-read-u64 box 8) (ptr-read-u64 box 16)))
            (setq lim (- (+ (ptr-read-u64 box 8) (ptr-read-u64 box 0)) 64))
            (setq c 0)
            (while (= c 0)
              (cond
               ;; No step but a string writes more than 16 bytes.
               ((> o lim) (seq (setq need 512) (setq c -5)))
               ((= phase 1)
                (seq
                 (setq k (ptr-read-u64 fp 0))
                 (setq i (ptr-read-u64 fp 8))
                 (setq n (ptr-read-u64 fp 16))
                 (setq s (ptr-read-u64 fp 24))
                 (if (= k 1)
                     (seq
                      (setq w (ptr-read-u64 fp 32))
                      ;; Free entries have a negative code.
                      (while (and (< i n) (< (ptr-read-u64 w (* i 8)) 0))
                        (setq i (+ i 1))))
                   0)
                 (if (>= i n)
                     (if (= k 9) (setq c -2)
                       (seq
                        (ptr-write-u8 o 0 (if (= k 0) 93 125))
                        (setq o (+ o 1))
                        (setq fp (- fp 320))
                        (setq depth (- depth 1))))
                   (seq
                    (ptr-write-u8 o 0 44)
                    (setq o (+ o (ptr-read-u64 fp 40)))
                    (ptr-write-u64 fp 40 1)
                    (ptr-write-u64 fp 8 (+ i 1))
                    (if (= k 0)
                        (seq (setq obj (ptr-read-u64 s (* i 8))) (setq phase 0))
                      (seq
                       (setq s (+ s (* i 16)))
                       (setq str (ptr-read-u64 s 0))
                       (setq obj (ptr-read-u64 s 8))
                       (setq skip 0)
                       (setq phase 2)
                       (if (= k 1)
                           (if (vw-is string str) 0 (setq c -7))
                         (seq
                          (setq str (ptr-read-u64 str (vw-off symbol 8)))
                          ;; A plist key loses its colon.
                          (if (= k 3)
                              (if (= (ptr-read-u8 (ptr-read-u64 str (vw-off string 24)) 0) 58)
                                  (if (/= (ptr-read-u64 str (vw-off string 8)) 1) (setq skip 1) 0)
                                0)
                            0)))))))))
               ((= phase 0)
                (seq
                 (setq k (logand obj 7))
                 (cond
                  ((= obj vnull)
                   (seq (ptr-write-u32 o 0 1819047278) (setq o (+ o 4)) (setq phase 1)))
                  ((= obj vfalse)
                   (seq (ptr-write-u64 o 0 435728179558) (setq o (+ o 5)) (setq phase 1)))
                  ((= k 4) (seq (setq str obj) (setq skip 0) (setq phase 3)))
                  ((vw-is fixnum obj)
                   ;; Up to eight digits, collected in one word.
                   (seq
                    (setq u (vw-fixnum-sar obj))
                    (if (< u 0)
                        (seq (setq u (- 0 u)) (ptr-write-u8 o 0 45) (setq k 1))
                      (setq k 0))
                    (if (> u 99999999) (setq c -1)
                      (seq
                       (setq o (+ o k))
                       (setq w 0) (setq k 1)
                       (while (> u 9)
                         (seq
                          (setq e (shr (* u 3435973837) 35))
                          (setq w (shl (+ w (+ 48 (- u (* e 10)))) 8))
                          (setq u e)
                          (setq k (+ k 1))))
                       (ptr-write-u64 o 0 (+ w (+ 48 u)))
                       (setq o (+ o k))
                       (setq phase 1)))))
                  ((vw-class-is vectorlike k obj)
                   (seq
                    (setq s (vw-addr vectorlike obj))
                    (setq k (logand (ptr-read-u64 s 0) 63))
                    (cond
                     ((= k 3) (setq c -3))
                     ((>= depth 50) (setq c -1))
                     ((= k 8)
                      (seq
                       (setq depth (+ depth 1)) (setq fp (+ fp 320))
                       (ptr-write-u64 fp 0 0)
                       (ptr-write-u64 fp 8 0)
                       (ptr-write-u64 fp 16 (sar (ptr-read-u64 s 0) 8))
                       (ptr-write-u64 fp 24 (+ s 8))
                       (ptr-write-u64 fp 40 0)
                       (ptr-write-u8 o 0 91)
                       (setq o (+ o 1))
                       (setq phase 1)))
                     ((= k 22)
                      (seq
                       ;; The number of entries, the pairs and the hash codes
                       ;; from the table's vector of slots.
                       (setq w (ptr-read-u64 s 8))
                       (setq u 6) (setq e 6) (setq n 1)
                       (if (vw-is vectorlike w)
                           (seq (setq n (ptr-read-u64 w (vw-off vectorlike 32)))
                                (setq u (ptr-read-u64 w (vw-off vectorlike 96)))
                                (setq e (ptr-read-u64 w (vw-off vectorlike 104))))
                         (setq n 0))
                       (if (and (vw-is fixnum n) (and (vw-is vectorlike u) (vw-is vectorlike e)))
                           (seq
                            (setq depth (+ depth 1)) (setq fp (+ fp 320))
                            (ptr-write-u64 fp 0 1)
                            (ptr-write-u64 fp 8 0)
                            (ptr-write-u64 fp 16 (vw-fixnum-sar n))
                            (ptr-write-u64 fp 24 (+ u (vw-off vectorlike 8)))
                            (ptr-write-u64 fp 32 (+ e (vw-off vectorlike 8)))
                            (ptr-write-u64 fp 40 0)
                            (ptr-write-u8 o 0 123)
                            (setq o (+ o 1))
                            (setq phase 1))
                         (setq c -1))))
                     (t (setq c -1)))))
                  ((= k 2)
                   ;; An alist or plist.  E walks it, D is the new frame, U a
                   ;; set of bits for the keys seen, S the address of the next
                   ;; pair, I counts the steps.
                   (if (>= depth 50) (setq c -1)
                     (seq
                      (setq e obj) (setq u 0) (setq i 0)
                      (setq d (+ fp 320))
                      (setq s (+ d 64))
                      (setq k (if (vw-is cons (ptr-read-u64 e (vw-off cons 0))) 2 3))
                      (while (vw-is cons e)
                        (seq
                         (setq w (ptr-read-u64 e (vw-off cons 0)))
                         (setq e (ptr-read-u64 e (vw-off cons 8)))
                         (setq i (+ i 1))
                         (if (= k 2)
                             (if (vw-is cons w)
                                 (seq (setq n (ptr-read-u64 w (vw-off cons 8))) (setq w (ptr-read-u64 w (vw-off cons 0))))
                               (setq i 17))
                           (if (vw-is cons e)
                               (seq (setq n (ptr-read-u64 e (vw-off cons 0))) (setq e (ptr-read-u64 e (vw-off cons 8))))
                             (setq i 17)))
                         ;; An ordinary symbol: kind 4 or 16, its name a string.
                         (if (if (< i 17) (vw-is symbol w) 0)
                             (seq
                              (setq top (logand (ptr-read-u64 w (vw-off symbol 0)) 63))
                              (if (if (or (= top 4) (= top 16))
                                      (vw-is string (ptr-read-u64 w (vw-off symbol 8))) 0)
                                  (seq
                                   (setq top (shl 1 (logand (logxor (shr w 4) (shr w 10)) 63)))
                                   (if (= (logand u top) 0) 0
                                     (seq
                                      ;; Perhaps seen: the first of equal keys
                                      ;; counts.
                                      (setq mark (+ d 64))
                                      (while (< mark s)
                                        (seq (if (= (ptr-read-u64 mark 0) w) (setq w 0) 0)
                                             (setq mark (+ mark 16))))))
                                   (if (= w 0) 0
                                     (seq
                                      (setq u (logior u top))
                                      (ptr-write-u64 s 0 w)
                                      (ptr-write-u64 s 8 n)
                                      (setq s (+ s 16)))))
                                (setq i 17)))
                           (setq i 17))
                         (if (= i 17) (setq e 0) 0)))
                      (if (vw-isnt nil e) (setq c -1)
                        (seq
                         (setq depth (+ depth 1))
                         (setq fp d)
                         (ptr-write-u64 fp 0 k)
                         (ptr-write-u64 fp 8 0)
                         (ptr-write-u64 fp 24 (+ d 64))
                         (ptr-write-u64 fp 16 (shr (- s (+ d 64)) 4))
                         (ptr-write-u64 fp 40 0)
                         (ptr-write-u8 o 0 123)
                         (setq o (+ o 1))
                         (setq phase 1))))))
                  ((vw-is nil obj)
                   (seq (ptr-write-u16 o 0 32123) (setq o (+ o 2)) (setq phase 1)))
                  ((vw-is t obj)
                   (seq (ptr-write-u32 o 0 1702195828) (setq o (+ o 4)) (setq phase 1)))
                  (t (setq c -1)))))
               (t
                ;; The string STR from byte SKIP on: S reads, E is its end, O
                ;; writes.  TOP is the last address where a whole word can be
                ;; read: the bytes of a string and its NUL fill whole words.
                (seq
                 (setq n (ptr-read-u64 str (vw-off string 8)))
                 (if (< n 0) (setq n (logand (ptr-read-u64 str (vw-off string 0)) 9223372036854775807)) 0)
                 (cond
                  ((> n 1024) (setq c -6))
                  ((> (+ o (* n 6)) lim) (seq (setq need (+ (* n 6) 128)) (setq c -5)))
                  (t
                   (seq
                    (setq mark o)
                    (setq d excess)
                    (setq s (ptr-read-u64 str (vw-off string 24)))
                    (setq e (+ s n))
                    (setq s (+ s skip))
                    (setq top (- (logand (+ e 8) -8) 8))
                    (ptr-write-u8 o 0 34)
                    (setq o (+ o 1))
                    (while (< s e)
                      (seq
                       (setq w (if (<= s top) (ptr-read-u64 s 0)
                                 (shr (ptr-read-u64 top 0) (* 8 (- s top)))))
                       (setq u (logand -9187201950435737472
                                       (logior (logior w (- w 2314885530818453536))
                                               (logior (- (logxor w 2459565876494606882) 72340172838076673)
                                                       (- (logxor w 6655295901103053916) 72340172838076673)))))
                       (cond
                        ((= (logand u 255) 0)
                         (seq
                          (ptr-write-u64 o 0 w)
                          (setq k 8)
                          (if (= u 0) 0
                            (seq
                             (setq k 0)
                             (if (= (logand u 4294967295) 0) (seq (setq u (shr u 32)) (setq k 4)) 0)
                             (if (= (logand u 65535) 0) (seq (setq u (shr u 16)) (setq k (+ k 2))) 0)
                             (if (= (logand u 255) 0) (setq k (+ k 1)) 0)))
                          (setq s (+ s k))
                          (setq o (+ o k))
                          (if (> s e) (seq (setq o (- o (- s e))) (setq s e)) 0)))
                        ((< (logand w 255) 128)
                         ;; An escape sequence.
                         (seq
                          (setq k (logand w 255))
                          (setq s (+ s 1))
                          (setq u (if (or (= k 34) (= k 92)) k
                                    (if (= k 10) 110
                                      (if (= k 9) 116
                                        (if (= k 13) 114
                                          (if (= k 8) 98 (if (= k 12) 102 0)))))))
                          (if (= u 0)
                              (seq
                               (ptr-write-u32 o 0 808482140)
                               (ptr-write-u8 o 4 (+ 48 (shr k 4)))
                               (setq k (logand k 15))
                               (ptr-write-u8 o 5 (if (< k 10) (+ k 48) (+ k 55)))
                               (setq o (+ o 6)))
                            (seq
                             (ptr-write-u16 o 0 (+ 92 (shl u 8)))
                             (setq o (+ o 2))))))
                        ;; Two characters of three bytes, in a multibyte string.
                        ((if (if (<= (+ s 6) e) (> (ptr-read-u64 str (vw-off string 8)) 0) 0)
                             (if (= (logand w 211934905417968) 141291010687200)
                                   (seq
                                    (setq u (logand w 137690619919))
                                    (if (or (= (logand u 8207) 0) (= (logand u 8207) 8205)
                                            (= (shr u 24) 0) (= (shr u 24) 8205))
                                        0 1))
                                 0) 0)
                         (seq (ptr-write-u64 o 0 w)
                              (setq s (+ s 6)) (setq o (+ o 6)) (setq excess (+ excess 4))))
                        (t
                         ;; K: the length of a well formed character, else 0.
                         (seq
                          (setq k (if (= (logand w 12632304) 8421600)
                                      (seq (setq u (logand w 8207))
                                           (if (or (= u 0) (= u 8205)) 0 3))
                                    (if (= (logand w 49376) 32960)
                                        (if (>= (logand w 255) 194) 2 0)
                                      (if (= (logand w 3233857784) 2155905264)
                                          (seq (setq u (+ (shl (logand w 7) 2) (logand (shr w 12) 3)))
                                               (if (and (> u 0) (<= u 16)) 4 0))
                                        0))))
                          (if (or (= k 0) (< (ptr-read-u64 str (vw-off string 8)) 0))
                              (seq (setq o mark) (setq excess d) (setq s e) (setq c -6))
                            (seq
                             (ptr-write-u32 o 0 (logand w 4294967295))
                             (setq s (+ s k))
                             (setq o (+ o k))
                             (setq excess (+ excess (- k 1))))))))))
                    (if (= c 0)
                        (seq
                         (ptr-write-u16 o 0 14882)
                         (setq o (+ o (if (= phase 2) 2 1)))
                         (setq phase (if (= phase 2) 0 1)))
                      0))))))))
            (ptr-write-u64 box 16 (- o (ptr-read-u64 box 8)))
            (ptr-write-u64 j 24 depth)
            (cond
             ((= c -2) (setq go 0))
             ((= c -5) (nl_json_write_room j need))
             ((= c -1) (seq (nl_json_write_slow j obj) (setq phase 1)))
             ((= c -3)
              (seq
               (setq u (nl_float_bits obj))
               (if (= (logand (shr u 52) 2047) 2047) (nl_json_write_error j 9 obj)
                 (nl_json_write_float j obj u))
               (setq phase 1)))
             (t
              (if (and (= c -7) (= (m5_string_tag_p (nl_val_tag str)) 0))
                  (nl_json_write_error j 2 str)
                (seq
                 (nl_json_write_string j str skip)
                 (if (= (ptr-read-u64 j 16) 0)
                     (if (= phase 2) (seq (nl_json_write_byte j 58) (setq phase 0))
                       (setq phase 1))
                   0)))))
            (if (= (ptr-read-u64 j 16) 0) 0 (setq go 0))))
         (ptr-write-u64 j 32 (+ (ptr-read-u64 j 32) excess)))))
    ;; A value which may be a legacy view.  A container goes to the loop
    ;; above; its elements come back here only from a container which that
    ;; loop declined.
    (defun nl_json_write_value (j object0)
      (let* ((object (nl_word_canon object0)) (tag (nl_val_tag object)))
        (if (if (= (ptr-read-u64 j 72) 1) (or (= tag 7) (= tag 8) (= tag 22)) 0)
            (nl_json_write_run j object)
          (nl_json_write_slow j object))))
    ;; Transfer ownership of the builder's bytes to a rooted byte carrier.
    ;; The bit vector is private to the insertion wrapper and is never
    ;; returned by json-insert.
    (defun nl_json_write_packet (j lasting)
      (let* ((box (nl_json_write_box j))
             (size (ptr-read-u64 box 16))
             ;; A mapping stays with the writer: copy it if the packet has to
             ;; outlive the next call or another thread may take the mapping.
             (copy (if (= (ptr-read-u64 j 80) 0) 0
                     (if (= lasting 1) 1
                       (if (= (nl_json_write_keep_p (ptr-read-u64 j 80)) 1) 0 1))))
             (data (if (= copy 0) (ptr-read-u64 box 8) (alloc-bytes size 8)))
             (body (nl_bv_write_sexp_w
                    0 (nl_bv_write_box (alloc-bytes (vw-slot) 8) data size (* size 8))))
             (n (- size (ptr-read-u64 j 32))))
        (seq
         (if (= copy 0) 0 (nl_gb_mcopy (ptr-read-u64 box 8) data size))
         (wf_bytecode_w_cons2 body (vw-fixnum-shl n)))))
    (defun nl_json_insert_bytes_w (args _env)
      (let* ((buffer (nl_gb_record (wf_arg_word args 0)))
             (packet (wf_arg_word args 1)))
        (if (or (= buffer 0) (/= (nl_val_tag packet) 7)) (vw-nil)
          (let* ((r (vw-addr vectorlike buffer)) (body (nl_cons_car_word packet))
                 (chars (nl_cons_cdr_word packet)))
            (if (or (/= (nl_val_tag body) 10) (vw-isnt fixnum chars)
                    (= (nl_gb_ok r) 0) (/= (ptr-read-u64 r 104) (vw-nil))) (vw-nil)
              (let* ((bytes (nl_word_payload body)) (size (ptr-read-u64 bytes 16))
                     (unicode (vw-fixnum-sar chars))
                     (uni (if (= (ptr-read-u64 r 32) (vw-nil)) 0 1))
                     (n (if (= uni 1) size unicode)))
                (if (or (<= unicode 0) (> unicode size) (= (nl_gb_grow r size) 0)) (vw-nil)
                  (let* ((h (nl_gb_ok r)) (d (ptr-read-u64 h 24))
                         (at (vw-fixnum-sar (ptr-read-u64 r 112)))
                         (gb (vw-fixnum-sar (ptr-read-u64 r 144))))
                    (seq
                     (nl_gb_mcopy (ptr-read-u64 bytes 8) (+ d gb) size)
                     (wf_dirty_escape)
                     (if (and (= uni 0) (< n size)) (ptr-write-u64 r 136 (vw-t)) 0)
                     (nl_gb_cache_ins r at n size)
                     (ptr-write-u64 r 112 (+ (ptr-read-u64 r 112) (vw-fixnum-scale-shl n)))
                     (ptr-write-u64 r 120 (+ (ptr-read-u64 r 120) (vw-fixnum-scale-shl n)))
                     (ptr-write-u64 r 144 (+ (ptr-read-u64 r 144) (vw-fixnum-scale-shl size)))
                     (ptr-write-u64 r 152 (+ (ptr-read-u64 r 152) (vw-fixnum-scale-shl size)))
                     (vw-fixnum-shl n))))))))))
    (defun nl_json_writer_w (args env)
      (let* ((object (nl_word_canon (wf_arg_word args 0)))
             (options (wf_arg_word args 1))
             ;; t: a packet of its own; a fixnum: one whose bytes are valid
             ;; until the next call, for a caller that inserts them at once.
             (packet (wf_arg_word args 2))
             (mark (nl_root_mark env))
             (roots (nl_root_frame env 4))
             (slot (if (= roots 0) 0 (nl_root_reserve_checked env))))
        (if (= slot 0) (seq (nl_root_release env mark) (vw-nil))
          (let* ((j (frame-alloc-or-heap 88)))
            (seq
             (ptr-write-u64 roots 0 object)
             (ptr-write-u64 roots 8 (nl_word_canon (nl_vector_slot_word options 2)))
             (ptr-write-u64 roots 16 (nl_word_canon (nl_vector_slot_word options 3)))
             (m5_make_builder slot 256 1)
             (ptr-write-u64 j 80 0)
             (ptr-write-u64 j 0 roots)
             (ptr-write-u64 j 8 slot)
             (nl_json_write_take j (nl_json_write_box j))
             (ptr-write-u64 j 16 0)
             (ptr-write-u64 j 24 0)
             (ptr-write-u64 j 32 0)
             (ptr-write-u64 j 40 env)
             (ptr-write-u64 j 48 (nl_val_tag (ptr-read-u64 roots 8)))
             (ptr-write-u64 j 56 (nl_val_tag (ptr-read-u64 roots 16)))
             ;; Depths 0 to 50.
             (ptr-write-u64 j 64 (frame-alloc-or-heap 16320))
             (ptr-write-u64 j 72 (if (or (= (logand (ptr-read-u64 roots 8) 7) 0)
                                         (= (logand (ptr-read-u64 roots 16) 7) 0)
                                         (= (ptr-read-u64 j 48) 19) (= (ptr-read-u64 j 56) 19))
                                     0 1))
             (nl_json_write_value j object)
             (let* ((result
                     (if (= (ptr-read-u64 j 16) 0)
                         (if (or (vw-is t packet) (vw-is fixnum packet)) (nl_json_write_packet j (vw-is t packet))
                           (m5_finish_string_w slot 0 0))
                       (let* ((failure (nl_alloc_vector_uninit 2)))
                         (seq
                          (ptr-write-u64 failure 8 (vw-fixnum-shl (ptr-read-u64 j 16)))
                          (ptr-write-u64 failure 16 (ptr-read-u64 roots 24))
                          (vw-ref vectorlike failure))))))
               (seq (nl_json_write_drop j (nl_json_write_box j))
                    (nl_root_release env mark) result))))))))
  "Build JSON output through the byte workspace and Lisp value accessors.")

(provide 'nelisp-cc-json-writer)
;;; nelisp-cc-json-writer.el ends here
