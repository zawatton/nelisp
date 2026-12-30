;;; nk-chars.el --- Shared native Unicode facts and character words -*- lexical-binding: t; -*-
;; Host constructors only: loading this module executes no target memory access.
(require 'cl-lib)
(require 'nelisp-native-char-layout)
(require 'nelisp-stdlib-unicode)

(defun nelisp-nk-chars--owner-lookup-form ()
  "One lookup body for legacy owners and owners with an opaque payload."
  `(let* ((tables (nl_vector_slot_word context ,nelisp-nk-table-owner-buffers-slot))
                 (buffer (nk_chars_context_value
                          (nl_vector_slot_word context ,nelisp-nk-table-owner-current-slot) env))
                 (entry (if (= tables (vw-nil)) 0 (nl_ht_find_in tables buffer))))
            (if (> entry 0) (nl_ht_entry_value tables entry)
              (nl_vector_slot_word context ,nelisp-nk-table-owner-default-slot))))

(defvar nelisp-nk-chars--class-bytes nil)
(defun nelisp-nk-chars-unicode-bytes ()
  "GNU category facts as sorted inclusive u32 [lo hi flags] intervals.
The source is the generated GNU table, never a second Unicode database."
  (or nelisp-nk-chars--class-bytes
      (let ((i 0) (rows nil) (table nelisp--unicode-category-ranges))
        (while (< i (length table))
          (let* ((lo (aref table i)) (hi (aref table (1+ i)))
                 (category (aref table (+ i 2)))
                 (bounds (sort (delete-dups
                                (append (list lo (1+ hi))
                                        (cl-remove-if-not
                                         (lambda (c) (and (> c lo) (<= c hi)))
                                         '(9 10 32 33 127 128 160 161 256)))) #'<)))
            (while (cdr bounds)
              (let* ((a (car bounds)) (b (1- (cadr bounds)))
                     (alpha (memq category '(Lu Ll Lt Lm Lo Mn Mc Me Nl)))
                     (flags (+ (if alpha 1 0)
                               (if (or alpha (eq category 'Nd)) 2 0)
                               (if (if (< a 256) (and (> a 32) (or (< a 127) (> a 160)))
                                     (not (memq category '(Zs Zl Zp Cc Cs Cn)))) 512 0)
                               (if (if (< a 256) (and (>= a 32) (or (< a 127) (>= a 160)))
                                     (not (memq category '(Cc Cs Cn)))) 1024 0)
                               (if (or (= a 9) (eq category 'Zs)) 2048 0))))
                (when (>= a 0)
                  (if (and rows (= (nth 2 (car rows)) flags)
                           (= a (1+ (nth 1 (car rows)))))
                      (setcar (cdr (car rows)) b)
                    (push (list a b flags) rows))))
              (setq bounds (cdr bounds))))
          (setq i (+ i 3)))
        (setq rows (nreverse rows))
        (let ((bytes (make-string (+ nelisp-nk-class-table-header-bytes
                                    (* (length rows) nelisp-nk-class-table-stride)) 0))
              (at 0))
          (dolist (word (cons (length rows) (cons 0 (apply #'append rows))))
            (dotimes (j 4) (aset bytes (+ at j) (logand (ash word (* -8 j)) 255)))
            (setq at (+ at 4)))
          (setq nelisp-nk-chars--class-bytes (string-as-unibyte bytes))))))

(defun nelisp-nk-chars-unicode-unit (name)
  "Read-only shared character facts; no heap pointers or mutable cache."
  (nelisp-link-unit-make
   name (list (cons 'rodata (nelisp-nk-chars-unicode-bytes)))
   (list (nelisp-link-symbol "nk_unicode_class_ranges" 0
                             :section 'rodata :bind 'global :type 'object)) nil))

(defun nelisp-nk-chars-form (name)
  "Fetch one native definition at its explicit insertion site."
  (cdr (or
   (assq name
         (mapcar (lambda (form) (cons (cadr form) form))
          `(
    (defun nk_chars_ranges_contains (pairs count c)
      (if (>= (nk_chars_range_index pairs count 8 c) 0) 1 0))
    ;; NK: nk_chars_table_ref -- Read a live native or owned char-table.
    ;; ARGS: table=tagged WORD; c=raw character; env=runtime environment.
    ;; RETURNS: tagged value, 0 if unsupported. PRE: valid character.
    ;; EFFECTS: reads only. COST: bounded char-table depth.
    ;; GNU: character.h CHAR_TABLE_REF.
    ;; REF: tools/ai/rxnative/refvm.el::rxn-table-ref
    ;; ABI: nk-v1; no regexp state or offsets.
    (defun nk_chars_table_ref (table c env)
      (if (= (nl_val_tag table) 9)
          (nl_ct_get_box_w (nl_word_payload table) c 0)
        (if (= (bf_nemacs_char_table_owned_vector_p table) 1)
            (nl_lct_owner_ref table c env) 0)))
    ;; Zero-width assertion OP (16 \\<, 17 \\>, 18 \\b, 19 \\B, 20 \\_<, 21 \\_>) at
    ;; byte POS of N, as GNU wordbeg/wordend/wordbound/notwordbound/symbeg/
    ;; symend (regex-emacs.c): 1 holds, 0 fails, -2 unsupported context.
    ;; \\b holds and \\B fails at either end of the text whatever the neighbour.
    (defun nk_chars_syntax_code (table c env)
      (let* ((entry (nk_chars_table_ref table c env)))
        (if (= entry 0) -2
          (if (= (nl_val_tag entry) 7)
              (let* ((code (nl_cons_car_word entry)))
                (if (= (nl_val_tag code) 2) (logand (nl_word_payload code) 255) -2)) 0))))
    ;; NK: nk_chars_ascii_codes -- `nk_chars_syntax_code' of 0..127 at once.
    ;; ARGS: syntax table WORD; env; OUT=128 bytes.  A byte is the code, or 255
    ;; for an unsupported entry.
    ;; EFFECTS: writes OUT; no GC. COST: one walk of the parents, not one per
    ;; character.  Tables without an owned ASCII node take the single lookup.
    ;; GNU: character.h CHAR_TABLE_REF (own entry, default, parent). ABI: nk-v1.
    (defun nk_chars_ascii_codes (table env out)
      (let* ((c 0) (left 128) (depth 0) (live table))
        (seq
         (while (< c 128) (seq (ptr-write-u8 out c 254) (setq c (+ c 1))))
         (while (and (> left 0) (< depth 64))
           (let* ((cont (if (= (nl_val_tag live) 9) 0
                          (if (= (bf_nemacs_char_table_owned_vector_p live) 1)
                              (nl_lct_owner_contents live env) 0))))
             (if (= cont 0) (setq depth 64)
               (let* ((default (nl_vector_slot_word live 2))
                      (parent (nl_vector_slot_word live 3))
                      (last (= (nl_val_tag parent) 0)))
                 (seq
                  (setq c 0)
                  (while (< c 128)
                    (seq
                     (if (/= (ptr-read-u8 out c) 254) 0
                       (let* ((own (nl_vector_slot_word cont c))
                              (entry (if (= (nl_val_tag own) 0) default own))
                              (tag (nl_val_tag entry)))
                         (if (if (= tag 0) (= last 0) 0) 0
                           (let* ((code (if (= tag 7) (nl_cons_car_word entry) 0)))
                             (seq
                              (ptr-write-u8 out c
                                            (if (/= tag 7) 0
                                              (if (= (nl_val_tag code) 2)
                                                  (logand (nl_word_payload code) 255) 255)))
                              (setq left (- left 1)))))))
                     (setq c (+ c 1))))
                  (setq live parent)
                  (setq depth (+ depth 1)))))))
         (setq c 0)
         (while (if (> left 0) (< c 128) 0)
           (seq (if (/= (ptr-read-u8 out c) 254) 0
                  ;; The walk left c open, so every owned level above
                  ;; the char-table parent it ended on holds nothing for c:
                  ;; that parent answers, without walking the levels again.
                  (let* ((code (nk_chars_syntax_code
                                (if (= (nl_val_tag live) 9) live table) c env)))
                    (ptr-write-u8 out c (if (< code 0) 255 code))))
                (setq c (+ c 1))))
         1)))
    ;; SM points at capture slot 204; slot 465 roots the live syntax table.
    ;; NK: nk_chars_category_member -- Read one category bit from a live set.
    ;; ARGS: set=tagged bool-vector WORD; category=raw index.
    ;; RETURNS: 0/1, -2 unsupported. EFFECTS: reads only; no GC/allocation.
    ;; COST: O(1). GNU: category.h CATEGORY_MEMBER.
    ;; REF: rxn-category-member in tools/ai/rxnative/refvm.el. ABI: nk-v1.
    (defun nk_chars_category_member (set category)
      (if (/= (nl_val_tag set) 10) -2
        (let* ((box (nl_word_payload set)))
          (if (>= category (heap-read-u64 box 0)) -2
            (if (= (logand (heap-read-u8 (heap-read-u64 box 8) (shr category 3))
                           (shl 1 (logand category 7))) 0) 0 1)))))
    ;; NK: nk_chars_category_pairs -- GNU category-pair separation predicate.
    ;; ARGS: left/right=live category sets; pairs=tagged list of category pairs.
    ;; RETURNS: 0/1; -2 unsupported. PRE: valid category pair list.
    ;; EFFECTS: reads only; no allocation/GC. COST: O(number of pairs).
    ;; GNU: category.c word_boundary_p. REF: rxn-category-pairs. ABI: nk-v1.
    (defun nk_chars_category_pairs (left right pairs)
      (let* ((rest pairs) (hit 0))
        (seq
         (while (and (= hit 0) (= (nl_val_tag rest) 7))
           (let* ((pair (nl_cons_car_word rest))
                  (a (nl_cons_car_word pair)) (b (nl_cons_cdr_word pair))
                  (al (if (= a (vw-nil)) 1 (nk_chars_category_member left (nl_word_payload a))))
                  (br (if (= b (vw-nil)) 1 (nk_chars_category_member right (nl_word_payload b))))
                  (bl (if (= b (vw-nil)) 0 (nk_chars_category_member left (nl_word_payload b))))
                  (ar (if (= a (vw-nil)) 0 (nk_chars_category_member right (nl_word_payload a)))))
             (seq
              (if (or (< al 0) (< br 0) (< bl 0) (< ar 0)) (setq hit -2)
                (if (and (= al 1) (= br 1) (= bl 0) (= ar 0)) (setq hit 1) 0))
              (setq rest (nl_cons_cdr_word rest)))))
         hit)))
    ;; NK: nk_chars_interval_value -- Predecessor lookup in parallel WORD vectors.
    ;; ARGS: starts/values=tagged integer vectors; c=raw character.
    ;; RETURNS: raw integer value at greatest start <= c. PRE: nonempty sorted
    ;; starts, same lengths, integer values, starts[0] <= c.
    ;; EFFECTS: reads only; no allocation/GC. COST: O(log length).
    ;; GNU: generated char-script-table runs. REF: rxn-interval-value. ABI: nk-v1.
    (defun nk_chars_interval_value (starts values c)
      (let* ((lo 0) (hi (- (nl_vector_length starts) 1)))
        (seq (while (< lo hi)
               (let* ((mid (/ (+ (+ lo hi) 1) 2)))
                 (if (<= (nl_word_payload (nl_vector_slot_word starts mid)) c)
                     (setq lo mid) (setq hi (- mid 1)))))
             (nl_word_payload (nl_vector_slot_word values lo)))))
    ;; NK: nk_chars_context_value -- Resolve an explicit live variable owner.
    ;; ARGS: value=tagged value or symbol WORD; env=runtime environment.
    ;; RETURNS: value WORD, 0 when void. EFFECTS: reads only; no GC.
    ;; COST: shared symbol-cell lookup. GNU: data.c symbol-value.
    ;; REF: rxn-context-value. ABI: nk-v1; usable by any live character context.
    (defun nk_chars_context_value (value env)
      (if (or (= (nl_val_tag value) 4) (= (nl_val_tag value) 16))
          (let* ((result (nl_sym_find_value_w env value 0)))
            (if (= result (vw-decline)) 0 result)) value))
    ;; NK: nk_chars_buffer_table -- Resolve a buffer's live table owner.
    ;; ARGS: context=table or [default table-map current-buffer-symbol]; env.
    ;; RETURNS: table WORD, 0 unsupported. EFFECTS: no GC; shared
    ;; hash lookup may repair its index after relocation. No private hash logic.
    ;; COST: shared eq-hash lookup. GNU: category.h CATEGORY_TABLE.
    ;; REF: rxn-buffer-table. ABI: nk-v1; descriptor fields declared once.
    (defun nk_chars_buffer_table (context env)
      (if (and (= (nl_val_tag context) 8)
               (= (nl_vector_length context) ,nelisp-nk-table-owner-length))
          ,(nelisp-nk-chars--owner-lookup-form)
        (if (and (= (nl_val_tag context) 8)
                 (= (nl_vector_length context) ,nelisp-nk-table-owner-payload-length)
                 (= (bf_nemacs_char_table_owned_vector_p context) 0))
            ,(nelisp-nk-chars--owner-lookup-form) context)))
    ;; NK: nk_chars_word_boundary -- GNU script/category boundary between words.
    ;; ARGS: raw characters; tagged script/category tables and pair lists; env.
    ;; RETURNS: 0/1, -2 unsupported. EFFECTS: no GC; live owner lookup may
    ;; delegate hash-index repair to the shared hash implementation.
    ;; COST: bounded table depth + pair count. GNU: category.c word_boundary_p.
    ;; REF: rxn-word-boundary. ABI: nk-v1; independent of regexp scratch.
    (defun nk_chars_word_boundary (left right scripts categories combining separating env)
      (let* ((categories (nk_chars_buffer_table categories env))
             (combining (nk_chars_context_value combining env))
             (separating (nk_chars_context_value separating env))
             (runs (if (= (nl_val_tag scripts) 8) (= (nl_vector_length scripts) 2) 0))
             (starts (if (= runs 1) (nl_vector_slot_word scripts 0) (vw-nil)))
             (values (if (= runs 1) (nl_vector_slot_word scripts 1) (vw-nil)))
             (ls (if (= runs 1) (if (> left 1114111) 1
                                     (nl_imm_int (shr (nk_chars_interval_value starts values left) 4)))
                   (nk_chars_table_ref scripts left env)))
             (rs (if (= runs 1) (if (> right 1114111) 1
                                     (nl_imm_int (shr (nk_chars_interval_value starts values right) 4)))
                   (nk_chars_table_ref scripts right env)))
             (lc (nk_chars_table_ref categories left env))
             (rc (nk_chars_table_ref categories right env)))
        (if (or (= ls 0) (= rs 0) (= lc 0) (= rc 0)) -2
          (let* ((same (= ls rs))
                 (hit (nk_chars_category_pairs lc rc (if (= same 1) separating combining))))
            (if (< hit 0) hit (if (= same 1) hit (- 1 hit)))))))
    ;; GNU filters starts through the live canonical case table. In
    ;; particular, Unicode -> ASCII mappings cannot be assumed from downcase
    ;; names or Unicode properties (GNU may leave Kelvin / long s unchanged).
    ;; NK: nk_chars_fold -- Read a character's live canonical case mapping.
    ;; ARGS: table=tagged char-table WORD or nil; c=raw char; env=environment.
    ;; RETURNS: raw canonical character, -2 unsupported. Nil table is identity.
    ;; EFFECTS: reads only; no allocation/GC. COST: bounded table depth.
    ;; GNU: regex-emacs.c TRANSLATE. REF: rxn-fold. ABI: nk-v1.
    (defun nk_chars_fold (table c env)
      (if (= table (vw-nil)) c
        (let* ((value (nk_chars_table_ref table c env)))
          (if (= value 0) -2
            (if (= (nl_val_tag value) 2) (nl_word_payload value) c)))))
    ;; NK: nk_chars_extra_slot_native -- Read an existing native extra slot.
    ;; ARGS: tb=native char-table WORD (tag 9); n=raw slot index.
    ;; RETURNS: WORD, nil out of range. EFFECTS: reads only; no allocation/GC.
    ;; COST: O(1). GNU: chartab.c extra slots. REF: rxn-extra-slot.
    ;; ABI: nk-v1; exact extraction of the string casing accessor.
    (defun nk_chars_extra_slot_native (tb n)
      (let* ((box (nl_word_payload tb)))
        (if (>= (+ n 1) (heap-read-u64 box 72)) (vw-nil)
          (ptr-read-u64 (+ (heap-read-u64 box 56) (* (+ n 1) 32)) 0))))
    ;; NK: nk_chars_range_index -- Find an inclusive raw interval.
    ;; ARGS: data=raw address; count=rows; stride=bytes per row; c=raw char.
    ;; RETURNS: byte offset, -1 absent. PRE: sorted disjoint u32 [lo hi ...].
    ;; EFFECTS: reads only; no allocation/GC. COST: O(log count).
    ;; REF: rxn-range-index. ABI: nk-v1; pairs and property rows share this.
    (defun nk_chars_range_index (data count stride c)
      (let* ((lo 0) (hi (- count 1)) (answer -1))
        (seq (while (<= lo hi)
               (let* ((mid (/ (+ lo hi) 2)) (at (* mid stride)))
                 (if (< c (heap-read-u32 data at)) (setq hi (- mid 1))
                   (if (> c (heap-read-u32 data (+ at 4))) (setq lo (+ mid 1))
                     (seq (setq answer at) (setq lo (+ hi 1))))))) answer)))
    ;; NK: nk_chars_unicode_flags -- Read shared generated GNU category facts.
    ;; ARGS: c=raw character. RETURNS: class bits, 0 outside Unicode.
    ;; EFFECTS: reads only; no allocation/GC. COST: O(log intervals).
    ;; GNU: regex-emacs.c ISALPHA/ISALNUM/ISGRAPH/ISPRINT, character.h.
    ;; REF: rxn-unicode-flags. ABI: nk-v1; reusable outside regexp.
    (defun nk_chars_unicode_flags (c)
      (let* ((data (data-addr nk_unicode_class_ranges))
             (at (nk_chars_range_index
                  (+ data ,nelisp-nk-class-table-header-bytes)
                  (heap-read-u32 data ,nelisp-nk-class-table-count-offset)
                  ,nelisp-nk-class-table-stride c)))
        (if (< at 0) 0
          (heap-read-u32 (+ data ,nelisp-nk-class-table-header-bytes)
                        (+ at ,nelisp-nk-class-table-value-offset)))))
    ;; NK: nk_chars_case_table -- Select a prepared live case map.
    ;; ARGS: table=case-table WORD; mode=0 downcase/1 upcase/2 canonical.
    ;; RETURNS: table WORD, nil if repair is needed. EFFECTS: reads only.
    ;; GNU: casefiddle.c live derived tables. REF: rxn-case-table.
    ;; ABI: nk-v1; shared by string casing and character classification.
    (defun nk_chars_case_table (table mode)
      (if (= (nl_val_tag table) 9)
          (if (= (nl_val_tag (nk_chars_extra_slot_native table 1)) 0) (vw-nil)
            (if (= mode 0) table (nk_chars_extra_slot_native table (- mode 1))))
        (if (= (bf_nemacs_char_table_owned_vector_p table) 1)
            (let* ((extra (nl_vector_slot_word table 6)))
              (if (and (= (nl_val_tag extra) 8) (> (vector-len extra) 1)
                       (/= (nl_val_tag (nl_vector_slot_word extra 1)) 0))
                  (if (= mode 0) table (nl_vector_slot_word extra (- mode 1)))
                (vw-nil))) 3)))
    ;; NK: nk_chars_posix -- GNU wide character classes with explicit owners.
    ;; ARGS: raw c/mask/fold; syntax/canonical/case-owner WORDs; env.
    ;; RETURNS: 0/1, -2 unsupported. PRE: c>=128. No allocation/GC.
    ;; COST: shared property/syntax/case lookups. REF: rxn-posix.
    ;; ABI: nk-v1; no regexp scratch offsets or program representation.
    (defun nk_chars_posix (c mask fold syntax canon case-owner env)
      (let* ((canon (if (= canon 0)
                        (nk_chars_case_table (nk_chars_buffer_table case-owner env) 2)
                      canon)))
      (if (>= c 4194176) 0
        (let* ((ch (if (or (= fold 0) (= canon (vw-nil))) c (nk_chars_fold canon c env)))
               (hit (if (and (/= (logand mask 128) 0) (>= ch 128) (< ch 4194176)) 1 0))
               (status (if (< ch 0) -2 0)))
          (seq
           (if (/= (logand mask 3587) 0)
               (if (/= (logand mask (nk_chars_unicode_flags ch)) 0) (setq hit 1) 0) 0)
           (if (/= (logand mask ,nelisp-nk-class-syntax-mask) 0)
               (let* ((code (if (< ch 0) -2 (nk_chars_syntax_code syntax ch env))))
                 (if (< code 0) (setq status -2)
                   (if (or (and (/= (logand mask 4) 0) (= code 2))
                           (and (/= (logand mask 32) 0) (= code 0))
                           (and (/= (logand mask 64) 0) (/= code 2)))
                       (setq hit 1) 0))) 0)
           (if (/= (logand mask ,nelisp-nk-class-case-mask) 0)
               (let* ((owner (nk_chars_buffer_table case-owner env))
                      (down (nk_chars_case_table owner 0))
                      (up (nk_chars_case_table owner 1)))
                 (if (or (= down (vw-nil)) (= up (vw-nil))) (setq status -2)
                   (let* ((lower (nk_chars_fold down c env)) (upper (nk_chars_fold up c env)))
                     (if (or (< lower 0) (< upper 0)) (setq status -2)
                       (if (if (= fold 1) (or (/= c lower) (/= c upper))
                             (or (and (/= (logand mask 8) 0) (/= c lower))
                                 (and (/= (logand mask 16) 0) (= c lower) (/= c upper))))
                           (setq hit 1) 0))))) 0)
           (if (< status 0) status hit)))))))))
   (error "Unknown native character word: %s" name))))

(provide 'nelisp-native-chars)
