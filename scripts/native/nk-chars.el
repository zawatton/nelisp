;;; nk-chars.el --- Shared native Unicode facts and character words -*- lexical-binding: t; -*-
;; Host constructors only: loading this module executes no target memory access.
(require 'cl-lib)
(require 'nelisp-native-char-layout)
(require 'nelisp-stdlib-unicode)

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
    ;; NK: nk_chars_extra_slot_native -- Read an existing native extra slot.
    ;; ARGS: tb=native char-table WORD (tag 9); n=raw slot index.
    ;; RETURNS: WORD, nil out of range. EFFECTS: reads only; no allocation/GC.
    ;; COST: O(1). GNU: chartab.c extra slots. REF: rxn-extra-slot.
    ;; ABI: nk-v1; exact extraction of the string casing accessor.
    (defun nk_chars_extra_slot_native (tb n)
      (let* ((box (nl_word_payload tb)))
        (if (>= (+ n 1) (heap-read-u64 box 72)) 3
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
    ;; ARGS: table=case-table WORD; mode=0 downcase/1 upcase.
    ;; RETURNS: table WORD, nil if repair is needed. EFFECTS: reads only.
    ;; GNU: casefiddle.c live derived tables. REF: rxn-case-table.
    ;; ABI: nk-v1; shared by string casing and character classification.
    (defun nk_chars_case_table (table mode)
      (if (= (nl_val_tag table) 9)
          (if (= (nl_val_tag (nk_chars_extra_slot_native table 1)) 0) 3
            (if (= mode 1) (nk_chars_extra_slot_native table 0) table))
        (if (= (bf_nemacs_char_table_owned_vector_p table) 1)
            (let* ((extra (nl_vector_slot_word table 6)))
              (if (and (= (nl_val_tag extra) 8) (> (vector-len extra) 1)
                       (/= (nl_val_tag (nl_vector_slot_word extra 1)) 0))
                  (if (= mode 1) (nl_vector_slot_word extra 0) table)
                3)) 3)))
    ;; NK: nk_chars_posix -- GNU wide character classes with explicit owners.
    ;; ARGS: raw c/mask/fold; syntax/canonical/case-owner WORDs; env.
    ;; RETURNS: 0/1, -2 unsupported. PRE: c>=128. No allocation/GC.
    ;; COST: shared property/syntax/case lookups. REF: rxn-posix.
    ;; ABI: nk-v1; no regexp scratch offsets or program representation.
    (defun nk_chars_posix (c mask fold syntax canon case-owner env)
      (if (>= c 4194176) 0
        (let* ((ch (if (or (= fold 0) (= canon 3)) c (nk_chars_fold canon c env)))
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
                 (if (or (= down 3) (= up 3)) (setq status -2)
                   (let* ((lower (nk_chars_fold down c env)) (upper (nk_chars_fold up c env)))
                     (if (or (< lower 0) (< upper 0)) (setq status -2)
                       (if (if (= fold 1) (or (/= c lower) (/= c upper))
                             (or (and (/= (logand mask 8) 0) (/= c lower))
                                 (and (/= (logand mask 16) 0) (= c lower) (/= c upper))))
                           (setq hit 1) 0))))) 0)
           (if (< status 0) status hit))))))))
   (error "Unknown native character word: %s" name))))

(provide 'nelisp-native-chars)
