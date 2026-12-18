;;; nk-text.el --- Shared contiguous/gap native text words -*- lexical-binding: t; -*-
;; Raw scalar ABI and GNU/ref contracts are attached to the definitions below.
(require 'nelisp-native-text-layout)
(defun nelisp-nk-text-form (name)
  "Fetch one shared native text definition at its explicit insertion site."
  (let ((entry (assq name (mapcar (lambda (form) (cons (cadr form) form))
                                 `(
    ;; A negative subject pointer names a 24-byte descriptor in scratch:
    ;; physical data, logical gap byte, gap size. Positive pointers retain
    ;; the string path. All program positions remain logical byte offsets.
    ;; NK: nk_text_read_u8 / read_u64 / decode / count_chars
    ;; ARGS: tp=positive contiguous address or negative gap descriptor address;
    ;; pos/end/lim=logical byte offsets. Descriptor: base,gap-byte,gap-size u64s.
    ;; RETURNS: raw byte/word, (character<<3)|width, or character count.
    ;; PRE: readable bounded text; gap lies between characters.
    ;; EFFECTS: reads only; no allocation, GC or retained pointers.
    ;; COST: O(1) except count_chars O(end-pos).
    ;; GNU: character.h STRING_CHAR_AND_LENGTH, including byte8/five-byte forms.
    ;; REF: tools/ai/rxnative/refvm.el::rxn-decode
    ;; ABI: nk-v1; scalar raw arguments/results; decode returns -1 on truncation.
    (defun nk_text_read_u8 (tp pos)
      (if (> tp 0) (heap-read-u8 tp pos)
        (let* ((d (- 0 tp)) (gap (ptr-read-u64 d ,nelisp-nk-text-gap-byte-offset)))
          (heap-read-u8 (ptr-read-u64 d ,nelisp-nk-text-base-offset)
                        (if (< pos gap) pos (+ pos (ptr-read-u64 d ,nelisp-nk-text-gap-size-offset)))))))
    (defun nk_text_read_u64 (tp pos)
      (if (> tp 0) (ptr-read-u64 tp pos)
        (let* ((d (- 0 tp)) (gap (ptr-read-u64 d ,nelisp-nk-text-gap-byte-offset))
               (base (ptr-read-u64 d ,nelisp-nk-text-base-offset)) (size (ptr-read-u64 d ,nelisp-nk-text-gap-size-offset)))
          (if (<= (+ pos 8) gap) (ptr-read-u64 base pos)
            (if (>= pos gap) (ptr-read-u64 base (+ pos size))
              (let* ((i 0) (word 0))
                (seq (while (< i 8)
                       (seq (setq word (logior word (shl (nk_text_read_u8 tp (+ pos i)) (* i 8))))
                            (setq i (+ i 1)))) word)))))))
    (defun nk_text_decode (tp pos lim)
      (if (> tp 0) (nl_gb_dec tp pos lim)
        (let* ((d (- 0 tp)) (gap (ptr-read-u64 d ,nelisp-nk-text-gap-byte-offset))
               (size (ptr-read-u64 d ,nelisp-nk-text-gap-size-offset)) (base (ptr-read-u64 d ,nelisp-nk-text-base-offset)))
          ;; A character never crosses the physical gap.
          (if (< pos gap) (nl_gb_dec base pos (if (< lim gap) lim gap))
            (nl_gb_dec base (+ pos size) (+ lim size))))))
    (defun nk_text_count_chars (tp pos end)
      (if (> tp 0) (nl_gb_leads tp pos end)
        (let* ((d (- 0 tp)) (gap (ptr-read-u64 d ,nelisp-nk-text-gap-byte-offset))
               (size (ptr-read-u64 d ,nelisp-nk-text-gap-size-offset)) (base (ptr-read-u64 d ,nelisp-nk-text-base-offset)))
          (if (<= end gap) (nl_gb_leads base pos end)
            (if (>= pos gap) (nl_gb_leads base (+ pos size) (+ end size))
              (+ (nl_gb_leads base pos gap) (nl_gb_leads base (+ gap size) (+ end size)))))))))))))
    (unless entry (error "Unknown native text word: %S" name))
    (cdr entry)))
