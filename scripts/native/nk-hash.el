;;; nk-hash.el --- Shared raw byte hashing -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Raw pointer/count ABI; no allocation, GC or signal. See catalog and reference twins.
(defun nk-hash--byte-forms ()
  "Return unchanged bounded byte-hash words at their original insertion site."
  '((defun nl_ht_str_hash_bytes (p i n step h)
      (if (>= i n)
          h
        (nl_ht_str_hash_bytes
         p (+ i step) n step
         (logand (* (logxor h (heap-read-u8 p i)) 16777619) 2147483647))))
    (defun nl_ht_fold_bytes (h w k)
      ;; K (1-4) low bytes of W, lowest first: h*33+b per byte, masked once.
      (let* ((a (+ (* h 33) (logand w 255))))
        (seq
         (if (> k 1) (setq a (+ (* a 33) (logand (shr w 8) 255))) 0)
         (if (> k 2) (setq a (+ (* a 33) (logand (shr w 16) 255))) 0)
         (if (> k 3) (setq a (+ (* a 33) (logand (shr w 24) 255))) 0)
         (logand a 2147483647))))
    (defun nl_ht_fold_tail (h w k)
      ;; K (1-7) low bytes of W, lowest first; equals two nl_ht_fold_bytes.
      (let* ((a (+ (* h 33) (logand w 255))))
        (seq
         (if (> k 1) (setq a (+ (* a 33) (logand (shr w 8) 255))) 0)
         (if (> k 2) (setq a (+ (* a 33) (logand (shr w 16) 255))) 0)
         (if (> k 3) (setq a (+ (* a 33) (logand (shr w 24) 255))) 0)
         (if (> k 4) (setq a (+ (* a 33) (logand (shr w 32) 255))) 0)
         (if (> k 5) (setq a (+ (* a 33) (logand (shr w 40) 255))) 0)
         (if (> k 6) (setq a (+ (* a 33) (logand (shr w 48) 255))) 0)
         (logand a 2147483647))))
    (defun nl_ht_hash_words (p begin end h)
      ;; Unaligned x86 loads stay within the string. Fold each full word so
      ;; both halves affect our nonnegative stored hash; finish a short tail.
      (let ((i begin))
        (seq
         (while (<= (+ i 8) end)
           (let ((word (heap-read-u64 p i)))
             (seq (setq h (logand (+ (* h 33) (logxor word (shr word 32))) 2147483647))
                  (setq i (+ i 8)))))
         ;; hash3: fold the 1-7 tail bytes from one word load instead of one
         ;; byte load and mask per byte.  Horner without intermediate masks
         ;; equals the per-byte masked fold modulo 2^31 (the mask is a ring
         ;; homomorphism), and at most 4 unmasked steps stay below 2^52.
         (if (< i end)
             (let* ((t0 (- end i)) (w 0) (have 0))
               (seq
                (if (>= end 8)
                    ;; In bounds: the word ending at END, tail bytes first.
                    (seq (setq w (shr (ptr-read-u64 p (- end 8)) (* 8 (- 8 t0))))
                         (setq have 1))
                  ;; Whole string shorter than a word: load at P only when the
                  ;; 8 bytes cannot cross a page.
                  (if (<= (logand (+ p i) 4095) 4088)
                      (seq (setq w (ptr-read-u64 p i)) (setq have 1)) 0))
                (if (= have 1)
                    ;; hash4: all 1-7 tail bytes in one unmasked Horner pass
                    ;; (the value of the two `nl_ht_fold_bytes' folds it replaces)
                    ;; (imul wraps mod 2^64, 2^31 divides it), masked once.
                    (setq h (nl_ht_fold_tail h w t0))
                  (while (< i end)
                    (seq (setq h (logand (+ (* h 33) (heap-read-u8 p i)) 2147483647))
                         (setq i (+ i 1))))))) 0)
         h)))
    (defun nl_ht_str_hash_raw (p n)
      ;; The hash of N bytes at P; the one definition every string key uses,
      ;; so puthash/gethash/remhash/rehash/maphash/sxhash-equal agree.
      (if (<= n 128) (nl_ht_hash_words p 0 n 2166136261)
        ;; Retain the bounded sampling policy for large keys. Only the
        ;; first/last blocks change from byte recursion to word loads.
        (nl_ht_hash_words p (- n 32) n
          (nl_ht_str_hash_bytes p 32 (- n 32) (+ (/ (- n 64) 128) 1)
            (nl_ht_hash_words p 0 32
              (logand (* (logxor 2166136261 n) 16777619) 2147483647))))))))
(nk-registry-register 'hash-bytes #'nk-hash--byte-forms)
(provide 'nk-hash)
