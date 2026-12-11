;;; nelisp-value-width.el --- Doc 253 width parameters at emit time -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(eval-and-compile
  (defconst nelisp-value-width--profiles
    '((lp64       :word-bits 64 :pointer-bits 64 :fixnum-bits 62 :tag-bits 3 :ref-align 8)
      (w32-wide   :word-bits 64 :pointer-bits 32 :fixnum-bits 62 :tag-bits 3 :ref-align 8)
      (w32-narrow :word-bits 32 :pointer-bits 32 :fixnum-bits 30 :tag-bits 3 :ref-align 8))
    "Full runtime profiles from Doc 253.
Only LP64 has a backend here.  The W32 rows describe future targets.")

  (dolist (profile nelisp-value-width--profiles)
    (let* ((parameters (cdr profile))
           (word (plist-get parameters :word-bits))
           (pointer (plist-get parameters :pointer-bits))
           (fixnum (plist-get parameters :fixnum-bits))
           (tag (plist-get parameters :tag-bits))
           (align (plist-get parameters :ref-align)))
      ;; Two adjacent fixnum tags share one bit of the heap tag field.
      (unless (and (memq word '(32 64))
                   (= pointer (if (eq (car profile) 'lp64) 64 32))
                   (<= pointer word)
                   (= tag 3)
                   (= align (ash 1 tag))
                   (integerp fixnum)
                   (> fixnum 1)
                   (<= (+ fixnum (1- tag)) word))
        (error "Inconsistent value width profile %S" profile)))))

(defmacro nelisp-value-width-constant (profile parameter)
  "Expand PROFILE's PARAMETER to a literal for the generator.
Fixnum endpoints are derived from the independently specified fixnum bits.
Selecting a row here does not select a runtime backend."
  (let* ((parameters (or (alist-get profile nelisp-value-width--profiles)
                         (error "Unknown value width profile %S" profile)))
         (fixnum-bits (plist-get parameters :fixnum-bits)))
    (pcase parameter
      (:word-bytes (/ (plist-get parameters :word-bits) 8))
      (:pointer-bytes (/ (plist-get parameters :pointer-bits) 8))
      (:word-read (list 'quote (intern (format "ptr-read-u%d"
                                              (plist-get parameters :word-bits)))))
      (:pointer-heap-read (list 'quote (intern (format "heap-read-u%d"
                                                      (plist-get parameters :pointer-bits)))))
      (:fixnum-min (ash -1 (1- fixnum-bits)))
      (:fixnum-max (- -1 (ash -1 (1- fixnum-bits))))
      (:fixnum-limit (ash 1 (1- fixnum-bits)))
      (_ (or (plist-get parameters parameter)
             (error "Unknown value width parameter %S" parameter))))))

(defun nelisp-value-width-lp64-reference-address (word tag)
  "Emit the LP64 address of WORD with the already identified TAG."
  `(- ,word ,tag))

(defun nelisp-value-width-lp64-reference-word (address tag)
  "Emit the LP64 word for aligned ADDRESS and TAG."
  `(+ ,address ,tag))

(provide 'nelisp-value-width)

;;; nelisp-value-width.el ends here
