;;; nk-layout.el --- Native kit ABI declarations -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'pcase)

;; Declarative only in migration step 2: no production substitutions yet.
(defconst nk-layout-abi 'nk-v1)
(defconst nk-layout-word
  '(:unit bytes :size 8 :fixnum-shift 2 :fixnum-tag 1 :nil 3 :t 7
    :pointer-mask 7 :cons-tag 2 :string-tag 4 :vectorlike-tag 6)
  "Existing LP64 WORD representation; not a layout for legacy views.")

(defun nk-layout-validate-region (size alignment fields)
  "Validate SIZE bytes, power-of-two ALIGNMENT and FIELDS (name offset width).
Offsets and widths are bytes relative to the region's owner base."
  (unless (and (integerp size) (>= size 0)
               (integerp alignment) (> alignment 0)
               (= 0 (logand alignment (1- alignment))))
    (error "Invalid native region dimensions"))
  (let ((end 0) names)
    (dolist (field (sort (copy-sequence fields)
                         (lambda (a b) (< (nth 1 a) (nth 1 b)))))
      (pcase-let ((`(,name ,offset ,width) field))
        (unless (and (symbolp name) (not (memq name names))
                     (integerp offset) (integerp width) (> width 0)
                     (>= offset end) (<= (+ offset width) size)
                     (= 0 (mod offset (min width alignment))))
          (error "Invalid native region field: %S" field))
        (push name names)
        (setq end (+ offset width)))))
  t)

(provide 'nk-layout)
