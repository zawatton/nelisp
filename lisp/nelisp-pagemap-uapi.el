;;; nelisp-pagemap-uapi.el --- Shared PAGEMAP_SCAN validation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defconst nelisp-pagemap-uapi-arg-bytes 96)
(defconst nelisp-pagemap-uapi-region-capacity 256)
(defconst nelisp-pagemap-uapi-work-bytes 12288)
(defconst nelisp-pagemap-uapi-features #xa000)
(defconst nelisp-pagemap-uapi-scan #xc0606610)
(defconst nelisp-pagemap-uapi-api #xc018aa3f)
(defconst nelisp-pagemap-uapi-register #xc020aa00)
(defconst nelisp-pagemap-uapi-fields
  '((size . 0) (flags . 8) (start . 16) (end . 24) (walk-end . 32)
    (vector . 40) (vector-length . 48) (max-pages . 56)
    (category-inverted . 64) (category-mask . 72) (category-any . 80)
    (return-mask . 88)))

(defmacro nelisp-pagemap-uapi-field (field)
  "Expand FIELD to its UAPI byte offset without runtime lookup."
  (or (cdr (assq field nelisp-pagemap-uapi-fields))
      (error "Unknown PAGEMAP_SCAN field: %S" field)))

(defmacro nelisp-pagemap-uapi-walk-valid-p (walk next end count initial)
  "Validate one scan result, for Lisp and the nonallocating native worker."
  `(and (> ,next ,walk) (<= ,next ,end) (= (logand ,next 4095) 0)
        (>= ,count 0)
        (<= ,count (if ,initial 0 ,nelisp-pagemap-uapi-region-capacity))))

(defmacro nelisp-pagemap-uapi-region-valid-p (walk lo hi next)
  "Validate one returned half-open page region."
  `(and (<= ,walk ,lo) (< ,lo ,hi) (<= ,hi ,next)
        (= (logand ,lo 4095) 0) (= (logand ,hi 4095) 0)))

(provide 'nelisp-pagemap-uapi)
;;; nelisp-pagemap-uapi.el ends here
