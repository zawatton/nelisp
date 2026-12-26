;;; -*- lexical-binding: t -*-
;; A source file without loops: GNU expands its macros while loading, so
;; a macro sees `load-file-name' and a later redefinition does not apply.
(let ((file (make-temp-file "eager" nil ".el" ";;; -*- lexical-binding: t -*-
(defmacro par-eager-m () (list 'quote (and load-file-name t)))
(defun par-eager-f () (par-eager-m))
(defmacro par-eager-n () 1)
(defun par-eager-g () (par-eager-n))
(defmacro par-eager-n () 2)
")))
  (load file nil t)
  (prin1 (list (par-eager-f) (par-eager-g))) (terpri)
  (delete-file file))
