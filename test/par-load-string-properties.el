;;; -*- lexical-binding: t -*-
;; Text properties of string literals survive `load'.
(let ((file (make-temp-file "load-props" nil ".el"
                            ";;; -*- lexical-binding: t -*-
(setq par-a #(\"abcd\" 1 3 (display (raise 0.5))))
(defun par-f () (list #(\"ab\" 0 2 (x 1)) #(\"cd\" 0 1 (y (2 3)))))
(defvar par-b (par-f))
")))
  (load file nil t t)
  (prin1 (list par-a (par-f) par-b))
  (terpri)
  (delete-file file))
