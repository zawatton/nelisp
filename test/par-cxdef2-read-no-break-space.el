;;; par-cxdef2-read-no-break-space.el --- reader whitespace parity -*- lexical-binding: t; -*-

;; NeLisp prebuilt parity runs need the checkout tokenizer definition.
(when (boundp (intern "nelisp-version"))
  (load (expand-file-name "../lisp/nelisp-stdlib-reader.el"
                       (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(prin1 (list (intern "example") (car (read-from-string "x\u00a0y"))))
(terpri)
(prin1 (list (intern "neighbors") (car (read-from-string "x y")) (car (read-from-string "x\ny")) (car (read-from-string "\u00a0x"))))
(terpri)
(prin1 (condition-case err (signal (intern "error") (list "cxdef2 error case"))
                 (error (list (intern "error") err))))
(terpri)
