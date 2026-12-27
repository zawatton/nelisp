;;; par-cxman4-generic-mode-macro.el --- Generic mode macro parity -*- lexical-binding: t; -*-

(define-generic-mode cxman4-generic-one nil '("TODO") nil nil nil)
(define-generic-mode cxman4-generic-two '("#") nil nil nil nil)
(define-generic-mode cxman4-generic-three nil nil nil '("\.cxg\'") nil)
(prin1 (list (with-temp-buffer (cxman4-generic-one) major-mode)
             (with-temp-buffer (cxman4-generic-two) major-mode)
             (with-temp-buffer (cxman4-generic-three) major-mode)))
(terpri)
