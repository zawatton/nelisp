;;; par-regexp-point-limit.el --- \\= with boundaries, searching backward  -*- lexical-binding: t; -*-
(with-temp-buffer (insert "ab cd-ef  gh") (dolist (re '("\\=\\>" "\\=\\_>" "\\=\\B" "\\=c" "\\>\\=" "b\\>\\=" "\\=\\<" "\\=\\_<" "\\=\\<c" "\\=\\b" "\\=" "\\<" "\\(?:\\=\\)\\<" "\\<\\="))
 (dolist (p '(1 2 4 7 11)) (goto-char p) (princ (format "%S %d %S %S\n" re p (re-search-backward re 1 t) (progn (goto-char p) (re-search-backward re nil t)))))))
