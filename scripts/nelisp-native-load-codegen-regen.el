;;; nelisp-native-load-codegen-regen.el --- Refresh the default codegen record -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Run after any change to lisp/nelisp-aot-compiler.el, then regenerate the
;; template pins, because they hash the loader source:
;;   emacs -Q --batch -L lisp -L src -l scripts/nelisp-native-load-codegen-regen.el
;;   emacs -Q --batch -L lisp -L src -l scripts/nelisp-native-template-generate.el
(require 'nelisp-aot-compiler)
(require 'nelisp-native-load)
(let ((file (expand-file-name "../lisp/nelisp-native-load.el"
                              (file-name-directory load-file-name)))
      (settings (nelisp-native-load-codegen-settings))
      (coding-system-for-read 'utf-8-unix) (coding-system-for-write 'utf-8-unix)
      (print-length nil) (print-level nil))
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (goto-char (point-min))
    (search-forward "(defconst nelisp-native-load-default-codegen-settings")
    (let ((start (progn (skip-chars-forward " \n") (point))))
      (forward-sexp 1)
      (delete-region start (point))
      (insert "'" (string-trim (pp-to-string settings))))
    (write-region nil nil file nil 'silent)))
(provide 'nelisp-native-load-codegen-regen)
;;; nelisp-native-load-codegen-regen.el ends here
