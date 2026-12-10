;;; par-syntax-entry-indent.el --- Indented Lisp fixture bytes -*- lexical-binding: t; -*-

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents fixture)
    (delete-region (+ (point-min) 8000) (point-max))
    (emacs-lisp-mode)
    (let ((inhibit-message t))
      (indent-region (point-min) (point-max)))
    (let ((bytes (encode-coding-string (buffer-string) 'utf-8-unix))
          (print-escape-nonascii t)
          (line 0))
      (prin1 (list 'byte-count (length bytes)))
      (terpri)
      (dolist (text (split-string bytes "\n" nil))
        (setq line (1+ line))
        (prin1 (list line text))
        (terpri)))))
