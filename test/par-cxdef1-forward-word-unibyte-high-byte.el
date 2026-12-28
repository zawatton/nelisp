;;; par-cxdef1-forward-word-unibyte-high-byte.el --- raw byte word boundaries -*- lexical-binding: t; -*-
(when (and (boundp 'nelisp--current-buffer) load-file-name)
  (let ((source (expand-file-name
                 "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                 (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents source)
      (re-search-forward "^(defun emacs-edit--word-constituent-p")
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))
(defun cxdef1-word-probe (text multibyte position count)
  (with-temp-buffer
    (set-buffer-multibyte multibyte)
    (insert text)
    (goto-char position)
    (list (if (fboundp 'emacs-edit--forward-word-lisp)
                (emacs-edit--forward-word-lisp count)
              (forward-word count))
          (point))))
(let ((raw (unibyte-string ?a #xe9 ?b)))
  (prin1
   (list
    ;; Example: a high byte separates two ASCII words in an unibyte buffer.
    (cxdef1-word-probe raw nil 1 1)
    (cxdef1-word-probe raw nil 4 -1)
    ;; Neighboring ASCII and multibyte cases.
    (cxdef1-word-probe "abc" t 1 1)
    (cxdef1-word-probe "aé b" t 1 1)
    ;; Error data.
    (condition-case err (forward-word "bad")
      (error (list 'error (car err) (cdr err))))))
  (terpri))
