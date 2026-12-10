;;; par-syntax-entry-classes.el --- Compiled and direct Lisp syntax classes -*- lexical-binding: t; -*-

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name)))
      (compiled (byte-compile '(lambda (character) (char-syntax character))))
      (direct (symbol-function 'char-syntax)))
  (unless (byte-code-function-p compiled)
    (error "Expected byte-compiled char-syntax"))
  (with-temp-buffer
    (insert-file-contents fixture)
    (emacs-lisp-mode)
    (let ((newline (char-after 9764)))
      (prin1 (list 'newline 9764 newline (funcall direct newline)
                   (funcall compiled newline)))
      (terpri))
    (dolist (character (sort (delete-dups (string-to-list (buffer-string))) #'<))
      (prin1 (list character (funcall direct character) (funcall compiled character)))
      (terpri))))
