;;; par-load-message.el --- what `load' announces -*- lexical-binding: t; -*-

;; `load' writes these from C to stderr, so run a child and read both streams.
(defun par-said (form)
  (with-temp-buffer
    (call-process (expand-file-name invocation-name invocation-directory)
                  nil t nil "--batch" "-Q" "--eval" (prin1-to-string form))
    (prin1 (replace-regexp-in-string
            "/[^ \n]*/\\(test\\|vendor\\)/" "\\1/" (buffer-string)))
    (terpri)))
(let ((dir (expand-file-name "fixtures" (file-name-directory load-file-name))))
  (dolist (form '((load "par-load-message-src")
                  (load "par-load-message-src" nil t)
                  (load "dom")
                  (load "dom.elc")
                  (load "tabify" nil t)
                  (require 'rot13)
                  (load "par-no-such-library" t)))
    (par-said `(progn (push ,dir load-path) ,form)))
  (par-said `(progn (push ,dir load-path) (load "dom")
                    (with-current-buffer (messages-buffer)
                      (princ (if (string-match-p "Loading dom" (buffer-string)) "logged" "not logged"))))))
