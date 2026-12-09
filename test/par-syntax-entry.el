;;; syntax-entry1-par.el --- Syntax-table selection parity  -*- lexical-binding: t; -*-

(let ((compiled (byte-compile '(lambda (char) (char-syntax char)))))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ";\n")
    (prin1 (list 'mode-newline (funcall #'char-syntax ?\n)
                 (funcall compiled ?\n) (syntax-after 2)))
    (terpri))
  (with-temp-buffer
    (let* ((parent (make-syntax-table))
           (child (make-syntax-table parent))
           (other (generate-new-buffer " *syntax-other*")))
      (unwind-protect
          (progn
            (insert "x")
            (set-syntax-table child)
            (let ((initial (funcall compiled ?x)))
              (modify-syntax-entry ?x "(" parent)
              (let ((from-parent (funcall compiled ?x)))
                (aset child ?x (string-to-syntax "_"))
                (let ((from-child (funcall compiled ?x)))
                  (aset child ?x (string-to-syntax "."))
                  (put-text-property 1 2 'syntax-table (string-to-syntax "_"))
                  (prin1 (list 'switch-and-mutate initial from-parent from-child
                               (with-current-buffer other (funcall compiled ?x))
                               (funcall compiled ?x)
                               (let ((parse-sexp-lookup-properties t)) (syntax-after 1))
                               (let ((parse-sexp-lookup-properties nil)) (syntax-after 1))))
                  (terpri)))))
        (kill-buffer other)))))

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert-file-contents fixture)
    (delete-region (+ (point-min) 8000) (point-max))
    (let ((inhibit-message t)) (indent-region (point-min) (point-max)))
    (prin1 (list 'elisp-indentation (buffer-size) (md5 (buffer-string))))
    (terpri)))
