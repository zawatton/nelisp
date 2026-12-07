;;; par-fill-region1.el --- GNU 31.1 paragraph and mode docstring parity -*- lexical-binding: t; -*-

(require 'easy-mmode)

(defun par-fill-region1--fill (text column prefix double-space justify &optional no-adaptive)
  (with-temp-buffer
    (let ((fill-column column)
          (fill-prefix prefix)
          (adaptive-fill-mode (not no-adaptive))
          (sentence-end-double-space double-space))
      (insert text)
      (fill-region (point-min) (point-max) justify)
      (buffer-substring-no-properties (point-min) (point-max)))))

(let* ((print-escape-newlines t)
       (sentences "One ends here.  Two starts here and continues with more ordinary words.")
       (single (par-fill-region1--fill sentences 34 nil nil nil))
       (double (par-fill-region1--fill sentences 34 nil t nil))
       (words "Alpha beta gamma delta epsilon zeta eta theta iota kappa lambda.")
       (ragged (par-fill-region1--fill words 25 nil nil nil))
       (full (par-fill-region1--fill words 25 nil nil 'full))
       (comment (concat ";; This paragraph begins with a prefix.\n"
                        ";; Its second line continues the same paragraph.\n"))
       (prefix (par-fill-region1--fill comment 29 ";; " nil nil t))
       (no-prefix (par-fill-region1--fill comment 29 nil nil nil t)))
  ;; Paired controls catch a filler that ignores spacing, justification, or prefixes.
  (unless (and (not (equal double single)) (not (equal full ragged))
               (not (equal prefix no-prefix)))
    (error "A fill option had no effect"))
  (dolist (row
           (list
            (list 'indented
                  (par-fill-region1--fill
                   (concat "\tAn indented paragraph uses a tab on the first line and extra words.\n\n"
                           "  A second paragraph begins here and wraps on its own lines.\n")
                   32 nil nil nil))
            (list 'prefix prefix)
            (list 'no-prefix no-prefix)
            (list 'sentence-single single)
            (list 'sentence-double double)
            (list 'ragged ragged)
            (list 'full full)
            (list 'cjk
                  (par-fill-region1--fill
                   "日本語の文章をここで折り返します。次の文も途中で折り返されます。\n"
                   18 nil nil nil))))
    (prin1 row)
    (terpri))
  (eval (macroexpand-1
         '(define-minor-mode par-fill-example-mode
            "Toggle the example mode.
The first body line describes the example.
The second body line follows it."))
        t)
  ;; ARG in the docstring suppresses the generated boilerplate.
  (eval (macroexpand-1
         '(define-minor-mode par-fill-explicit-mode
            "Toggle the example mode.
ARG explicitly controls the mode.
This docstring is already complete."))
        t)
  (prin1 (list 'generated-doc (documentation 'par-fill-example-mode t)))
  (terpri)
  (prin1 (list 'explicit-doc (documentation 'par-fill-explicit-mode t)))
  (terpri))
