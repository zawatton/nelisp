;;; par-syntax-checkpoint-invalidation.el --- Syntax inputs and edits -*- lexical-binding: t; -*-

(defun par-syntax-checkpoint-parse ()
  (save-excursion (parse-partial-sexp (point-min) (point-max))))

(defun par-syntax-checkpoint-row (&rest values)
  (prin1 values)
  (terpri))

(with-temp-buffer
  (insert (make-string 180 ?\s) "@word")
  (let ((parse-sexp-lookup-properties t))
    (let ((before (par-syntax-checkpoint-parse)))
      (put-text-property 181 182 'syntax-table (string-to-syntax "<"))
      (par-syntax-checkpoint-row 'text-property before
                                 (par-syntax-checkpoint-parse)
                                 (let ((parse-sexp-lookup-properties nil))
                                   (par-syntax-checkpoint-parse))))))

(with-temp-buffer
  (insert "(" (make-string 180 ?\s) "(inner)" (make-string 180 ?\s))
  (let ((wide (par-syntax-checkpoint-parse)))
    (par-syntax-checkpoint-row 'narrowing wide
                               (save-restriction
                                 (narrow-to-region 2 (point-max))
                                 (par-syntax-checkpoint-parse))
                               (par-syntax-checkpoint-parse))))

(with-temp-buffer
  (insert (make-string 180 ?\s) "x")
  (let ((before (par-syntax-checkpoint-parse))
        (replacement (make-syntax-table)))
    (modify-syntax-entry ?x "(" replacement)
    (set-syntax-table replacement)
    (par-syntax-checkpoint-row 'set-syntax-table before
                               (par-syntax-checkpoint-parse))))

(with-temp-buffer
  (let ((table (make-syntax-table))
        (other (generate-new-buffer " *syntax-shared*")))
    (unwind-protect
        (progn
          (set-syntax-table table)
          (insert (make-string 180 ?\s) "x")
          (let ((before (par-syntax-checkpoint-parse)))
            (with-current-buffer other
              (set-syntax-table table)
              (modify-syntax-entry ?x "("))
            (par-syntax-checkpoint-row 'shared-table before
                                       (par-syntax-checkpoint-parse))))
      (kill-buffer other))))

(with-temp-buffer
  (let ((parent (make-syntax-table)))
    (set-syntax-table (make-syntax-table parent))
    (insert (make-string 180 ?\s) "λ")
    (let ((before (par-syntax-checkpoint-parse)))
      (modify-syntax-entry ?λ "(" parent)
      (par-syntax-checkpoint-row 'non-ascii-parent before
                                 (par-syntax-checkpoint-parse)))))

(with-temp-buffer
  (insert (make-string 180 ?\s) "word")
  (let ((indirect (make-indirect-buffer (current-buffer) " *syntax-indirect*")))
    (unwind-protect
        (let ((before (par-syntax-checkpoint-parse)))
          (with-current-buffer indirect
            (let ((inhibit-modification-hooks t))
              (goto-char 181)
              (insert "(")))
          (par-syntax-checkpoint-row 'indirect-edit before
                                     (par-syntax-checkpoint-parse)))
      (kill-buffer indirect))))
