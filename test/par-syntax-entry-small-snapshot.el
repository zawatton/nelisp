;;; par-syntax-entry-small-snapshot.el --- Search state after a short parse -*- lexical-binding: t; -*-

(defun par-syntax-entry-small-snapshot-search (case from fold)
  (let ((case-fold-search fold))
    (string-match "\\(x\\)\\(Y\\)" "xY")
    (let ((saved (match-data)))
      (parse-partial-sexp from (+ from 5))
      (let ((preserved (equal saved (match-data))))
        (goto-char from)
        (prin1 (list case preserved
                     (re-search-forward "\\(alpha\\)\\|\\(beta\\)" nil t)
                     (mapcar (lambda (value)
                               (if (markerp value)
                                   (list (marker-position value)
                                         (eq (marker-buffer value) (current-buffer)))
                                 value))
                             (match-data))))
        (terpri)))))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert (make-string 8192 ?\s) "Alpha beta\n")
  (let ((from (- (point-max) 11)))
    (par-syntax-entry-small-snapshot-search 'folded from t)
    (par-syntax-entry-small-snapshot-search 'sensitive from nil)
    (goto-char from)
    (delete-char 1)
    (insert "a")
    (par-syntax-entry-small-snapshot-search 'after-edit from nil)))
