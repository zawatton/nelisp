;;; par-syntax-quoted-line-comment.el --- Backward comments through quotes -*- lexical-binding: t; -*-

(require 'python)

(defun par-syntax-quoted-line-comment (name)
  (save-excursion
    (goto-char (point-min))
    (forward-line 1)
    (let ((case-fold-search t))
      (string-match "\\(a\\)\\(b\\)" "aB")
      (prin1 (list name (forward-comment -1) (point) (match-data))))
    (terpri)))

(with-temp-buffer
  (python-mode)
  (setq-local syntax-propertize-function nil)
  (insert (make-string 192 ?\s) "a = 'value' # author's note\ntail\n")
  (let* ((open (+ (point-min) 192 4))
         (descriptor (string-to-syntax "\""))
         (parse-sexp-lookup-properties t))
    (put-text-property open (1+ open) 'syntax-table descriptor)
    (par-syntax-quoted-line-comment 'quoted-comment)
    (let ((inhibit-modification-hooks t))
      (put-text-property open (1+ open) 'syntax-table (string-to-syntax "|")))
    ;; Clear the public cache explicitly in both engines.  The internal
    ;; parser checkpoint still needs to observe the silent property edit.
    (syntax-ppss-flush-cache open)
    (par-syntax-quoted-line-comment 'string-fence)
    (let ((parse-sexp-lookup-properties nil))
      (par-syntax-quoted-line-comment 'ignore-property))
    (par-syntax-quoted-line-comment 'restored-property)
    (put-text-property open (1+ open) 'syntax-table descriptor)
    (par-syntax-quoted-line-comment 'descriptor-restored)
    (let ((replacement (copy-syntax-table)))
      (modify-syntax-entry ?# "." replacement)
      (with-syntax-table replacement
        (par-syntax-quoted-line-comment 'different-table)))
    (par-syntax-quoted-line-comment 'table-restored)))
