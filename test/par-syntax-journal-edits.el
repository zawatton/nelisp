;;; par-syntax-journal-edits.el --- Parse state after suppressed and indirect edits -*- lexical-binding: t; -*-
(defun syntax-journal-probe (&optional limit)
  (save-excursion (parse-partial-sexp (point-min) (or limit (point-max)))))
(defun syntax-journal-report (label before after)
  (prin1 (list label before after))
  (terpri))

(with-temp-buffer
  (insert (make-string 200 ?\s) "word" (make-string 40 ?\s))
  (let ((reference (syntax-journal-probe 222)))
    (with-silent-modifications
      (goto-char 201)
      (insert "("))
    (syntax-journal-report 'silent-text reference (syntax-journal-probe 222))))

(with-temp-buffer
  (insert (make-string 200 ?\s) "word" (make-string 40 ?\s))
  (let* ((parse-sexp-lookup-properties t)
         (reference (syntax-journal-probe 222)))
    (with-silent-modifications
      (put-text-property 201 202 'syntax-table (string-to-syntax "(")))
    (syntax-journal-report 'silent-property reference (syntax-journal-probe 222))))

(with-temp-buffer
  (insert (make-string 200 ?\s) "word" (make-string 40 ?\s))
  (buffer-enable-undo)
  (goto-char 201)
  (insert "(")
  (let ((reference (syntax-journal-probe 222)))
    (let ((inhibit-modification-hooks t))
      (primitive-undo 1 buffer-undo-list))
    (syntax-journal-report 'undo reference (syntax-journal-probe 222))))

(let ((name (make-temp-file "syntax-journal-" nil nil "(")))
  (unwind-protect
      (with-temp-buffer
        (insert (make-string 200 ?\s) "word" (make-string 40 ?\s))
        (let ((reference (syntax-journal-probe 222)))
          (let ((inhibit-modification-hooks t))
            (goto-char 201)
            (insert-file-contents name))
          (syntax-journal-report 'insert-file reference (syntax-journal-probe 222))))
    (delete-file name)))

(with-temp-buffer
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?/ ". 124b" table)
    (modify-syntax-entry ?* ". 23" table)
    (set-syntax-table table))
  (insert (make-string 200 ?\s) " /x rest")
  (let ((reference (syntax-journal-probe 204)))
    (let ((inhibit-modification-hooks t))
      (goto-char 203)
      (delete-char 1)
      (insert "*"))
    (syntax-journal-report 'comment-lookahead reference (syntax-journal-probe))))

(with-temp-buffer
  (insert (make-string 200 ?\s) "word" (make-string 40 ?\s))
  (let ((parse-sexp-lookup-properties t)
        (descriptor (string-to-syntax "(")))
    (put-text-property 201 202 'syntax-table descriptor)
    (let ((reference (syntax-journal-probe 222)))
      (setcar descriptor 2)
      (syntax-journal-report 'mutated-descriptor reference (syntax-journal-probe 222)))))

(dolist (character '(?x ?λ))
  (with-temp-buffer
    (let ((table (make-syntax-table))
          (descriptor (cons 2 nil)))
      (aset table character descriptor)
      (set-syntax-table table)
      (insert (make-string 200 ?\s) character)
      (let ((reference (syntax-journal-probe)))
        (setcar descriptor 4)
        (syntax-journal-report character reference (syntax-journal-probe))))))

(with-temp-buffer
  (let ((table (make-syntax-table))
        (descriptor (cons 2 nil)))
    (aset table ?x descriptor)
    (set-syntax-table table)
    (insert (make-string 200 ?\s) "x")
    (let ((original (syntax-journal-probe)))
      (setcdr descriptor descriptor)
      (let ((circular (syntax-journal-probe)))
        (setcar descriptor 4)
        (syntax-journal-report 'circular-descriptor (list original circular)
                               (syntax-journal-probe))))))

(with-temp-buffer
  (insert "(" (make-string 230 ?x))
  (let ((before (syntax-journal-probe 222)))
    (let ((inhibit-modification-hooks t)
          (marker (copy-marker 222)))
      (erase-buffer)
      (let ((marker-after-erase (marker-position marker)))
        (insert (make-string 230 ?\s))
        (let ((erased (syntax-journal-probe 222)))
          (goto-char 201)
          (insert "\"")
          (syntax-journal-report 'erase-and-reuse (list before erased marker-after-erase)
                                 (syntax-journal-probe 222)))))))
