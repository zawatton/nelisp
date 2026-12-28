;;; par-cxdef1-regexp-plain-unibyte-wide-case.el --- unibyte wide case image -*- lexical-binding: t; -*-
(let ((table (copy-case-table (standard-case-table)))
      (old (current-case-table)))
  (unwind-protect
      (progn
        (aset table ?x ?か)
        (aset table ?か ?x)
        (dotimes (i 3) (set-char-table-extra-slot table i nil))
        (set-case-table table)
        (let ((case-fold-search t)
              (text (unibyte-string ?x)))
          (prin1
           (list
            (string-match "x" text)
            (string-match "か" text)
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert text)
              (goto-char 1)
              (let ((forward (re-search-forward "x" nil t)))
                (goto-char (point-max))
                (list forward (re-search-backward "x" nil t))))
            (condition-case err
                (search-forward 7 nil t)
              (error (list 'error (car err) (cdr err)))))))
        (terpri))
    (set-case-table old)))
