;;; par-regexp-fold-buffer.el --- Case folding in buffer search -*- lexical-binding: t; -*-

(defun par-fold-buffer-search (pattern text &optional large native)
  (with-temp-buffer
    (insert text)
    (when large (insert (make-string 8192 ?x)))
    (goto-char (point-min))
    (let* ((case-fold-search t)
           (result (re-search-forward pattern nil t)))
      (list result (and result (match-data t))
            (and native
                 (if (fboundp 'nelisp--rx-exec)
                     (let ((subject (nlre--nat-searchable-text nelisp--current-buffer pattern)))
                       (and (or (aref nelisp--current-buffer 15)
                                (eq subject nelisp--current-buffer)) t))
                   t))))))

;; Each literal uses the standard table's actual equivalence cycle.
(dolist (row '(("σ" "Σ") ("я" "Я") ("ı" "I") ("ß" "ẞ") ("日" "日")))
  (prin1 (cons row (par-fold-buffer-search
                   (concat "^" (car row)) (cadr row) t t)))
  (terpri))

(prin1 (cons 'dot (par-fold-buffer-search "^.*X" "日本語x\n" t t)))
(terpri)
(prin1 (cons 'class-backref
             (par-fold-buffer-search "^\\([[:upper:]]+\\) \\1" "Hello hELLO")))
(terpri)

(with-temp-buffer
  (let ((table (copy-case-table (standard-case-table))))
    (set-char-table-range table ?X ?q)
    (set-char-table-extra-slot table 0 nil)
    (set-char-table-extra-slot table 1 nil)
    (set-char-table-extra-slot table 2 nil)
    (with-case-table table
      (insert "q")
      (goto-char (point-min))
      (prin1 (list 'custom
                   (let ((case-fold-search nil)) (re-search-forward "^X" nil t))
                   (let ((case-fold-search t)) (re-search-forward "^X" nil t))))
      (terpri))))

(let ((completion-ignore-case nil)
      (completion-regexp-list nil)
      (original (symbol-function 'compare-strings))
      (calls 0)
      matches common wide)
  (unwind-protect
      (progn
        (fset 'compare-strings (lambda (&rest args)
                                 (setq calls (1+ calls))
                                 (apply original args)))
        (setq matches (all-completions "org-" '("org-a" "org-b" "other" "or"))
              common (try-completion "org-" '("org-arch" "org-archive"))
              wide (all-completions "日本" '("日本語" "日本酒" "日光"))))
    (fset 'compare-strings original))
  (prin1 (list 'long-prefix matches common wide (zerop calls)))
  (terpri))

(let* ((prefix (concat "x" (unibyte-string 255)))
       (raw-name (concat (string-as-multibyte prefix) "-raw"))
       (wide-name "xÿ-wide"))
  (prin1 (list 'mixed-prefix
               (mapcar (lambda (name) (eq name raw-name))
                       (all-completions prefix (list raw-name wide-name)))))
  (terpri))
