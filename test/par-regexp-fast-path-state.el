;;; par-regexp-fast-path-state.el --- Regexp fast-path state parity -*- lexical-binding: t; -*-

(defun par-regexp-fast-path-registers ()
  (mapcar (lambda (entry)
            (if (markerp entry)
                (list 'marker (marker-position entry)
                      (eq (marker-buffer entry) (current-buffer))
                      (marker-insertion-type entry))
              entry))
          (match-data)))

(defun par-regexp-fast-path-search (regexp)
  (goto-char (point-min))
  (let ((hit (re-search-forward regexp nil t)))
    (list hit (point) (par-regexp-fast-path-registers))))

(defun par-regexp-fast-path-row (name &rest results)
  (prin1 (cons name results))
  (terpri))

(let* ((case-fold-search t)
       (file "xxFile.AB")
       (alist '(("\\([a-z]+\\)\\(\\.AB\\)\\'" . mode)))
       (lookup (byte-compile '(lambda (key modes)
                               (let ((mode (assoc-default key modes #'string-match)))
                                 (list mode (match-data))))))
       (original (symbol-function 'string-match))
       (before (funcall lookup file alist))
       changed)
  (unwind-protect
      (progn
        (fset 'string-match
              (lambda (_regexp subject &optional from)
                (funcall original "\\(Fi\\)\\([lE]\\)" subject from)))
        (setq changed (funcall lookup file alist)))
    (fset 'string-match original))
  (par-regexp-fast-path-row 'redefined-function before changed
                           (funcall lookup file alist)))

(with-temp-buffer
  (insert "x日本語。後日本語。後日本語" (make-string 5500 ?a))
  (let* ((regexp (copy-sequence "\\cj+日本語"))
         (before (par-regexp-fast-path-search regexp)))
    (aset regexp 1 ?C)
    (let ((changed (par-regexp-fast-path-search regexp)))
      (aset regexp 1 ?c)
      (par-regexp-fast-path-row 'mutated-regexp before changed
                               (par-regexp-fast-path-search regexp)))))

(with-temp-buffer
  (let ((left (current-buffer))
        (left-table (make-category-table))
        (right-table (make-category-table))
        (regexp "\\c~+"))
    (dolist (table (list left-table right-table))
      (define-category ?~ "Fixture category" table))
    (aset left-table ?外 (make-category-set "~"))
    (aset right-table ?内 (make-category-set "~"))
    (insert "内=外。" (make-string 5500 ?a))
    (set-category-table left-table)
    (with-temp-buffer
      (let ((right (current-buffer)))
        (insert "内=外。" (make-string 5500 ?a))
        (set-category-table right-table)
        (let* ((initial (with-current-buffer left
                          (par-regexp-fast-path-search regexp)
                          (par-regexp-fast-path-search regexp)))
               (other (progn
                        (par-regexp-fast-path-search regexp)
                        (par-regexp-fast-path-search regexp)))
               (restored (with-current-buffer left
                           (par-regexp-fast-path-search regexp)))
               (changed (with-current-buffer left
                          (aset left-table ?外 (make-category-set ""))
                          (aset left-table ?内 (make-category-set "~"))
                          (par-regexp-fast-path-search regexp)))
               (cleared (with-current-buffer left
                          (aset (aref left-table ?内) ?~ nil)
                          (par-regexp-fast-path-search regexp))))
          (par-regexp-fast-path-row 'category-tables initial other restored changed cleared
                                   (with-current-buffer right
                                     (par-regexp-fast-path-search regexp))))))))

(with-temp-buffer
  (let ((folded (current-buffer))
        (folded-table (copy-syntax-table))
        (exact-table (copy-syntax-table))
        (regexp "\\(\\sw*foo\\)\\(?:x\\(ghost\\)\\)?\\(-[0-9]+\\)"))
    (modify-syntax-entry ?_ "w" folded-table)
    (modify-syntax-entry ?_ "." exact-table)
    (set-syntax-table folded-table)
    (setq-local case-fold-search t)
    (insert "_Foo-7 _FOO-8 foo-9")
    (with-temp-buffer
      (insert "_Foo-7 _FOO-8 foo-9")
      (set-syntax-table exact-table)
      (setq-local case-fold-search nil)
      (let* ((first (with-current-buffer folded (par-regexp-fast-path-search regexp)))
             (other (par-regexp-fast-path-search regexp))
             (again (with-current-buffer folded (par-regexp-fast-path-search regexp)))
             (changed (with-current-buffer folded
                        (modify-syntax-entry ?_ "." folded-table)
                        (par-regexp-fast-path-search regexp))))
        (par-regexp-fast-path-row 'syntax-and-fold first other again changed
                                 (par-regexp-fast-path-search regexp))))))

(with-temp-buffer
  (let ((translated (current-buffer))
        (table (copy-case-table (current-case-table)))
        (regexp "\\cj+日本語"))
    (insert "かなx本語。後日本語")
    (set-case-syntax-pair ?日 ?x table)
    (set-case-table table)
    (setq-local case-fold-search t)
    (with-temp-buffer
      (insert "かなx本語。後日本語")
      (setq-local case-fold-search t)
      (par-regexp-fast-path-row 'case-tables
                               (with-current-buffer translated
                                 (par-regexp-fast-path-search regexp))
                               (par-regexp-fast-path-search regexp)
                               (with-current-buffer translated
                                 (par-regexp-fast-path-search regexp))))))

(with-temp-buffer
  (insert "日x本語。後日本語" (make-string 5500 ?a))
  (let ((table (copy-case-table (current-case-table)))
        (case-fold-search t))
    (set-case-syntax-pair ?日 ?x table)
    (set-case-table table)
    ;; Rewind and search again so both the live-buffer and snapshot routes
    ;; see the same first-position filtering.
    (par-regexp-fast-path-row 'translated-category-start
                             (par-regexp-fast-path-search "\\cj+")
                             (par-regexp-fast-path-search "\\cj+")
                             (par-regexp-fast-path-search "\\cj+日本語"))))

(with-temp-buffer
  (insert "Aa=A。日日本語" (make-string 5500 ?a))
  (let ((table (make-category-table)))
    (define-category ?~ "Fixture category" table)
    (aset table ?A (make-category-set "~"))
    (set-category-table table)
    (set-match-data '(1 1))
    (let ((case-fold-search t))
      (par-regexp-fast-path-row 'ascii-category-start
                               (par-regexp-fast-path-search "\\c~+")
                               (par-regexp-fast-path-search "\\c~+")
                               (let ((case-fold-search nil))
                                 (par-regexp-fast-path-search "\\c~+"))
                               (par-regexp-fast-path-search "\\C~+")))
    (let ((text (buffer-string)))
      (set-match-data '(1 1))
      (dolist (fold '(t nil))
        (let* ((case-fold-search fold)
               (start (string-match "\\c~+" text)))
          (par-regexp-fast-path-row 'ascii-string-category-start fold start
                                   (par-regexp-fast-path-registers)))))))

(with-temp-buffer
  (insert "abc日本語\n" (make-string 5500 ?a))
  (par-regexp-fast-path-search "\\cj+")
  (let ((hit (par-regexp-fast-path-search "\\cj+")))
    (when (car hit) (replace-match "[\\&]" t))
    (goto-char (point-min))
    (par-regexp-fast-path-row 'replace-category-run hit
                             (buffer-substring (point) (line-end-position)))))

(with-temp-buffer
  (insert "xAbCd / AbCd")
  (let ((regexp "\\(ab\\)\\(cd\\)")
        (case-fold-search t))
    (goto-char 2)
    (let ((before (list (looking-at regexp) (par-regexp-fast-path-registers))))
      (goto-char 2)
      (delete-char 4)
      (insert "AbCd")
      (goto-char 2)
      (let ((edited (list (looking-at regexp) (par-regexp-fast-path-registers)))
            (exact (let ((case-fold-search nil))
                     (list (looking-at regexp) (par-regexp-fast-path-registers)))))
        (narrow-to-region 2 5)
        (par-regexp-fast-path-row 'anchored-edited-window before edited exact
                                 (list (looking-at regexp)
                                       (par-regexp-fast-path-registers)))))))

(with-temp-buffer
  (insert "A日本語。K日本語。後日本語")
  (let ((table (make-category-table))
        (case-fold-search t))
    (define-category ?~ "Fixture category" table)
    (dolist (character '(?A ?K ?後))
      (aset table character (make-category-set "~")))
    (set-category-table table)
    (par-regexp-fast-path-row 'folded-category-suffix-start
                             (par-regexp-fast-path-search "\\c~+日本語")
                             (par-regexp-fast-path-search "\\c~日本語")
                             (let ((case-fold-search nil))
                               (par-regexp-fast-path-search "\\c~+日本語")))))

(with-temp-buffer
  (let ((table (make-category-table))
        (text "AKſ後！"))
    (define-category ?~ "Fixture category" table)
    (dolist (character '(?A ?K ?ſ ?後))
      (aset table character (make-category-set "~")))
    (set-category-table table)
    (dolist (fold '(t nil))
      (let* ((case-fold-search fold)
             (start (string-match "\\c~+" text)))
        (par-regexp-fast-path-row 'folded-string-category-starter fold start
                                 (par-regexp-fast-path-registers))))))
