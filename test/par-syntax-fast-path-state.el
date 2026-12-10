;;; par-syntax-fast-path-state.el --- Observable state across syntax scans -*- lexical-binding: t; -*-

(defun par-syntax-fast-path-row (&rest values)
  (prin1 values)
  (terpri))

(defun par-syntax-fast-path-parse ()
  (save-excursion
    (parse-partial-sexp (point-min) (point-max))))

(defun par-syntax-fast-path-match-data ()
  (mapcar (lambda (entry)
            (cond ((markerp entry)
                   (list 'marker (marker-position entry)
                         (eq (marker-buffer entry) (current-buffer))))
                  ((bufferp entry) (list 'buffer (eq entry (current-buffer))))
                  (t entry)))
          (match-data)))

(with-temp-buffer
  (let* ((parent (make-syntax-table))
         (table (make-syntax-table parent))
         (descriptor (copy-tree (string-to-syntax "w"))))
    (set-syntax-table table)
    (aset parent ?λ descriptor)
    (insert (make-string 180 ?\s) (make-string 40 ?λ))
    (par-syntax-fast-path-row 'warm (char-syntax ?λ) (syntax-after 181)
                              (par-syntax-fast-path-parse))
    (setcar descriptor (car (string-to-syntax "<")))
    (par-syntax-fast-path-row 'mutated (char-syntax ?λ) (syntax-after 181)
                              (par-syntax-fast-path-parse))
    (modify-syntax-entry ?λ "." parent)
    (par-syntax-fast-path-row 'replaced (char-syntax ?λ) (syntax-after 181)
                              (par-syntax-fast-path-parse))))

(let ((folded (generate-new-buffer " *syntax folded*"))
      (sensitive (generate-new-buffer " *syntax sensitive*"))
      (pattern "\\(alpha\\)\\(?: \\(beta\\)\\)?\\|\\(omega\\)"))
  (unwind-protect
      (progn
        (dolist (buffer (list folded sensitive))
          (with-current-buffer buffer
            (emacs-lisp-mode)
            (setq-local case-fold-search (eq buffer folded))
            (set-syntax-table (copy-syntax-table))
            (modify-syntax-entry ?@ (if case-fold-search "w" ")"))
            (insert "ALPHA Beta\nalpha\nomega\n" (make-string 180 ?\s)
                    "(\"inside (@ λ) \\\" quoted\" @)\n")))
        (dolist (buffer (list folded sensitive folded sensitive))
          (with-current-buffer buffer
            (goto-char (point-min))
            (let ((anchored (looking-at pattern)))
              (par-syntax-fast-path-row 'anchored case-fold-search anchored
                                        (par-syntax-fast-path-match-data)))
            (re-search-forward pattern)
            (let ((before (par-syntax-fast-path-match-data))
                  (beg (save-excursion
                         (goto-char (point-min))
                         (forward-line 3)
                         (skip-chars-forward " ")
                         (point))))
              (par-syntax-fast-path-row 'searched case-fold-search before)
              (par-syntax-fast-path-row 'classified (char-syntax ?@) (syntax-after beg)
                                        (par-syntax-fast-path-match-data))
              (par-syntax-fast-path-row 'lists (scan-lists beg 1 0)
                                        (par-syntax-fast-path-match-data))
              (par-syntax-fast-path-row 'sexps (scan-sexps beg 1)
                                        (par-syntax-fast-path-match-data))
              (par-syntax-fast-path-row 'parsed (par-syntax-fast-path-parse)
                                        (equal before (par-syntax-fast-path-match-data))))
            (goto-char (point-min))
            (forward-line 2)
            (re-search-forward pattern)
            (par-syntax-fast-path-row 'alternate case-fold-search
                                      (par-syntax-fast-path-match-data)))))
    (kill-buffer folded)
    (kill-buffer sensitive)))
