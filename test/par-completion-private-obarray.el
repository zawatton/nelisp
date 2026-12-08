;;; par-completion-private-obarray.el --- Private bucket completion -*- lexical-binding: t; -*-

(dolist (fold '(nil t))
  (let ((table (obarray-make 32))
        (completion-ignore-case fold)
        (completion-regexp-list nil)
        seen)
    (dolist (name '("mixed-alpha" "mixed-alpine" "mixed-beta" "MIXED-Álgebra"
                    "MIXED-BRIDGE" "mixed-äther" "unrelated"))
      (intern name table))
    (let* ((all (all-completions "mixed-" table))
           (selected
            (all-completions "mixed-" table
                             (lambda (symbol)
                               (let ((name (symbol-name symbol)))
                                 (push (list name (eq symbol (intern-soft name table))) seen)
                                 (not (string-suffix-p "beta" name))))))
           (all-calls (nreverse seen)))
      (setq seen nil)
      (let* ((tried (try-completion "mixed-al" table))
             (try-filtered
              (try-completion "mixed-al" table
                              (lambda (symbol)
                                (push (symbol-name symbol) seen)
                                (string-suffix-p "alpha" (symbol-name symbol)))))
             (try-calls (nreverse seen))
             (exact (test-completion "mixed-alpha" table))
             (folded-exact (test-completion "mixed-bridge" table))
             (answer
              (test-completion "mixed-bridge" table
                               (lambda (symbol)
                                 (list 'accepted (symbol-name symbol)))))
             (unicode (all-completions "mixed-Ä" table)))
        (prin1 (list 'private fold all selected all-calls tried try-filtered
                     try-calls exact folded-exact answer unicode
                     (all-completions "mixed-missing" table)
                     (try-completion "mixed-missing" table)
                     (test-completion "mixed-missing" table)))
        (terpri)))))

;; In folded mode this query reaches a non-ASCII name within the prefix.
(let ((completion-ignore-case t)
      (table (obarray-make 32)))
  (dolist (name '("par-r89-single" "par-r89-ſingle" "par-r89-sin" "other"))
    (intern name table))
  (prin1 (list 'ambiguous (all-completions "PAR-R89-S" table)))
  (terpri))

;; Check the collection order through a resize and many result allocations.
(let ((table (obarray-make 1))
      (completion-ignore-case t)
      order)
  (dotimes (i 5000)
    (intern (format "sym-%d" i) table))
  (mapatoms (lambda (symbol)
              (let ((name (symbol-name symbol)))
                (when (string-prefix-p "sym-1" name) (push name order))))
            table)
  (let ((matches (all-completions "SYM-1" table)))
    (prin1 (list 'grown (length matches) (equal matches (nreverse order))))
    (terpri)))
