;;; par-obarray-native.el --- Live obarray completion -*- lexical-binding: t; -*-

(let ((table (obarray-make 64))
      (completion-ignore-case nil)
      (completion-regexp-list nil)
      seen)
  (dolist (name '("par-nc-a" "par-nc-b" "par-nc-c" "par-nc-d"))
    (intern name table))
  (let ((predicate (lambda (symbol) (push (symbol-name symbol) seen) 'accepted)))
    (prin1 (list 'try (try-completion "par-nc-" table predicate)
                 (nreverse seen)))
    (terpri)
    (setq seen nil)
    (prin1 (list 'test (test-completion "par-nc-a" table predicate) seen))
    (terpri)
    (setq seen nil)
    (let ((completion-ignore-case t)
          (completion-regexp-list '("-[ab]\\'")))
      (prin1 (list 'all (all-completions "PAR-NC-" table predicate)
                   (nreverse seen)))
      (terpri)
      (prin1 (list 'test-regexp (test-completion "PAR-NC-B" table predicate)))
      (terpri)))
  (prin1 (list 'immediate (test-completion "nil" obarray
                                          (lambda (symbol)
                                            (if (null symbol) 'nil-visited 'unexpected)))))
  (terpri))

;; Grow in the callback. GNU's iterator retains a link into the bucket
;; chain and uses the grown bucket vector once it leaves that chain.
(dolist (operation '(mapatoms all-completions))
  (let ((table (obarray-make 1))
        (started nil)
        seen)
    (intern "par-grow-a" table)
    (intern "par-grow-b" table)
    (let ((visit (lambda (symbol)
                   (push (symbol-name symbol) seen)
                   (unless started
                     (setq started t)
                     (intern "par-grow-c" table))
                   t)))
      (if (eq operation 'mapatoms)
          (mapatoms visit table)
        (all-completions "par-grow-" table visit)))
    (prin1 (list operation (nreverse seen)))
    (terpri)))

;; Exact spelling takes precedence even when a different spelling would
;; be accepted by the predicate.
(let ((table (obarray-make 32))
      (completion-ignore-case t)
      (completion-regexp-list nil)
      seen)
  (intern "par-Exact" table)
  (intern "par-exact" table)
  (prin1 (list 'exact-first
               (test-completion "par-exact" table
                                (lambda (symbol)
                                  (setq seen (symbol-name symbol))
                                  (string= seen "par-Exact")))
               seen))
  (terpri))

;; A rejecting predicate may still enable case folding for the next symbol.
(let ((table (obarray-make 64))
      (completion-ignore-case nil)
      (completion-regexp-list nil)
      seen)
  (dolist (name '("par-nc-d" "PAR-nc-a" "PAR-nc-b" "par-nc-c"))
    (intern name table))
  (prin1 (list 'changing-fold
               (all-completions
                "par-nc-" table
                (lambda (symbol)
                  (push (symbol-name symbol) seen)
                  (prog1 completion-ignore-case
                    (setq completion-ignore-case t))))
               (nreverse seen)))
  (terpri))
