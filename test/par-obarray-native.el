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

;; The initial obarray's native completion result must agree with the
;; character path, including the actual spelling and canonical name.
(let* ((completion-ignore-case nil)
       (completion-regexp-list nil)
       (ascii (intern "par-native2-plain"))
       (unicode (intern "par-native2-éclair")))
  (intern "par-native2-place")
  (prin1 (list 'native-result
               (sort (all-completions "par-native2-pl" obarray) #'string<)
               (try-completion "par-native2-p" obarray)
               (eq (car (all-completions "par-native2-plain" obarray))
                   (symbol-name ascii))
               (eq (car (all-completions "par-native2-é" obarray))
                   (symbol-name unicode))))
  (terpri)
  (let ((completion-ignore-case t)
        (completion-regexp-list '("éclair\\'")))
    (prin1 (list 'folded-regexp (all-completions "PAR-NATIVE2-É" obarray)))
    (terpri))
  (let ((completion-regexp-list '("place\\'")))
    (prin1 (list 'regexp-without-predicate
                 (all-completions "par-native2-pl" obarray)))
    (terpri))
  (prin1 (list 'unicode-try (try-completion "par-native2-é" obarray)))
  (terpri))

;; A named callback's function cell can change while native argv transport
;; reuses the same iterator. Resolve the live cell again for the next symbol.
(let* ((table (obarray-make 64))
       (callback (make-symbol "par-native2-callback"))
       seen)
  (intern "par-native2-argv-a" table)
  (intern "par-native2-argv-b" table)
  (fset callback
        (lambda (symbol)
          (push (cons 'first (symbol-name symbol)) seen)
          (fset callback (lambda (next)
                           (push (cons 'second (symbol-name next)) seen)))))
  (mapatoms callback table)
  (prin1 (cons 'live-function-cell (nreverse seen)))
  (terpri))
