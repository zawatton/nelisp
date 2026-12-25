;;; par-obarray-callbacks.el --- Apropos and completion callbacks -*- lexical-binding: t; -*-

(let* ((initial obarray)
       (obarray (obarray-make 64))
       (case-fold-search t)
       (completion-ignore-case t)
       (completion-regexp-list '("-keeper\\'"))
       seen)
  (dolist (name '("par-Obarray-B-keeper" "par-obarray-a-keeper"
                  "par-obarray-c-other" "unrelated-keeper"))
    (intern name obarray))
  (dolist (pattern '("keeper\\'" "\\`PAR-OBARRAY-" "^par-obarray-"))
    (setq seen nil)
    (let ((matches (apropos-internal pattern
                                    (lambda (symbol)
                                      (push (symbol-name symbol) seen)
                                      (string-suffix-p "keeper" (symbol-name symbol))))))
      (prin1 (list pattern (mapcar #'symbol-name matches) (sort seen #'string<)))
      (terpri)))
  (prin1 (condition-case err
             (apropos-internal "[")
           (invalid-regexp err)))
  (terpri)
  (let* ((seen nil)
         (matches (all-completions "PAR-OBARRAY-" obarray
                                   (lambda (symbol) (push (symbol-name symbol) seen) t))))
    (prin1 (list 'complete (length seen) (sort matches #'string<)
                 (try-completion "par-obarray-a" obarray)))
    (terpri))
  (let ((completion-ignore-case nil)
        (completion-regexp-list nil))
    (prin1 (list 'private (all-completions "unrelated-" obarray)
                 'immediate (and (member "nil" (all-completions "nil" initial)) t)))
    (terpri))
  (let ((started nil) visited)
    (mapatoms (lambda (symbol)
                (push (symbol-name symbol) visited)
                (unless started
                  (setq started t)
                  (intern "par-obarray-new" obarray)))
              obarray)
    ;; GNU's iterator permits mutations without promising when to visit a new entry.
    (prin1 (list 'interned (and (intern-soft "par-obarray-new" obarray) t)
                 'original-count (length (delete "par-obarray-new" visited))))
    (terpri)))

;; Walk the initial obarray through empty slots and an uninterned symbol.
(let ((live (intern "par-obarray-global-live"))
      (uninterned (make-symbol "par-obarray-global-live"))
      seen-live seen-uninterned seen-nil seen-t)
  (mapatoms (lambda (symbol)
              (cond ((eq symbol live) (setq seen-live t))
                    ((eq symbol uninterned) (setq seen-uninterned t))
                    ((null symbol) (setq seen-nil t))
                    ((eq symbol t) (setq seen-t t)))))
  (prin1 (list 'global seen-live seen-uninterned seen-nil seen-t
               (catch 'found
                 (mapatoms (lambda (symbol)
                             (when (eq symbol live) (throw 'found 'early-exit))))
                 'missing)))
  (terpri))
