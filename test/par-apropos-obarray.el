;;; par-apropos-obarray.el --- Obarray traversal and apropos -*- lexical-binding: t; -*-

(let* ((initial obarray)
       (private (obarray-make))
       (upper (intern "par-apropos-A" private))
       (lower (intern "par-apropos-b" private))
       (line (intern "other\npar-apropos-c" private))
       (global (intern "par-apropos-global" initial))
       (fixture (list upper lower line global))
       (case-fold-search nil)
       (obarray private)
       seen)
  (mapatoms (lambda (symbol)
              (when (memq symbol fixture)
                (push (symbol-name symbol) seen))))
  (prin1 (list 'default-obarray (sort seen #'string<)))
  (terpri)
  (dolist (pattern '("\\`par-apropos-" "^par-apropos-"
                     "\\`par-apropos-A\\|^other" "\\`par-apropos-\\([A-Z]\\)"))
    (prin1
     (list pattern (mapcar #'symbol-name
                           (apropos-internal
                            pattern
                            (lambda (symbol)
                              (or (eq symbol lower) (eq symbol line)
                                  (and (eq symbol upper)
                                       (= (match-beginning 0) 0))))))))
    (terpri))
  (let (found)
    (mapatoms (lambda (symbol)
                (when (eq symbol global)
                  (setq found (eq (symbol-name symbol) (symbol-name global)))))
              initial)
    (prin1 (list 'canonical-name found))
    (terpri)))

(let ((obarray nil))
  (prin1 (condition-case err
             (mapatoms #'ignore)
           (wrong-type-argument err)))
  (terpri))
