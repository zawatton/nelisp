;;; par-obarray-predicate-completion.el --- Live predicates on empty input -*- lexical-binding: t; -*-

(let* ((alpha (intern "par-obarray-predicate-alpha"))
       (beta (intern "par-obarray-predicate-beta"))
       (symbols (list alpha beta))
       (predicate (lambda (symbol) (memq symbol symbols)))
       (completion-regexp-list nil)
       (completion-ignore-case nil))
  (prin1 (sort (all-completions "" obarray predicate) #'string<))
  (terpri)
  (let ((completion-regexp-list '("PAR-OBARRAY-PREDICATE-ALPHA\\'"))
        (completion-ignore-case t))
    (prin1 (all-completions "" obarray predicate))
    (terpri))
  (let ((calls 0))
    (let ((result (all-completions
                   "" obarray
                   (lambda (symbol)
                     (when (memq symbol symbols)
                       (setq calls (1+ calls)
                             completion-regexp-list '("\\`par-never-matches\\'"))
                       t)))))
      (prin1 (list (length result) calls))
      (terpri)))
  (let ((completion-regexp-list nil))
    (prin1 (list 'exit
                 (catch 'par-obarray-exit
                   (all-completions "" obarray
                                    (lambda (symbol)
                                      (when (eq symbol alpha)
                                        (throw 'par-obarray-exit 'caught)))))))
    (terpri)))

(let ((names (all-completions "" obarray (lambda (symbol) (memq symbol '(nil t))))))
  (prin1 (list 'canonical-names
               (eq (car (member "nil" names)) (symbol-name nil))
               (eq (car (member "t" names)) (symbol-name t))))
  (terpri))

(let ((completion-regexp-list '("\\`par-obarray-predicate-\\(alpha\\|beta\\)\\'")))
  (prin1 (list 'interpreted-regexp
               (sort (all-completions "" obarray '(lambda (symbol) (symbolp symbol)))
                     #'string<)))
  (terpri))

(let* ((pattern (copy-sequence "obarray-literal-seen"))
       (completion-regexp-list (list pattern))
       (completion-ignore-case nil)
       (symbols (list (intern "par-obarray-literal-seen-first")
                      (intern "par-obarray-literal-seen-second")))
       (calls 0)
       (names (all-completions
               "" obarray
               (lambda (symbol)
                 (when (memq symbol symbols)
                   (setq calls (1+ calls))
                   (aset pattern 0 ?z)
                   t)))))
  (prin1 (list 'literal-mutation (length names) calls))
  (terpri))

(defvar par-obarray-guard-first nil)
(defvar par-obarray-guard-second nil)

(defun par-obarray-guard-tail (symbol)
  (cond
   ((eq symbol par-obarray-guard-first)
    (fset 'commandp (lambda (candidate &optional _keyboard)
                      (eq candidate par-obarray-guard-second)))
    t)
   ((eq symbol par-obarray-guard-second) t)))

(let* ((completion-regexp-list nil)
       (symbols (list (intern "par-obarray-guard-a") (intern "par-obarray-guard-b")))
       (saved (symbol-function 'commandp))
       ;; Keep the tail in its own function so its variable references do
       ;; not take the constant slot of the leading commandp instruction.
       (predicate
        (byte-compile
         (lambda (symbol)
           (and (commandp symbol) (par-obarray-guard-tail symbol)))))
       (wrapped
        (byte-compile
         (lambda (symbol)
           (let ((obsolete (get symbol 'byte-obsolete-info)))
             (and (funcall predicate symbol) (not obsolete))))))
       (order (all-completions "" obarray (lambda (symbol) (memq symbol symbols))))
       (par-obarray-guard-first (intern (car order)))
       (par-obarray-guard-second (intern (cadr order))))
  (fset par-obarray-guard-first (lambda () (interactive)))
  (fset par-obarray-guard-second (lambda ()))
  (unwind-protect
      (progn
        (prin1 (list 'commandp-rebound (equal (all-completions "" obarray predicate) order)))
        (terpri)
        (fset 'commandp saved)
        (prin1 (list 'wrapped-commandp-rebound
                     (equal (all-completions "" obarray wrapped) order)))
        (terpri))
    (fset 'commandp saved)
    (unintern par-obarray-guard-first obarray)
    (unintern par-obarray-guard-second obarray)))
