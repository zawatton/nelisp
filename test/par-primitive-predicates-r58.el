;;; par-primitive-predicates-r58.el --- safe accessors and function-introspection parity -*- lexical-binding: t; -*-

(let* ((dotted (cons 'first 'last))
       (circular (list 'loop))
       (autoload-function '(autoload "missing-fixture" nil nil nil))
       (autoload-macro '(autoload "missing-fixture" nil nil macro))
       (old-autoload-macro '(autoload "missing-fixture" nil nil t))
       (macro-object '(macro lambda nil t))
       (alias (make-symbol "par-alias"))
       (target (make-symbol "par-target"))
       (cycle-a (make-symbol "par-cycle-a"))
       (cycle-b (make-symbol "par-cycle-b"))
       (unset (make-symbol "par-unset"))
       rejected)
  (setcdr circular circular)
  (fset alias target)
  (fset target autoload-macro)
  (fset cycle-a cycle-b)
  (setq rejected (condition-case err (fset cycle-b cycle-a)
                   (cyclic-function-indirection
                    (list (car err) (eq (cadr err) cycle-b)))))
  (prin1 (mapcar (lambda (x) (list (car-safe x) (cdr-safe x)))
                 (list nil t 7 "漢" [a] dotted)))
  (terpri)
  (prin1 (list (eq (cdr-safe circular) circular)
               (mapcar #'autoloadp
                       (list nil t dotted (cons 'autoload 'tail)
                             autoload-function autoload-macro))))
  (terpri)
  (prin1 (list (eq (indirect-function alias) autoload-macro)
               (eq (indirect-function dotted) dotted)
               (indirect-function unset t)
               (indirect-function cycle-a)
               rejected))
  (terpri)
  (prin1 (mapcar #'macrop
                 (list nil 'car dotted alias macro-object autoload-function
                       autoload-macro old-autoload-macro)))
  (terpri))

(prin1 (list (get 'autoloadp 'side-effect-free)
             (get 'autoloadp 'byte-optimizer)
             (get 'autoloadp 'speed)
             (get 'macrop 'side-effect-free)))
(terpri)

;; GNU supplies these as builtins or source definitions. Exercise the
;; candidate's registration without selecting a nondefault execution tier.
(prin1 (or (not (boundp 'nelisp--fx-table))
           (and (not (fboundp 'emacs-stub--indirect-function))
                (not (byte-code-function-p (symbol-function 'car-safe)))
                (not (byte-code-function-p (symbol-function 'cdr-safe)))
                (not (byte-code-function-p (symbol-function 'macrop))))))
(terpri)
