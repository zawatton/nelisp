;;; emacs-cc-module-predicates-1.el --- Opaque module object predicates -*- lexical-binding: t; -*-

(defconst nelisp-module--mark (make-symbol "module-object")
  "Second slot of genuine module functions and user pointers.")

(defun nelisp-module--object-p (object type)
  "Return t if OBJECT is a genuine module object of TYPE.
Module functions and user pointers are records.  GNU `type-of' also
returns a record's user-selected type name; such records must not
impersonate module objects (src/data.c), so these have a private mark."
  (and (recordp object) (eq (type-of object) type)
       (> (length object) 2) (eq (aref object 1) nelisp-module--mark)))

(defun emacs-cc-module-predicates-1--test (name type arguments)
  "Check NAME's arity and recognize an opaque object of TYPE."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list name (length arguments))))
  (nelisp-module--object-p (car arguments) type))

(unless (fboundp 'user-ptrp)
  (defun user-ptrp (&rest arguments)
    "Return t if OBJECT is an opaque module user pointer."
    (emacs-cc-module-predicates-1--test 'user-ptrp 'user-ptr arguments)))

(unless (fboundp 'module-function-p)
  (defun module-function-p (&rest arguments)
    "Return t if OBJECT is a function loaded from a dynamic module."
    (emacs-cc-module-predicates-1--test
     'module-function-p 'module-function arguments)))

(provide 'emacs-cc-module-predicates-1)
;;; emacs-cc-module-predicates-1.el ends here
