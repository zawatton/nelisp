;;; par-macroexp-autoload-alias.el --- Macro expansion after autoload -*- lexical-binding: t; -*-

(require 'macroexp)

(let* ((name 'par-macroexp-autoload-alias)
       (target 'par-macroexp-autoload-target)
       (file (make-temp-file
              "par-macroexp-autoload-" nil ".el"
              ";;; -*- lexical-binding: t; -*-
(defmacro par-macroexp-autoload-target (x) (list '1+ x))
(defalias 'par-macroexp-autoload-alias 'par-macroexp-autoload-target)
"))
       (form (list name 41)))
  (unwind-protect
      (progn
        ;; The first expansion sees the final macro when loading installs
        ;; an alias. A subsequent single step sees the already-loaded alias.
        (autoload name file nil nil 'macro)
        (prin1 (list 'autoload-step (macroexpand-1 form)))
        (terpri)
        (prin1 (list 'loaded-step (macroexpand-1 form)))
        (terpri)
        (fmakunbound name)
        (autoload name file nil nil 'macro)
        (prin1 (list 'outer-expansion (macroexpand form)))
        (terpri))
    (fmakunbound name)
    (fmakunbound target)
    (delete-file file)))

(let ((original (symbol-function 'autoloadp))
      (definition (symbol-function 'list)))
  (unwind-protect
      (progn
        (fset 'autoloadp (lambda (_) (error "Unexpected autoloadp call")))
        (prin1 (list 'ordinary-definition
                     (condition-case nil
                         (eq (autoload-do-load definition) definition)
                       (error 'called-autoloadp))))
        (terpri))
    (fset 'autoloadp original)))
