;;; par-command-modes-arity.el --- Command metadata call contract -*- lexical-binding: t; -*-

(prin1 (list 'command-modes-arguments (help-function-arglist 'command-modes t)))
(terpri)
(dolist (arguments '(nil (ignore fundamental-mode)))
  ;; GNU's function object is a Subr; the standalone definition is Lisp.
  ;; The public condition and supplied argument count are substrate-independent.
  (prin1 (condition-case err
             (apply #'command-modes arguments)
           (error (list (car err) (car (last err))))))
  (terpri))
(prin1 (list 'command-modes-metadata
             (command-modes '(autoload "absent-command-library" nil (text-mode)))))
(terpri)
