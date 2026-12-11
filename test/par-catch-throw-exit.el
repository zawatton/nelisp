;;; par-catch-throw-exit.el --- Catch/throw exit transport -*- lexical-binding: t; -*-

(defvar par-catch-throw-local nil)

(defun par-catch-throw-jump (tag value)
  (throw tag value))

(defun par-catch-throw-driver (tag value)
  (let (cleanup)
    (list
     (catch tag
       (condition-case err
           (catch 'inner
             (unwind-protect
                 (funcall 'par-catch-throw-jump tag value)
               (setq cleanup (list par-catch-throw-local
                                   (catch 'cleanup (throw 'cleanup 'ran))))))
         (error (list 'caught-error (car err)))))
     cleanup)))

(let ((driver (byte-compile #'par-catch-throw-driver))
      (tag (make-symbol "tag"))
      (value (list 'kept))
      (owner (symbol-function 'par-catch-throw-jump)))
  (with-temp-buffer
    (setq-local par-catch-throw-local 'local)
    (prin1 (list (funcall driver tag value)
                 (eq value (car (funcall driver tag value)))
                 (catch 41 (list (catch 42 (throw 42 nil)) (throw 41 t)))
                 (condition-case err
                     (catch "missing"
                       (unwind-protect
                           (funcall 'par-catch-throw-jump 'missing 42)
                         (setq par-catch-throw-local 'cleaned)))
                   (no-catch (cons par-catch-throw-local err)))
                 (condition-case err (catch nil (throw nil 'never))
                   (no-catch err))
                 (let ((text (copy-sequence "tag")))
                   (list (catch text (throw text "caught"))
                         (condition-case err
                             (catch text (throw (copy-sequence text) 'separate))
                           (no-catch err))))
                 (unwind-protect
                     (progn
                       (fset 'par-catch-throw-jump (lambda (&rest _) 'rebound))
                       (funcall driver tag value))
                   (fset 'par-catch-throw-jump owner))))
    (terpri)))
