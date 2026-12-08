;;; par-catch-tag-identity.el --- Check shared catch tag identity -*- lexical-binding: t; -*-

(defun par-catch-tag--nested (outer inner tag)
  (catch outer
    (list :outer (catch inner (throw tag :value)))))

(defun par-catch-tag--capture (step outer inner tag)
  (condition-case err
      (funcall step outer inner tag)
    (no-catch (car err))))

(let ((interpreted (symbol-function 'par-catch-tag--nested))
      (compiled (byte-compile (symbol-function 'par-catch-tag--nested)))
      (outer :found)
      (inner :retry)
      (positioned (position-symbol :found 37))
      (positioned-again (position-symbol :found 38))
      (positioned-nil (position-symbol nil 39)))
  (dolist (step (list interpreted compiled))
    (dolist (symbols-with-pos-enabled '(nil t))
      (prin1 (list symbols-with-pos-enabled
                   (par-catch-tag--capture step outer inner outer)
                   (par-catch-tag--capture step outer inner positioned)
                   (par-catch-tag--capture step positioned inner outer)
                   (par-catch-tag--capture step positioned inner positioned-again)
                   (par-catch-tag--capture step outer positioned positioned)
                   (par-catch-tag--capture step positioned-nil inner positioned-nil)))
      (terpri))))

(let ((step (symbol-function 'par-catch-tag--nested))
      (old (make-symbol "same"))
      (new (make-symbol "same"))
      (text (copy-sequence "same")))
  (prin1 (list (par-catch-tag--capture step old :retry new)
               (par-catch-tag--capture step old :retry old)
               (par-catch-tag--capture step text :retry (copy-sequence text))
               (par-catch-tag--capture step text :retry text)
               (par-catch-tag--capture step nil :retry nil)))
  (terpri))
