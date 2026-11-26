;;; par-positioned-binding.el --- Positioned symbols in source let forms -*- lexical-binding: t; -*-

(defun par-positioned-binding-run ()
  (let ((symbols-with-pos-enabled t))
    (let ((name (position-symbol 'par-positioned-binding-name 31)))
      (list (eval (list 'let (list (list name 17)) name) t)
            (eval (list 'let* (list (list name 18)) name) t)
            (eval (list 'let (list name) name) t)
            (eval (list 'let* (list name) name) t)
            (eval (list 'let (list (list name 41))
                        (list 'progn '(garbage-collect) name)) t)
            (let ((ordinary 23)) ordinary)
            (let* ((ordinary 29)) ordinary))))
  )

(prin1 (par-positioned-binding-run))
(terpri)

(let ((symbols-with-pos-enabled nil)
      (name (position-symbol 'par-positioned-binding-disabled 47)))
  (prin1 (list (condition-case err
                   (eval (list 'let (list (list name 37)) name) t)
                 (error (car err)))
               (condition-case err
                   (eval '(let ((7 37)) 7) t)
                 (error (car err)))))
  (terpri))
