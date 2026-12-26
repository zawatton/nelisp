;;; par-inhibit-interaction.el --- reading signals when inhibited -*- lexical-binding: t -*-

;;; Code:

(let ((inhibit-interaction t))
  (dolist (f (list (lambda () (read-from-minibuffer "foo: ")) (lambda () (y-or-n-p "Foo?")) (lambda () (yes-or-no-p "Foo?")) (lambda () (read-no-blanks-input "foo: ")) (lambda () (read-string "s: ")) (lambda () (read-event "e")) (lambda () (read-char "c"))))
    (prin1 (condition-case e (funcall f) (error e)))
    (terpri)))

;;; par-inhibit-interaction.el ends here
