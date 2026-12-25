;;; par-r4-global-s.el --- User defvar after runtime initialization -*- lexical-binding: t; -*-

(dolist (name '(s sym needed output))
  (prin1 (list 'initially-bound name (boundp name)))
  (terpri))

(defvar s "0123456789abcdefghijklmnopqrstuvwxyz")
(prin1 (list 'after-defvar (symbol-value 's)))
(terpri)

(let ((compiled (byte-compile (lambda () (substring s 15 25)))))
  (prin1 (list 'compiled-substring
               (condition-case err (funcall compiled)
                 (error err))))
  (terpri))
