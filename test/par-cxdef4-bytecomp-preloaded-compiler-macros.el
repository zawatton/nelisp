;;; par-cxdef4-bytecomp-preloaded-compiler-macros.el --- Compiler macro preload -*- lexical-binding: t; -*-
(defun cx4-bytecomp-row (name form)
  (princ (format "%s %S\n" name
                 (condition-case err (byte-compile form)
                   (error (list 'error (car err)))))))
(cx4-bytecomp-row "backward-char compiler macro" '(lambda () (backward-char)))
(cx4-bytecomp-row "forward-char neighbor" '(lambda () (forward-char)))
(cx4-bytecomp-row "point neighbor" '(lambda () (point)))
(princ (format "wrong arity %S\n"
               (condition-case err (funcall #'byte-compile)
                 (error (list 'error (car err))))))
;;; par-cxdef4-bytecomp-preloaded-compiler-macros.el ends here
