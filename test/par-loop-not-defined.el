;;; par-loop-not-defined.el --- `loop' is not defined in a plain Emacs  -*- lexical-binding: t; -*-
(princ (format "%S %S\n" (fboundp 'loop) (macrop 'loop)))
(with-temp-buffer
  (insert "(loop for x in y do (foo x))\n")
  (emacs-lisp-mode)
  (font-lock-ensure)
  (let ((pos 1) (out nil))
    (while (< pos (point-max))
      (let ((next (or (next-single-property-change pos 'face) (point-max))))
        (push (list pos next (get-text-property pos 'face)) out)
        (setq pos next)))
    (dolist (r (nreverse out)) (princ (format "%S\n" r)))))
;;; par-loop-not-defined.el ends here
