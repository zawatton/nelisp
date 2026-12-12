;;; ir-rxpy-row.el --- Python assignment font-lock -*- lexical-binding: t; -*-

(defun selfgate-rxpy (n)
  "Fontify a synthetic Python buffer with single and unpacking assignments N times."
  (require 'python)
  (with-temp-buffer
    (let ((python-indent-guess-indent-offset nil)
          (python-indent-guess-indent-offset-verbose nil))
      (dotimes (_ 24)
        (insert "value: int = 42\nleft, *rest = items\nanswer = f(default=1)\n"))
      (python-mode))
    (font-lock-mode 1)
    (font-lock-ensure)
    (dotimes (_ n)
      (font-lock-flush)
      (font-lock-ensure))
    (goto-char (point-min))
    (unless (and (eq (get-text-property (point) 'face) 'font-lock-variable-name-face)
                 (progn
                   (forward-line 1)
                   (eq (get-text-property (point) 'face) 'font-lock-variable-name-face)))
      (error "Python assignment fontification did not complete")))
  (princ "IR-ROW-COMPLETE\n"))
