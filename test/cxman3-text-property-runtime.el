(defun emacs-buffer-builtins--text-properties-at
    (position &optional object &rest more)
  (if more
      (signal 'wrong-number-of-arguments
              (list 'text-properties-at (+ 2 (length more))))
    (let* ((plist (emacs-buffer-builtins--text-properties-at-around
                   #'emacs-buffer-builtins--native-text-properties-at position object))
           (result (and plist (copy-sequence plist))))
      (when (and result (not (stringp object)))
        (nelisp--syntax-expose-buffer (or object nelisp--current-buffer)))
      result)))
(fset 'text-properties-at (symbol-function 'emacs-buffer-builtins--text-properties-at))
