;;; par-cxman4-completing-read.el --- controlled completion input parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original (symbol-function 'read-from-minibuffer))
      (original-line (and (fboundp 'emacs-minibuffer--read-line-default)
                          (symbol-function 'emacs-minibuffer--read-line-default)))
      (answers nil))
  (unwind-protect
      (progn
        (fset 'read-from-minibuffer (lambda (&rest _ignored) (pop answers)))
        (fset 'emacs-minibuffer--read-line-default
              (lambda (&rest _ignored) (pop answers)))
        (setq answers '("alpha"))
        (let ((normal (completing-read "Pick: " '("alpha" "beta") nil t)))
          (setq answers '(""))
          (let ((empty (completing-read "" '("alpha" "beta") nil nil)))
            (prin1 (list normal empty
                         (cxman4-capture-call #'completing-read "Pick")
                         (cxman4-capture-call #'completing-read "Pick"
                                              '("alpha") nil t nil nil nil nil nil)))
            (terpri))))
    (fset 'read-from-minibuffer original)
    (if original-line
        (fset 'emacs-minibuffer--read-line-default original-line)
      (fmakunbound 'emacs-minibuffer--read-line-default))))
