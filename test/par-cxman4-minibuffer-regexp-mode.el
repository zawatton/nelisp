;;; par-cxman4-minibuffer-regexp-mode.el --- Minibuffer regexp mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((old-mode minibuffer-regexp-mode)
      (old-setup minibuffer-setup-hook)
      (old-exit minibuffer-exit-hook))
  (unwind-protect
      (prin1 (list (progn (minibuffer-regexp-mode 1)
                          (list minibuffer-regexp-mode
                                (and (memq #'minibuffer--regexp-setup minibuffer-setup-hook) t)))
                   (progn (minibuffer-regexp-mode -1)
                          (list minibuffer-regexp-mode
                                (and (memq #'minibuffer--regexp-setup minibuffer-setup-hook) t)))
                   (cxman4-capture-call #'minibuffer-regexp-mode 1 2)))
    (setq minibuffer-setup-hook old-setup
          minibuffer-exit-hook old-exit)
    (minibuffer-regexp-mode (if old-mode 1 -1))))
(terpri)
