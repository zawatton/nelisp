;;; emacs-cc-census-process-w302.el --- Thread join argument validation  -*- lexical-binding: t; -*-

(unless (fboundp 'thread-join)
  (defun thread-join (&rest arguments)
  "Wait for THREAD to exit and return its result."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list 'thread-join (length arguments))))
  (aref (emacs-cc-thread-2--check-thread (car arguments)) 3)))

(provide 'emacs-cc-census-process-w302)
;;; emacs-cc-census-process-w302.el ends here
