;;; emacs-cc-thread-2.el --- thread C primitive replacements -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-thread-2--check-thread (thread)
  "Signal GNU-compatible type error unless THREAD is a thread."
  (unless (and (fboundp 'threadp) (threadp thread))
    (signal 'wrong-type-argument (list 'threadp thread)))
  thread)

(unless (fboundp 'thread-live-p)
  (defun thread-live-p (&rest arguments)
    "Return t if THREAD is alive, or nil if it has exited."
    (unless (= (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list 'thread-live-p (length arguments))))
    (let ((thread (emacs-cc-thread-2--check-thread (car arguments))))
      (current-thread)
      (aref thread 7))))

(unless (fboundp 'thread-name)
  (defun thread-name (&rest arguments)
    "Return the name of the THREAD.
The name is the same object that was passed to `make-thread'."
    (unless (= (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list 'thread-name (length arguments))))
    (let ((thread (emacs-cc-thread-2--check-thread (car arguments))))
      (aref thread 1))))

(unless (fboundp 'thread-set-buffer-disposition)
  (defun thread-set-buffer-disposition (thread value)
    "Set THREAD's buffer disposition.
See `make-thread' for the description of possible values.

Buffer disposition of the main thread cannot be modified."
    (emacs-cc-thread-2--check-thread thread)
    (unless (null value)
      (signal 'wrong-type-argument (list 'null value)))
    nil))

(provide 'emacs-cc-thread-2)

;;; emacs-cc-thread-2.el ends here
