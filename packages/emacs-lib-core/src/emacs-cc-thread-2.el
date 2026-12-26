;;; emacs-cc-thread-2.el --- thread C primitive replacements -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-thread-2--check-thread (thread)
  "Signal GNU-compatible type error unless THREAD is a thread."
  (unless (and (fboundp 'threadp) (threadp thread))
    (signal 'wrong-type-argument (list 'threadp thread)))
  thread)

(unless (fboundp 'thread-last-error)
  (defun thread-last-error (&rest arguments)
  "Return the last error form recorded by a dying thread.
If CLEANUP is non-nil, remove this error form from history."
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'thread-last-error (length arguments))))
  ;; GNU's batch build has no recorded error form until another thread dies.
  (when (car arguments) nil)))

(unless (fboundp 'thread-live-p)
  (defun thread-live-p (&rest arguments)
    "Return t if THREAD is alive, or nil if it has exited."
    (unless (= (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list 'thread-live-p (length arguments))))
    (let ((thread (emacs-cc-thread-2--check-thread (car arguments))))
      ;; The fallback constructor runs to completion before returning.
      ;; Its current execution context remains live.
      (eq thread (current-thread)))))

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

(unless (fboundp 'thread-signal)
  (defun thread-signal (&rest arguments)
  "Signal an error in a thread."
  (unless (= (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list 'thread-signal (length arguments))))
  (let ((thread (nth 0 arguments))
        (error-symbol (nth 1 arguments))
        (data (nth 2 arguments)))
    (emacs-cc-thread-2--check-thread thread)
    (unless (symbolp error-symbol)
      (signal 'wrong-type-argument (list 'symbolp error-symbol)))
    ;; The synchronous fallback can signal in its current execution context.
    (signal error-symbol data))))

(unless (fboundp 'thread-yield)
  (defun thread-yield (&rest arguments)
  "Yield the CPU to another thread."
  (unless (null arguments)
    (signal 'wrong-number-of-arguments (list 'thread-yield (length arguments))))
  (let ((yielded nil)) yielded)))

(provide 'emacs-cc-thread-2)

;;; emacs-cc-thread-2.el ends here
