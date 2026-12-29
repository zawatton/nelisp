;;; emacs-cc-filelock-1.el --- File locking C primitive replacements -*- lexical-binding: t; -*-

(unless (fboundp 'lock-buffer)
  (defun lock-buffer (&optional file)
    "Lock FILE, if current buffer is modified.
FILE defaults to current buffer's visited file,
or else nothing is done if current buffer isn't visiting a file.

If the option `create-lockfiles' is nil, this does nothing."
    (if (null file) (setq file buffer-file-truename)
      (unless (stringp file)
        (signal 'wrong-type-argument (list 'stringp file))))
    (when (and file (buffer-modified-p))
      (lock-file file))
    nil))

(unless (fboundp 'unlock-buffer)
  (defun unlock-buffer ()
    "Unlock the file visited in the current buffer.
If the buffer is not modified, this does nothing because the file
should not be locked in that case.  It also does nothing if the
current buffer is not visiting a file, or is not locked.  Handles file
system errors by calling `display-warning' and continuing as if the
error did not occur."
    (when (and (buffer-modified-p) (stringp buffer-file-truename))
      (condition-case err
          (unlock-file buffer-file-truename)
        (file-error
         (display-warning '(unlock-file)
                          (format "%s, ignored" (error-message-string err))
                          :warning))))
    nil))

(provide 'emacs-cc-filelock-1)
