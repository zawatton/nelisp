;;; callgrind.el --- Restrict Callgrind to the measured collector call -*- lexical-binding: t; -*-

(defvar g0-callgrind-address
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally (getenv "G0_CALLGRIND_PAYLOAD"))
                 (buffer-string)))
        (address (syscall-direct 9 0 4096 7 34 -1 0)))
    (unless (and (> address 0) (< (length bytes) 4096))
      (error "Could not map Callgrind client request"))
    (ptr-write-bytes address bytes)
    address))

(defun g0-callgrind-collect ()
  (ptr-call g0-callgrind-address 1 0 0 0 0 0)
  (unwind-protect (g0-type-collect)
    (ptr-call g0-callgrind-address 0 0 0 0 0 0)))
