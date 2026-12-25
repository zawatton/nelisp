;;; ir-ld1-row.el --- One-form compiled loads -*- lexical-binding: t; -*-

(defun selfgate-ld1 (n)
  "Load a one-form compiled file N times."
  (let ((file (selfgate-fixture-path 'file "ld1" "selfgate-load-" ".elc"))
        (coding-system-for-write 'no-conversion))
    (unwind-protect
        (progn
          (write-region (concat ";ELC\037\0\0\0\n;;; Compiled\n;;; in Emacs version 31.1\n"
                                "(defvar selfgate-ld1-v 1)\n")
                        nil file nil 'silent)
          (dotimes (_ n)
            (unless (load file nil t t) (error "Could not load %s" file)))
          (when (> n 0)
            (unless (eq (symbol-value (intern "selfgate-ld1-v")) 1)
              (error "Missing compiled definition from %s" file))))
      (delete-file file)))
  (princ "LD1-COMPLETE\n"))
