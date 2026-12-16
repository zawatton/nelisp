;;; ir-eld-row.el --- Top-level compiled definition load -*- lexical-binding: t; -*-

(defun selfgate-eld (n)
  "Load a generated .elc of 200 defvars and 50 defuns N times."
  (require 'bytecomp)
  (let* ((directory (selfgate-fixture-path 'directory "eld" "selfgate-eld-"))
         (source (expand-file-name "defs.el" directory))
         (compiled (concat source "c"))
         (byte-compile-warnings nil))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert ";;; -*- lexical-binding: t; -*-\n")
            (dotimes (i 200)
              (insert (format "(defvar selfgate-eld-var-%d %d \"Doc.\")\n" i i)))
            (dotimes (i 50)
              (insert (format "(defun selfgate-eld-fun-%d (x) (+ x %d))\n" i i))))
          (unless (byte-compile-file source)
            (error "Could not compile eld fixture"))
          (load compiled nil t t)
          (dotimes (_ n)
            (load compiled nil t t))
          (unless (and (eq (symbol-value 'selfgate-eld-var-199) 199)
                       (= (funcall 'selfgate-eld-fun-49 2) 51))
            (error "Unexpected eld fixture definitions")))
      (delete-directory directory t)))
  (princ "ELD-COMPLETE\n"))
