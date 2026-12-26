;;; par-cxpkg2-rename-directory.el --- rename into trailing-slash directory -*- lexical-binding: t; -*-
(let ((dir (make-temp-file "nelisp-cxpkg2-rename-" t)))
  (unwind-protect
      (let ((source (expand-file-name "source" dir))
            (destination (file-name-as-directory (expand-file-name "destination" dir))))
        (write-region "payload" nil source)
        (make-directory destination)
        (rename-file source destination)
        (prin1 (file-exists-p (expand-file-name "source" destination)))
        (terpri))
    (delete-directory dir t)))
