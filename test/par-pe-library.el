;;; -*- lexical-binding: t; -*-
;; Windows objects, archives and DLLs come out byte for byte as under GNU Emacs.
(let* ((root (or (getenv "NELISP_HOME") (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
       (fixtures (expand-file-name "test/binlib1" root))
       (process-environment (cons (concat "BINLIB1_FIXTURES=" fixtures) process-environment))
       (load-path (append (list (expand-file-name "lisp" root) (expand-file-name "src" root))
                          load-path))
       (directory (file-name-as-directory (make-temp-file "par-pe-library-" t)))
       (default-directory directory))
  (unwind-protect
      (progn
        (load (expand-file-name "build.el" fixtures) nil t t)
        (dolist (build '((binlib1-build-relocatable windows-x86_64 object "obj/arith.obj")
                         (binlib1-build-relocatable windows-x86_64 static "lib/arith.lib")
                         (binlib1-build-dll "dll/arith.dll")))
          (apply build))
        (dolist (file (directory-files-recursively directory ""))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (princ (format "%S\n" (list (file-relative-name file directory) (buffer-size)
                                        (secure-hash 'sha256 (current-buffer))))))))
    (delete-directory directory t)))
