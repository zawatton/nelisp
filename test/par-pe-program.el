;;; -*- lexical-binding: t; -*-
;; Windows programs, resources included, come out byte for byte as under GNU Emacs.
(let* ((root (or (getenv "NELISP_HOME") (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))))
       (fixtures (expand-file-name "test/binlib1" root))
       (process-environment (cons (concat "BINLIB1_FIXTURES=" fixtures) process-environment))
       (load-path (append (list (expand-file-name "lisp" root) (expand-file-name "src" root))
                          load-path))
       (directory (file-name-as-directory (make-temp-file "par-pe-program-" t)))
       (default-directory directory))
  (unwind-protect
      (progn
        (load (expand-file-name "build.el" fixtures) nil t t)
        (binlib1-build-executable 'console "console/program.exe")
        (binlib1-build-executable
         'gui "gui/program.exe"
         :version-info '(:company "日本 😀" :copyright "© & co" :product-version "4.5.6.7-rc1")
         :manifest '(:name "a \"b\" <c> & d" :level highestAvailable
                     :dpi-aware t :common-controls t))
        (dolist (file (directory-files-recursively directory ""))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (princ (format "%S\n" (list (file-relative-name file directory) (buffer-size)
                                        (secure-hash 'sha256 (current-buffer)))))))
        (dolist (call '((nelisp-pe-resource-icon "short")
                        (nelisp-pe-resource-version (:version "1.70000"))
                        (nelisp-pe-resource-version (:colour "red"))
                        (nelisp-pe-resource-manifest (:level root))
                        (nelisp-pe-resource-section nil 4096)
                        (nelisp-pe-resource-section ((10 1 0 "a") (10 1 0 "b")) 4096)))
          (princ (format "%S\n" (condition-case err (apply (car call) (cdr call)) (error err)))))
        (princ (format "%S\n" (string-to-list
                               (nelisp-pe-resource-section
                                '((10 2 0 "abc") (3 7 1041 "d") (3 7 1033 "ef")) 4096)))))
    (delete-directory directory t)))
