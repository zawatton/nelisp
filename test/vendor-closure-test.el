;;; vendor-closure-test.el --- tools/ai/vendor-closure.el -*- lexical-binding: t; -*-

(require 'ert)
(load (expand-file-name "../tools/ai/vendor-closure.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(ert-deftest vendor-closure-kinds-and-states ()
  (let* ((root (file-name-as-directory (make-temp-file "closure" t)))
         (source (expand-file-name "lisp/" root))
         (vendor-closure-vendor-dir (expand-file-name "vendor/" root))
         (vendor-closure-source-path
          (list source (expand-file-name "sub" source)))
         (vendor-closure-preloaded '("pre")))
    (unwind-protect
        (cl-flet ((put (dir name text)
                    (let ((file (expand-file-name name dir)))
                      (make-directory (file-name-directory file) t)
                      (write-region text nil file nil 'silent))))
          (put source "a.el"
               "(require 'b) (eval-when-compile (require 'c))
                (autoload 'x \"d\") (defun f () (require 'e) '(require 'no))
                (require 'pre) (require 'gone) (load \"sub/g\")")
          (put source "b.el" "(require 'c)")
          (put source "c.el" "")
          (put source "d.el" "(require 'deep)")
          (put source "e.el" "")
          (put source "deep.el" "")
          (put source "pre.el" "(require 'deep)")
          (put source "sub/g.el" "")
          (put vendor-closure-vendor-dir "b.el" "")
          (should
           (equal (vendor-closure '("a"))
                  '((MISSING require "a" "-")
                    (have require "b" "a")
                    (MISSING compile "c" "a")
                    (preloaded require "pre" "a")
                    (nosource require "gone" "a")
                    (MISSING load "sub/g" "a")
                    (MISSING autoload "d" "a")
                    (MISSING lazy "e" "a"))))
          (should (assoc 'MISSING (vendor-closure '("a") t)))
          (should (member '(MISSING require "deep" "d")
                          (vendor-closure '("a") t))))
      (delete-directory root t))))

(provide 'vendor-closure-test)
;;; vendor-closure-test.el ends here
