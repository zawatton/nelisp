;;; Win64 runtime-library acceptance builder. -*- lexical-binding: t; -*-
;; Inputs are the native capture of the Windows reader, the stock reader linked
;; from it and its cold image (see test/runtime-library-windows-capture.el).
(require 'nelisp-standalone-build)
(require 'nelisp-runtime-library-windows)

(let* ((capture-file (or (getenv "NELISP_RUNTIME_CAPTURE") (error "Missing runtime capture")))
       (executable (or (getenv "NELISP_RUNTIME_EXECUTABLE") (error "Missing matching executable")))
       (image (or (getenv "NELISP_RUNTIME_IMAGE") (error "Missing matching image")))
       (output (or (getenv "NELISP_RUNTIME_PRODUCT_OUTPUT") (error "Missing output directory")))
       (product (or (getenv "NELISP_RUNTIME_PRODUCT") "product_a"))
       (capture (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally capture-file)
                  (read (current-buffer))))
       (init (make-temp-file "nl-library-app-" nil ".el"))
       (source (expand-file-name "runtime-library-product-app.el"
                                 (file-name-directory load-file-name)))
       (exports '("lib2-add" "lib2-echo" "lib2-fault" "lib2-throw" "lib2-collect"
                  "lib2-exit" "lib2-log" "lib2-get" "lib2-set"
                  "lib3-open-windows" "lib3-list" "lib3-sum" "lib3-eat")))
  (unwind-protect
      (progn
        (with-temp-file init
          (insert (format "(defvar lib2-value %d)\n" (if (equal product "product_a") 11 22))))
        (nelisp-library-runtime-build-windows
         product "1.0" (car capture) (cdr capture)
         (list :stack-reserve nelisp-standalone--windows-stack-reserve
               :stack-commit nelisp-standalone--windows-stack-commit)
         executable image
         (nelisp-library-runtime-application-source (list init source)) exports output
         (or (getenv "NELISP_RUNTIME_RUNNER") "wine"))
        (princ "RUNTIME-PRODUCT-BUILD-PASS\n"))
    (delete-file init)))
