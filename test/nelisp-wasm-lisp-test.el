;;; nelisp-wasm-lisp-test.el --- wasm Lisp subset vs GNU -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test/wasm-lisp-NAME.el is compiled to wasm, run under node, and
;; its output compared with test/wasm-lisp-NAME.gnu (what GNU prints).

;;; Code:

(require 'ert)
(require 'nelisp-wasm-lisp)

(defconst nelisp-wasm-lisp-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defun nelisp-wasm-lisp-test--check (name)
  (let* ((default-directory nelisp-wasm-lisp-test--root)
         (module (make-temp-file "nlw" nil ".wasm"))
         (count (nelisp-wasm-lisp-compile-file
                 (format "test/wasm-lisp-%s.el" name) module)))
    (unwind-protect
        (should (equal (with-temp-buffer
                         (insert-file-contents
                          (format "test/wasm-lisp-%s.gnu" name))
                         (buffer-string))
                       (with-temp-buffer
                         (let ((coding-system-for-read 'utf-8))
                           ;; The flag lets node run under `ulimit -v'.
                           (call-process "node" nil t nil
                                         "--disable-wasm-trap-handler"
                                         "tools/wasm-lisp-driver.mjs"
                                         module (number-to-string count)))
                         (buffer-string))))
      (delete-file module))))

(defmacro nelisp-wasm-lisp-test--deftest (name)
  `(ert-deftest ,(intern (concat "nelisp-wasm-lisp-" name)) ()
     (skip-unless (executable-find "node"))
     (nelisp-wasm-lisp-test--check ,name)))

(nelisp-wasm-lisp-test--deftest "data")
(nelisp-wasm-lisp-test--deftest "control")
(nelisp-wasm-lisp-test--deftest "closure")

(provide 'nelisp-wasm-lisp-test)

;;; nelisp-wasm-lisp-test.el ends here
