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

(defun nelisp-wasm-lisp-test--nan (text)
  "Return TEXT without the sign of its NaNs where the CPU is not x86.
The sign of a NaN made by an operation is the CPU's choice, in GNU Emacs
and in WebAssembly: x86 sets it, ARM does not.  The goldens are from x86."
  (if (string-match-p "\\`\\(?:x86_64\\|i[3-6]86\\)" system-configuration)
      text
    (replace-regexp-in-string "-\\(0\\.0e\\+NaN\\|nan\\)" "\\1" text)))

(defun nelisp-wasm-lisp-test--check (name)
  (let* ((default-directory nelisp-wasm-lisp-test--root)
         (module (make-temp-file "nlw" nil ".wasm"))
         (count (nelisp-wasm-lisp-compile-file
                 (format "test/wasm-lisp-%s.el" name) module)))
    (unwind-protect
        (should (equal (with-temp-buffer
                         (insert-file-contents
                          (format "test/wasm-lisp-%s.gnu" name))
                         (nelisp-wasm-lisp-test--nan (buffer-string)))
                       (with-temp-buffer
                         (let ((coding-system-for-read 'utf-8))
                           ;; The flag lets node run under `ulimit -v'.
                           (apply #'call-process "node" nil '(t nil) nil
                                  "--disable-wasm-trap-handler"
                                  "tools/wasm-lisp-driver.mjs"
                                  module (number-to-string count)
                                  (let ((host (format "test/wasm-lisp-%s.mjs" name)))
                                    (and (file-exists-p host) (list host)))))
                         (nelisp-wasm-lisp-test--nan (buffer-string)))))
      (delete-file module))))

(defmacro nelisp-wasm-lisp-test--deftest (name)
  `(ert-deftest ,(intern (concat "nelisp-wasm-lisp-" name)) ()
     (skip-unless (executable-find "node"))
     (nelisp-wasm-lisp-test--check ,name)))

(nelisp-wasm-lisp-test--deftest "data")
(nelisp-wasm-lisp-test--deftest "control")
(nelisp-wasm-lisp-test--deftest "closure")
(nelisp-wasm-lisp-test--deftest "condition")
(nelisp-wasm-lisp-test--deftest "string")
(nelisp-wasm-lisp-test--deftest "host")
(nelisp-wasm-lisp-test--deftest "edge")
(nelisp-wasm-lisp-test--deftest "float")
(nelisp-wasm-lisp-test--deftest "format")
(nelisp-wasm-lisp-test--deftest "hash")
(nelisp-wasm-lisp-test--deftest "record")
(nelisp-wasm-lisp-test--deftest "bignum")
(nelisp-wasm-lisp-test--deftest "depth")
(nelisp-wasm-lisp-test--deftest "demo")
(nelisp-wasm-lisp-test--deftest "gc")

(defun nelisp-wasm-lisp-test--memory (file)
  "Run the program FILE and return its output and final memory in bytes."
  (let ((module (make-temp-file "nlw" nil ".wasm"))
        (errors (make-temp-file "nlw")))
    (unwind-protect
        (let ((count (nelisp-wasm-lisp-compile-file file module))
              (process-environment (cons "NLW_STATS=1" process-environment)))
          (with-temp-buffer
            (call-process "node" nil (list t errors) nil
                          "--disable-wasm-trap-handler"
                          "tools/wasm-lisp-driver.mjs"
                          module (number-to-string count))
            (list (buffer-string)
                  (with-temp-buffer
                    (insert-file-contents errors)
                    (and (re-search-forward "^memory \\([0-9]+\\)" nil t)
                         (string-to-number (match-string 1)))))))
      (delete-file module)
      (delete-file errors))))

(ert-deftest nelisp-wasm-lisp-gc-reclaims ()
  "The stress program allocates well over 100 MiB; its memory stays small,
also when it collects every few KiB."
  (skip-unless (executable-find "node"))
  (let* ((default-directory nelisp-wasm-lisp-test--root)
         (expected (with-temp-buffer
                     (insert-file-contents "test/wasm-lisp-gc.gnu")
                     (buffer-string))))
    (dolist (settings (list (cons nelisp-wasm-lisp-gc-threshold
                                  nelisp-wasm-lisp-gc-chunk)
                            '(20000 . 262144)))
      (let ((nelisp-wasm-lisp-gc-threshold (car settings))
            (nelisp-wasm-lisp-gc-chunk (cdr settings)))
        (pcase-let ((`(,output ,memory)
                     (nelisp-wasm-lisp-test--memory "test/wasm-lisp-gc.el")))
          (should (equal output expected))
          (should (< memory (* 48 1024 1024))))))))
(nelisp-wasm-lisp-test--deftest "dynamic")
(nelisp-wasm-lisp-test--deftest "sequence")

(ert-deftest nelisp-wasm-lisp-refuses-outside-the-subset ()
  (let ((module (make-temp-file "nlw" nil ".wasm")))
    (unwind-protect
        (progn
          (should-error (nelisp-wasm-lisp-compile (quote ((nlw-test (make-bool-vector 1 t)))) module)
                        :type 'nelisp-wasm-lisp-unsupported)
          (should-error (nelisp-wasm-lisp-compile '((nlw-test (read "1"))) module)
                        :type 'nelisp-wasm-lisp-unsupported))
      (delete-file module))))

(ert-deftest nelisp-wasm-lisp-declines-at-run-time ()
  (skip-unless (executable-find "node"))
  (let ((default-directory nelisp-wasm-lisp-test--root)
        (module (make-temp-file "nlw" nil ".wasm")))
    (unwind-protect
        (let ((count (nelisp-wasm-lisp-compile
                      '((nlw-test (expt 2.0 2))
                        (nlw-test (split-string "a1b" "[0-9]"))
                        (nlw-test (funcall 'current-time-string)))
                      module)))
          (should (equal (with-temp-buffer
                           (call-process "node" nil t nil
                                         "--disable-wasm-trap-handler"
                                         "tools/wasm-lisp-driver.mjs"
                                         module (number-to-string count))
                           (buffer-string))
                         "declined 15\ndeclined 18\ndeclined 7\n")))
      (delete-file module))))

(provide 'nelisp-wasm-lisp-test)

;;; nelisp-wasm-lisp-test.el ends here
