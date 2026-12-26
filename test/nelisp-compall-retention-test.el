;;; nelisp-compall-retention-test.el --- Publication retention -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(let ((source (expand-file-name "../tools/ai/compall-gen.el"
                                (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents source)
    (condition-case nil
        (while t
          (let ((form (read (current-buffer))))
            (when (and (eq (car-safe form) 'defun)
                       (memq (nth 1 form) '(compall-gen--read-forms
                                           compall-gen--retired-ok-p
                                           compall-gen--retired-names
                                           compall-gen--require-previous-rows)))
              (eval form t))))
      (end-of-file nil))))

(ert-deftest compall-retention-rejects-missing-previous-row ()
  (let ((file (make-temp-file "compall-retention")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "(defconst nelisp-fxir-native-data '((old 4096)))"))
          (compall-gen--require-previous-rows file '((new 4097) (old 4096)))
          (should-error (compall-gen--require-previous-rows file '((new 4096))))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string)
                           "(defconst nelisp-fxir-native-data '((old 4096)))"))))
      (delete-file file))))

(ert-deftest compall-retention-retired-row-needs-the-builtin ()
  (let ((table (make-temp-file "compall-retention"))
        (list (make-temp-file "compall-retired")))
    (unwind-protect
        (progn
          (with-temp-file table
            (insert "(defconst nelisp-fxir-native-data '((compall-t-old 4096)))"))
          (with-temp-file list
            (insert "# comment\ncompall-t-old compall-t-builtin reason\n"))
          (fset 'compall-t-builtin (symbol-function 'car))
          (fset 'compall-t-old (symbol-function 'compall-t-builtin))
          (should (equal (compall-gen--retired-names list) '(compall-t-old)))
          (compall-gen--require-previous-rows
           table '((new 4096)) (compall-gen--retired-names list))
          ;; A closure still in the cell is an error.
          (fset 'compall-t-old (lambda (x) x))
          (should-error (compall-gen--retired-names list))
          ;; So is a closure marked as a primitive.
          (fset 'compall-t-old (symbol-function 'compall-t-builtin))
          (cl-letf (((symbol-function 'nelisp--closure-p) (lambda (_) t)))
            (should-error (compall-gen--retired-names list))))
      (fmakunbound 'compall-t-old)
      (fmakunbound 'compall-t-builtin)
      (delete-file table)
      (delete-file list))))

(ert-deftest compall-retention-byte-row-needs-byte-code ()
  (let ((list (make-temp-file "compall-retired")))
    (unwind-protect
        (progn
          (with-temp-file list
            (insert "compall-t-byte byte reason\ncompall-t-gone - reason\n"))
          (fset 'compall-t-byte (byte-compile (lambda (x) x)))
          (fmakunbound 'compall-t-gone)
          (should (equal (compall-gen--retired-names list)
                         '(compall-t-gone compall-t-byte)))
          ;; A closure fails, and the error names every contradicted entry.
          (fset 'compall-t-byte (eval '(lambda (x) x) t))
          (fset 'compall-t-gone (symbol-function 'car))
          (let ((text (cadr (should-error (compall-gen--retired-names list)))))
            (should (string-match-p "compall-t-byte is not byte code" text))
            (should (string-match-p "compall-t-gone is not void" text))))
      (fmakunbound 'compall-t-byte)
      (fmakunbound 'compall-t-gone)
      (delete-file list))))

