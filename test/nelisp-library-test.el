;;; nelisp-library-test.el --- Export-contract tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nelisp-library)

(ert-deftest nelisp-library/export-contract ()
  (let ((source (make-temp-file "nelisp-library-" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "(defun local-add (a b) (+ a b))\n(defun helper () 42)\n"))
          (let* ((exports '((:name c_add :function local-add :args (i16 u16) :return i64)))
                 (spec (list :name "arithmetic" :kind 'object :target 'linux-x86_64
                             :sources (list source) :exports exports :output "arithmetic.o"))
                 (plan (nelisp-library--prepare spec))
                 (unit (nelisp-library--compile (plist-get plan :forms)
                                                (plist-get plan :exports) 'elf))
                 (globals (cl-remove-if-not
                           (lambda (symbol) (eq (plist-get symbol :bind) 'global))
                           (plist-get unit :symbols))))
            (should (equal (mapcar (lambda (symbol) (plist-get symbol :name)) globals)
                           '("c_add")))
            (dolist (bad '(nil
                           ((:name absent :args () :return i64))
                           ((:name c_add :function local-add :args (i64) :return i64))
                           ((:name c_add :function local-add :args (void u16) :return i64))
                           ((:name helper :args () :return i64)
                            (:name helper :args () :return u64))))
              (should-error (nelisp-library--prepare (plist-put (copy-sequence spec) :exports bad))))))
      (delete-file source))))

(provide 'nelisp-library-test)
;;; nelisp-library-test.el ends here
