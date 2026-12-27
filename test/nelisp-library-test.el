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

;; GNU ar pads odd members and the index, and moves long names to a table.
(ert-deftest nelisp-library/archive-equals-gnu-ar ()
  (skip-unless (and (executable-find "ar") (executable-find "ld")
                    ;; The reference is GNU ar; macOS has a BSD ar without `D'.
                    (with-temp-buffer
                      (call-process "ar" nil t nil "--version")
                      (goto-char (point-min))
                      (search-forward "GNU ar" nil t))))
  (let* ((directory (file-name-as-directory (make-temp-file "nelisp-ar-" t)))
         (default-directory directory)
         (coding-system-for-write 'no-conversion)
         (members
          (mapcar
           (lambda (entry)
             (let ((unit (nelisp-aot-compile-to-link-unit
                          (cons 'seq (mapcar (lambda (name) (list 'defun name nil 1)) (cdr entry)))
                          :format 'elf)))
               (list (car entry) (nelisp-library-elf-object-bytes unit)
                     (mapcar #'symbol-name (cdr entry)))))
           '(("a.o" one three) ("a-rather-long-name.o" four) ("fifteen-chars.o" sixth)
             ("another-long-name.o" b)))))
    (unwind-protect
        (progn
          (setq members (append members (list (list "odd.txt" "odd" nil))))
          (dolist (member members) (write-region (nth 1 member) nil (car member) nil 'silent))
          (should (zerop (apply #'call-process "ar" nil nil nil "rcsD" "gnu.a"
                                (mapcar #'car members))))
          (should (equal (nelisp-ar-bytes members) (nelisp-elf-read-file-bytes "gnu.a"))))
      (delete-directory directory t))))

(ert-deftest nelisp-library/shared-symbols ()
  (let* ((unit (nelisp-aot-compile-to-link-unit
                '(seq (defun f (a) (extern-call g (h a))) (defun h (a) a)) :format 'elf))
         (file (make-temp-file "nelisp-so-"))
         (build (lambda (&rest changes)
                  (apply #'nelisp-elf-shared-bytes unit
                         (append changes '(:exports ("f") :imports (("libg.so.1" "g@G_1"))
                                           :soname "libf.so.2" :version "F_2"))))))
    (unwind-protect
        (progn
          (nelisp-library-write-bytes file (funcall build) #o644)
          (should (equal (nelisp-elf-shared-read file) '("libf.so.2" "f")))
          (should-error (funcall build :exports '("absent")))
          (should-error (funcall build :imports nil))
          (should-error (funcall build :imports '(("libg.so.1" "g" "f"))))
          (nelisp-library-write-bytes file "not a library" #o644)
          (should-error (nelisp-elf-shared-read file)))
      (delete-file file))))

(ert-deftest nelisp-library/import-symbols ()
  (should (equal (nelisp-library--imports '(("libc.so.6" memcpy@GLIBC_2.14 "puts")) t)
                 '(("libc.so.6" "memcpy@GLIBC_2.14" "puts"))))
  (dolist (bad '((("libc.so.6" "puts@")) (("libc.so.6" "a-b@V")) (("a" "x@V" "x@W")) (("a" x) ("a" y))))
    (should-error (nelisp-library--imports bad t)))
  (should-error (nelisp-library--imports '(("a.dll" "x@V")))))

(provide 'nelisp-library-test)
;;; nelisp-library-test.el ends here
