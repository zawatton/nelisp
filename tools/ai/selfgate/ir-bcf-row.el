;;; ir-bcf-row.el --- Warm byte compiler workload -*- lexical-binding: t; -*-

(defun selfgate-bcf (n)
  "Compile small.el N times after one warm-up compilation."
  (require 'bytecomp)
  (load (expand-file-name "test/fixtures/bytecomp/small-fixture.el") nil t t)
  (let* ((directory (make-temp-file "selfgate-bcf-" t))
         (source (expand-file-name "small.el" directory))
         (compiled (byte-compile-dest-file source))
         (byte-compile-verbose nil)
         (inhibit-message t))
    (unwind-protect
        (progn
          (nelisp-test-write-small-el source)
          (dotimes (_ (1+ n))
            (unless (eq (byte-compile-file source) t)
              (error "Compilation of small.el failed")))
          (unless (file-exists-p compiled)
            (error "Compilation of small.el produced no file")))
      (delete-directory directory t)))
  (princ "IR-ROW-COMPLETE\n"))
