;;; nelisp-compall-retention-test.el --- Publication retention -*- lexical-binding: t; -*-
(require 'ert)
(let ((source (expand-file-name "../tools/ai/compall-gen.el"
                                (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents source)
    (condition-case nil
        (while t
          (let ((form (read (current-buffer))))
            (when (and (eq (car-safe form) 'defun)
                       (memq (nth 1 form) '(compall-gen--read-forms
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
