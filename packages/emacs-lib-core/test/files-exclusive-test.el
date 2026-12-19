;;; files-exclusive-test.el --- Creating files that must be new -*- lexical-binding: t; -*-

;; These tests also pass on GNU Emacs 31.1, except the NeLisp-only one.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defun files-exclusive-test--text (file)
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest files-exclusive-test-excl-keeps-existing-file ()
  (let ((file (make-temp-file "excl" nil ".txt" "old")))
    (unwind-protect
        (progn
          (should (equal (should-error
                          (write-region "new" nil file nil 'silent nil 'excl)
                          :type 'file-already-exists)
                         (list 'file-already-exists "File exists" file)))
          (should (equal (files-exclusive-test--text file) "old"))
          (delete-file file)
          (write-region "new" nil file nil 'silent nil 'excl)
          (should (equal (files-exclusive-test--text file) "new")))
      (delete-file file))))

(ert-deftest files-exclusive-test-other-value-asks ()
  (let ((file (make-temp-file "excl" nil ".txt" "old")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
            (should-error (write-region "new" nil file nil 'silent nil t)
                          :type 'file-already-exists))
          (should (equal (files-exclusive-test--text file) "old"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (write-region "new" nil file nil 'silent nil t))
          (should (equal (files-exclusive-test--text file) "new")))
      (delete-file file))))

(ert-deftest files-exclusive-test-missing-directory ()
  (let ((dir (make-temp-file "excl" t)))
    (delete-directory dir)
    (should-error (write-region "x" nil (expand-file-name "a" dir)
                                nil 'silent nil 'excl)
                  :type 'file-missing)
    (should-error (make-temp-file (expand-file-name "a" dir))
                  :type 'file-missing)))

(ert-deftest files-exclusive-test-temp-name-taken-by-other-process ()
  (skip-unless (and (fboundp 'nelisp--syscall-read-file)
                    (fboundp 'emacs-fileio-make-temp-name)))
  (dolist (dir-flag '(nil t))
    (let* ((taken (make-temp-file "excl" nil nil "old"))
           (free (concat taken "b"))
           (names (list taken free)))
      (unwind-protect
          (cl-letf (((symbol-function 'emacs-fileio-make-temp-name)
                     (lambda (_prefix) (pop names))))
            (should (equal (make-temp-file "excl" dir-flag) free))
            (should (equal (files-exclusive-test--text taken) "old"))
            (should (eq (file-directory-p free) dir-flag)))
        (delete-file taken)
        (if dir-flag (delete-directory free) (delete-file free))))))

(provide 'files-exclusive-test)

;;; files-exclusive-test.el ends here
