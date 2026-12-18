;;; nelisp-runtime-buffer-directory-test.el --- Dump directory regressions -*- lexical-binding: t; -*-

(require 'ert)

(ert-deftest nelisp-runtime-buffer-directories-after-reinit ()
  (skip-unless (fboundp 'nemacs-runtime-dump-reinit))
  (nemacs-runtime-dump-reinit)
  (dolist (buffer (buffer-list))
    (let ((directory (buffer-local-value 'default-directory buffer)))
      (should (stringp directory))
      (should (file-name-absolute-p directory))))
  (with-current-buffer "*Messages*"
    (should (file-name-absolute-p (file-truename ".")))
    (should (file-directory-p (file-truename ".")))
    (should (equal (file-truename ".")
                   (directory-file-name
                    (file-truename (default-value 'default-directory)))))))

(ert-deftest nelisp-runtime-buffer-directories-repair-and-preserve ()
  (skip-unless (fboundp 'nemacs-runtime-dump-reinit))
  (let ((startup (default-value 'default-directory))
        (relative (generate-new-buffer " *relative-directory*"))
        (missing (generate-new-buffer " *nil-directory*"))
        (absolute (generate-new-buffer " *absolute-directory*")))
    (unwind-protect
        (progn
          (with-current-buffer relative (setq default-directory "./"))
          (with-current-buffer missing (setq default-directory nil))
          (with-current-buffer absolute (setq default-directory "/"))
          (with-current-buffer relative (nemacs-runtime-dump-reinit))
          (should (equal (buffer-local-value 'default-directory relative) startup))
          (should (equal (buffer-local-value 'default-directory missing) startup))
          (should (equal (buffer-local-value 'default-directory absolute) "/")))
      (kill-buffer relative)
      (kill-buffer missing)
      (kill-buffer absolute))))

(ert-deftest nelisp-runtime-truename-relative-dot-guard ()
  (skip-unless (fboundp 'nemacs-runtime-dump-reinit))
  (let ((default-directory "./"))
    (should (file-name-absolute-p (file-truename ".")))))
