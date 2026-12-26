;;; emacs-module-w32-stub-test.el --- the Win64 module stubs -*- lexical-binding: t; -*-

;;; Commentary:

;; Runs the machine code of emacs-cc-emacs-module-w32.el on x86-64 Linux,
;; through GCC's ms_abi: fixtures/emacs-module/w32-stub-harness.c.

;;; Code:

(require 'ert)

(defconst emacs-module-w32-stub-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

(load (expand-file-name "packages/emacs-lib-core/src/emacs-cc-emacs-module-w32.el"
                        emacs-module-w32-stub-test--root)
      nil t)

(defun emacs-module-w32-stub-test--word-bytes (value)
  (let (bytes)
    (dotimes (i 8) (push (logand (ash value (* -8 i)) 255) bytes))
    (nreverse bytes)))

(ert-deftest emacs-module-w32-stubs-run-with-the-win64-convention ()
  (skip-unless (and (eq system-type 'gnu/linux)
                    (string-prefix-p "x86_64" system-configuration)
                    (executable-find "gcc")))
  (let* ((dir (make-temp-file "w32-stubs" t))
         (blob (expand-file-name "page.bin" dir))
         (harness (expand-file-name "harness" dir))
         (coding-system-for-write 'no-conversion))
    (unwind-protect
        (progn
          (write-region (nelisp-module-w32--page
                         #x1111111111111111 #x2222222222220000 39 29
                         #'emacs-module-w32-stub-test--word-bytes)
                        nil blob nil 'silent)
          (should (equal 0 (call-process
                            "gcc" nil nil nil "-O1" "-o" harness
                            (expand-file-name
                             "test/emacs-lib/fixtures/emacs-module/w32-stub-harness.c"
                             emacs-module-w32-stub-test--root))))
          (with-temp-buffer
            (let ((status (call-process harness nil t nil blob)))
              (should (equal (buffer-string) "w32 stubs: ok\n"))
              (should (equal status 0)))))
      (delete-directory dir t))))

(provide 'emacs-module-w32-stub-test)
;;; emacs-module-w32-stub-test.el ends here
