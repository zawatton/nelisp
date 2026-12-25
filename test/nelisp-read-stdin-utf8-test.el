;;; nelisp-read-stdin-utf8-test.el --- Characters across stdin reads -*- lexical-binding: t; -*-

;;; Commentary:

;; `read-stdin-bytes' reads a bounded number of bytes, and a bound inside a
;; UTF-8 character used to return its halves in two strings that `concat' does
;; not join: the character was lost and the end of the line could not be found.

;;; Code:

(require 'ert)

(defconst nelisp-read-stdin-utf8-test--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(defconst nelisp-read-stdin-utf8-test--program
  '(let ((limit 5) (text "") chunk)
     (while (setq chunk (read-stdin-bytes limit))
       (setq text (concat text chunk)))
     (princ (append text nil)))
  "Read standard input five bytes at a time and print its characters.")

(ert-deftest nelisp-read-stdin-keeps-characters-whole ()
  (let ((binary (expand-file-name (or (getenv "NELISP_STDIN_TEST_BINARY") "target/nelisp")
                                  nelisp-read-stdin-utf8-test--root))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix)
        (program (make-temp-file "read-stdin-" nil ".el"))
        (input (make-temp-file "read-stdin-")))
    (skip-unless (file-executable-p binary))
    (unwind-protect
        (progn
          (write-region (prin1-to-string nelisp-read-stdin-utf8-test--program)
                        nil program nil 'silent)
          ;; Every offset of a two-, three- and four-byte character at the bound.
          (dolist (lead '("" "a" "ab" "abc" "abcd" "abcde"))
            (dolist (body '("é" "電圧" "😀" "é電😀x"))
              (let ((text (concat lead body body "\n")))
                (write-region text nil input nil 'silent)
                (with-temp-buffer
                  (should (eq 0 (call-process binary input t nil "--load" program)))
                  (goto-char (point-min))
                  (should (equal (cons text (read (current-buffer)))
                                 (cons text (append text nil)))))))))
      (delete-file program)
      (delete-file input))))

(ert-deftest nelisp-read-stdin-returns-cut-input-at-eof ()
  (let ((binary (expand-file-name (or (getenv "NELISP_STDIN_TEST_BINARY") "target/nelisp")
                                  nelisp-read-stdin-utf8-test--root))
        (coding-system-for-write 'no-conversion)
        (program (make-temp-file "read-stdin-" nil ".el"))
        (input (make-temp-file "read-stdin-")))
    (skip-unless (file-executable-p binary))
    (unwind-protect
        (progn
          (write-region "(let ((c (read-stdin-bytes 9))) (princ (list (string-bytes c) (read-stdin-bytes 9))))"
                        nil program nil 'silent)
          (write-region (unibyte-string 97 98 #xe9 #x9b) nil input nil 'silent)
          (with-temp-buffer
            (should (eq 0 (call-process binary input t nil "--load" program)))
            (goto-char (point-min))
            (should (equal (read (current-buffer)) '(4 nil)))))
      (delete-file program)
      (delete-file input))))

(provide 'nelisp-read-stdin-utf8-test)

;;; nelisp-read-stdin-utf8-test.el ends here
