;;; files-eol-test.el --- End-of-line conversion of files -*- lexical-binding: t; -*-

;; Expected values were measured with GNU Emacs 31.1.  The tests run there too.

;;; Code:

(require 'ert)

(defmacro files-eol-test--with (bytes &rest body)
  "Run BODY with `file' naming a temporary file that contains BYTES."
  (declare (indent 1))
  `(let ((file (make-temp-file "files-eol")) (make-backup-files nil))
     (unwind-protect
         (progn
           (let ((coding-system-for-write 'no-conversion))
             (write-region ,bytes nil file nil 'silent))
           ,@body)
       (delete-file file))))

(defun files-eol-test--bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun files-eol-test--read (file)
  "Return the text of FILE and the end-of-line type recorded for it."
  (with-temp-buffer
    (insert-file-contents file)
    (list (buffer-string) (coding-system-eol-type buffer-file-coding-system))))

(ert-deftest files-eol-test-detect ()
  (dolist (case '(("a\r\nb\r\n" "a\nb\n" 1) ("a\nb\n" "a\nb\n" 0)
                  ("a\rb\r" "a\nb\n" 2) ("a\r\nb\n" "a\r\nb\n" 0)
                  ("a\nb\r\n" "a\nb\r\n" 0) ("a\r\nb\rc\r\n" "a\nb\rc\n" 1)
                  ("a\rb\nc\n" "a\rb\nc\n" 0) ("a\r\r\n" "a\r\n" 1)))
    (files-eol-test--with (car case)
      (should (equal (files-eol-test--read file) (cdr case))))))

(ert-deftest files-eol-test-keeps-cr ()
  "A binary file, a cookie and `inhibit-eol-conversion' keep CRLF."
  (dolist (bytes '("a\0\r\nb\r\n" ";; -*- coding: utf-8-unix -*-\r\nx\r\n"))
    (files-eol-test--with bytes
      (should (equal (car (files-eol-test--read file)) bytes))))
  (files-eol-test--with "a\r\n"
    (let ((inhibit-eol-conversion t))
      (should (equal (car (files-eol-test--read file)) "a\r\n")))
    (with-temp-buffer
      (insert-file-contents-literally file)
      (should (equal (buffer-string) "a\r\n")))))

(ert-deftest files-eol-test-save-keeps-type ()
  (dolist (case '(("a\r\n" "a\r\nz\r\n") ("a\n" "a\nz\n") ("a\r" "a\rz\r")
                  ("a\r\nb\n" "a\r\nb\nz\n")))
    (files-eol-test--with (car case)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-max))
        (insert "z\n")
        (save-buffer)
        (kill-buffer))
      (should (equal (files-eol-test--bytes file) (nth 1 case))))))

(ert-deftest files-eol-test-change-type ()
  (files-eol-test--with "a\r\nb\r\n"
    (dolist (case '((unix "a\nb\n") (dos "a\r\nb\r\n")))
      (with-current-buffer (find-file-noselect file)
        (set-buffer-file-coding-system (car case))
        (save-buffer)
        (kill-buffer))
      (should (equal (files-eol-test--bytes file) (nth 1 case))))))

(ert-deftest files-eol-test-write-coding ()
  (files-eol-test--with ""
    (dolist (case '((utf-8-unix "a\n") (utf-8-dos "a\r\n") (utf-8-mac "a\r")
                    (raw-text-dos "a\r\n") (no-conversion "a\n")))
      (let ((coding-system-for-write (car case)))
        (write-region "a\n" nil file nil 'silent))
      (should (equal (files-eol-test--bytes file) (nth 1 case))))
    (let ((coding-system-for-write 'utf-8-dos))
      (write-region "b\n" nil file nil 'silent)
      (write-region "c\n" nil file t 'silent))
    (should (equal (files-eol-test--bytes file) "b\r\nc\r\n"))))

(ert-deftest files-eol-test-string-codec ()
  (should (equal (decode-coding-string "a\r\n" 'utf-8-dos) "a\n"))
  (should (equal (decode-coding-string "a\r" 'utf-8-mac) "a\n"))
  (should (equal (encode-coding-string "a\n" 'utf-8-dos) "a\r\n"))
  (should (equal (encode-coding-string "a\n" 'undecided-dos) "a\r\n")))

(ert-deftest files-eol-test-operation-coding ()
  (let ((file-coding-system-alist
         '(("\\.a\\'" . utf-8-dos) ("\\.b\\'" . (utf-8-unix . utf-8-dos)))))
    (should (equal (find-operation-coding-system 'insert-file-contents "x.a")
                   '(utf-8-dos . utf-8-dos)))
    (should (equal (find-operation-coding-system 'write-region 1 2 "x.b")
                   '(utf-8-unix . utf-8-dos)))
    (should-not (find-operation-coding-system 'insert-file-contents "x.c"))))

(defvar files-eol-test--value nil)

(ert-deftest files-eol-test-load ()
  (files-eol-test--with "(setq files-eol-test--value \"p\r\nq\")\r\n"
    (load file nil t t)
    (should (equal files-eol-test--value "p\nq"))))

(provide 'files-eol-test)
;;; files-eol-test.el ends here
