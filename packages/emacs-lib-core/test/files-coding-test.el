;;; files-coding-test.el --- Coding systems of visited files -*- lexical-binding: t; coding: utf-8 -*-

;;; Commentary:

;; Opening and saving a file must not change its coding system or contents.
;; The tests also pass on GNU Emacs, except those marked as NeLisp only.

;;; Code:

(require 'ert)
(require 'cl-lib)

(defun files-coding-test--write (file bytes)
  "Write the unibyte string BYTES to FILE unchanged."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil file nil 'silent)))

(defun files-coding-test--bytes (file)
  "Return the contents of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defmacro files-coding-test--with-file (file &rest body)
  "Bind FILE to a temporary file name around BODY."
  (declare (indent 1))
  `(let ((,file (make-temp-file "files-coding"))
         (make-backup-files nil))
     (unwind-protect (progn ,@body)
       (delete-file ,file))))

(defun files-coding-test--edit (file bytes coding &optional text)
  "Visit FILE holding BYTES with CODING, append TEXT, and save it.
Return the buffer text before the edit and the bytes after it."
  (files-coding-test--write file bytes)
  (let ((buffer (let ((coding-system-for-read coding))
                  (find-file-noselect file))))
    (with-current-buffer buffer
      (unwind-protect
          (let ((before (buffer-string)))
            (goto-char (point-max))
            (insert (or text "z\n"))
            (save-buffer)
            (list (substring-no-properties before)
                  (files-coding-test--bytes file)))
        (set-buffer-modified-p nil)
        (kill-buffer buffer)))))

(ert-deftest files-coding-test-explicit-coding-round-trip ()
  (files-coding-test--with-file file
    (dolist (row '((cp932-unix "日本語ｱ\n") (cp932-dos "日本語ｱ\n")
                   (japanese-shift-jis-unix "日本語ｱ\n")
                   (euc-jp-unix "日本語ｱ\n") (iso-2022-jp-unix "日本語\n")
                   (latin-1-unix "café\n") (windows-1252-unix "café\n")))
      (let ((bytes (encode-coding-string (nth 1 row) (car row)))
            (tail (encode-coding-string "字z\n" (car row))))
        (if (memq (car row) '(latin-1-unix windows-1252-unix))
            (setq tail (encode-coding-string "z\n" (car row))))
        (should (equal (files-coding-test--edit
                        file bytes (car row)
                        (if (memq (car row) '(latin-1-unix windows-1252-unix))
                            "z\n" "字z\n"))
                       (list (nth 1 row) (concat bytes tail))))))))

(ert-deftest files-coding-test-buffer-coding-is-written ()
  (files-coding-test--with-file file
    (dolist (row `((cp932-unix ,(unibyte-string #x93 #xfa 10))
                   (cp932-dos ,(unibyte-string #x93 #xfa 13 10))
                   (euc-jp-unix ,(unibyte-string #xc6 #xfc 10))
                   (utf-16le-unix ,(unibyte-string #xe5 #x65 10 0))
                   (utf-8-unix ,(unibyte-string #xe6 #x97 #xa5 10))
                   (utf-8-with-signature-unix
                    ,(unibyte-string #xef #xbb #xbf #xe6 #x97 #xa5 10))))
      (with-temp-buffer
        (insert "日\n")
        (setq buffer-file-coding-system (car row))
        (write-region nil nil file nil 'silent))
      (should (equal (files-coding-test--bytes file) (nth 1 row))))))

(ert-deftest files-coding-test-cookie ()
  (files-coding-test--with-file file
    (let ((bytes (concat "-*- coding: cp932 -*-\n"
                         (unibyte-string #x93 #xfa 10))))
      (should (equal (files-coding-test--edit file bytes nil "本\n")
                     (list "-*- coding: cp932 -*-\n日\n"
                           (concat bytes (unibyte-string #x96 #x7b 10))))))))

(ert-deftest files-coding-test-signature ()
  (files-coding-test--with-file file
    (dolist (row `((,(unibyte-string #xef #xbb #xbf #xe6 #x97 #xa5 13 10)
                    ,(unibyte-string ?z 13 10))
                   (,(unibyte-string #xff #xfe #xe5 #x65 13 0 10 0)
                    ,(unibyte-string ?z 0 13 0 10 0))
                   (,(unibyte-string #xfe #xff #x65 #xe5 0 10)
                    ,(unibyte-string 0 ?z 0 10))))
      (should (equal (files-coding-test--edit file (car row) nil)
                     (list "日\n" (apply #'concat row)))))))

(ert-deftest files-coding-test-detection ()
  ;; GNU Emacs takes the order of the candidates from the language environment.
  (skip-unless (fboundp 'files--detect-coding))
  (let ((environment current-language-environment))
    (unwind-protect
        (progn
          (set-language-environment "Japanese")
          (dolist (row '((cp932-dos "これは日本語の文章です。\n" japanese-shift-jis)
                         (euc-jp-unix "これは日本語の文章です。\n" japanese-iso-8bit)
                         (iso-2022-jp-unix "日本語\n" iso-2022-jp)
                         (utf-8-unix "日本語\n" utf-8)
                         (latin-1-unix "café au lait\n" iso-latin-1)))
            (should (eq (coding-system-base
                         (files--detect-coding
                          (encode-coding-string (nth 1 row) (car row)) nil))
                        (coding-system-base (nth 2 row))))))
      (set-language-environment environment))))

(ert-deftest files-coding-test-unknown-bytes-are-kept ()
  (skip-unless (fboundp 'files--detect-coding))
  ;; Without a selection function no other coding system is asked for.
  (files-coding-test--with-file file
    (let ((select-safe-coding-system-function nil))
     (dolist (bytes (list (unibyte-string 146 10)
                         (unibyte-string #xc0 #xf2 10)
                         (unibyte-string #xc1 #xa9 #xec 10)
                         (unibyte-string #xff #xfe #x41 10 10)
                         (unibyte-string 0 #xff #xc0 #x80 10)
                         (unibyte-string #xe3 #x81 #x82 #xff 10)
                         (unibyte-string #xf8 #x88 #x80 #x80 #x80 10)))
      (dolist (coding '(nil utf-8-unix cp932-unix latin-1-unix raw-text-unix))
        ;; GNU Emacs takes the byte order mark for UTF-16 and writes the
        ;; added text in that.
        (unless (and (null coding) (string-prefix-p "\377\376" bytes))
          (should (equal (nth 1 (files-coding-test--edit file bytes coding))
                         (concat bytes "z\n")))))))))

;; Saving text the coding system lacks: test/par-file-unencodable.el (GNU batch
;; saves it as UTF-8).

(ert-deftest files-coding-test-append-keeps-coding ()
  (files-coding-test--with-file file
    (files-coding-test--write file (unibyte-string #x93 #xfa 10))
    (with-temp-buffer
      (insert "本\n")
      (setq buffer-file-coding-system 'cp932-unix)
      (write-region nil nil file t 'silent))
    (should (equal (files-coding-test--bytes file)
                   (unibyte-string #x93 #xfa 10 #x96 #x7b 10)))))

(provide 'files-coding-test)

;;; files-coding-test.el ends here
