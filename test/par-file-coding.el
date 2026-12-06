;;; par-file-coding.el --- File and source decoding -*- lexical-binding: t; -*-

(defvar par-file-coding-value nil)

;; Fixed external bytes keep the file tests independent of our encoders.
(dolist
    (fixture
     '((euc-jp-cookie euc-jp 198 252 203 220 184 236)
       (iso-2022-jp-cookie iso-2022-jp 27 36 66 70 124 75 92 56 108 27 40 66)
       (iso-2022-jp-plain nil 27 36 66 70 124 75 92 56 108 27 40 66)
       (shift_jis-plain nil 147 250 150 123 140 234)
       (utf-8-cookie utf-8 230 151 165 230 156 172 232 170 158)))
  (let ((file (make-temp-file "par-file-coding-" nil ".el"))
        (coding-system-for-write 'no-conversion))
    (unwind-protect
        (progn
          (write-region
           (concat (if (cadr fixture)
                       (format ";;; -*- lexical-binding: t; coding: %s -*-\n" (cadr fixture))
                     ";;; -*- lexical-binding: t -*-\n")
                   "(setq par-file-coding-value \""
                   (apply #'unibyte-string (cddr fixture)) "\")\n")
           nil file nil 'silent)
          (with-temp-buffer
            (insert-file-contents file)
            (prin1 (list (car fixture) 'insert
                         (progn
                           (goto-char (point-max))
                           (forward-line -1)
                           (string-to-list (buffer-substring (point) (point-max))))
                         buffer-file-coding-system last-coding-system-used))
            (terpri))
          (setq par-file-coding-value nil)
          (load file nil t t)
          (prin1 (list (car fixture) 'load (string-to-list par-file-coding-value)))
          (terpri)
          (setq par-file-coding-value nil)
          (load-with-code-conversion file file nil t)
          (prin1 (list (car fixture) 'load-with-code-conversion
                       (string-to-list par-file-coding-value)))
          (terpri))
      (delete-file file))))

;; Resolve the coding before inserting, with an explicit override first.
(let ((file (make-temp-file "par-file-coding-order-"))
      (coding-system-for-write 'no-conversion)
      (file-coding-system-alist '(("." . utf-8))))
  (unwind-protect
      (progn
        (write-region (unibyte-string 230 151 165 10) nil file nil 'silent)
        (dolist (choice '(alist callback explicit))
          (let ((set-auto-coding-function
                 (unless (eq choice 'alist)
                   (lambda (_name _size) 'iso-latin-1)))
                (coding-system-for-read (and (eq choice 'explicit) 'utf-8)))
            (with-temp-buffer
              (insert-file-contents file)
              (prin1 (list choice (string-to-list (buffer-string))
                           buffer-file-coding-system last-coding-system-used))
              (terpri)))))
    (delete-file file)))
