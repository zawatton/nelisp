;;; par-file-coding-roundtrip.el --- write and read back each encoding with each line end  -*- lexical-binding: t; -*-
;; For every coding system and line-end type: the bytes write-region
;; produces, the text insert-file-contents reads back with the same coding
;; system, the same through REPLACE, and write-region with MUSTBENEW (`excl'
;; and t).  Spec = GNU 31.1 (par-file-coding-roundtrip.gnu).
(require (quote cl-lib))
(setq print-escape-newlines t make-backup-files nil auto-save-default nil
      create-lockfiles nil mode-require-final-newline nil
      require-final-newline nil)
(setq-default buffer-file-coding-system 'utf-8-unix)

(defvar pfr-dir (make-temp-file "par-file-coding-rt-" t))
(defvar pfr-f (expand-file-name "a.txt" pfr-dir))
(defun pfr-raw (f)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion)) (insert-file-contents-literally f))
    (string-to-list (buffer-string))))
(defmacro pfr-row (name &rest body)
  `(princ (format "%S\n" (list ,(if (consp name) name `',name)
                               (condition-case e (progn ,@body)
                                 (error (list :error (car e))))))))

(defconst pfr-text "ab\n\u65e5\u672c\u8a9e\nz\n")
(defconst pfr-latin "caf\u00e9\nx\n")
(dolist (row '((utf-8 "") (utf-8-with-signature "") (japanese-cp932 "")
               (euc-jp "") (utf-16le-with-signature "") (utf-16be "")
               (iso-2022-jp "") (iso-latin-1 "l")))
  (dolist (eol '(unix dos mac))
    (let* ((base (car row))
           (coding (intern (format "%s-%s" base eol)))
           (text (if (equal (cadr row) "l") pfr-latin pfr-text)))
      (pfr-row (list 'write coding)
        (let ((coding-system-for-write coding))
          (write-region text nil pfr-f nil 'quiet))
        (pfr-raw pfr-f))
      (pfr-row (list 'read coding)
        (let ((coding-system-for-read coding))
          (with-temp-buffer (insert-file-contents pfr-f)
                            (list (buffer-substring-no-properties (point-min) (point-max))
                                  last-coding-system-used))))
      (pfr-row (list 'replace coding)
        (let ((coding-system-for-read coding))
          (with-temp-buffer (insert "ab\nXX\n")
                            (goto-char 4)
                            (insert-file-contents pfr-f nil nil nil t)
                            (list (buffer-substring-no-properties (point-min) (point-max)) (point)))))
      (pfr-row (list 'visit-save coding)
        (let ((coding-system-for-read coding) (buf nil))
          (setq buf (find-file-noselect pfr-f))
          (with-current-buffer buf
            (unwind-protect
                (progn (save-buffer) (set-buffer-modified-p t) (save-buffer)
                       (pfr-raw pfr-f))
              (set-buffer-modified-p nil) (kill-buffer buf))))))))

(let ((f (expand-file-name "n.txt" pfr-dir)))
  (pfr-row mustbenew-excl-new
    (write-region "x" nil f nil 'quiet nil 'excl) (pfr-raw f))
  (pfr-row mustbenew-excl-exists
    (write-region "y" nil f nil 'quiet nil 'excl))
  (pfr-row mustbenew-t-no
    (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
      (write-region "y" nil f nil 'quiet nil t)))
  (pfr-row mustbenew-t-yes
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (write-region "y" nil f nil 'quiet nil t))
    (pfr-raw f))
  (pfr-row mustbenew-excl-dos
    (delete-file f)
    (let ((coding-system-for-write 'utf-8-dos))
      (write-region "a\n" nil f nil 'quiet nil 'excl))
    (pfr-raw f)))
(delete-directory pfr-dir t)
