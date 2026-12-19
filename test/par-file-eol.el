;;; par-file-eol.el --- line ends and coding systems of file reads and writes  -*- lexical-binding: t; -*-
;; insert-file-contents detects the line-end type (and a UTF-8 signature),
;; write-region encodes it again, a visited file saved unchanged is
;; byte-identical, REPLACE keeps the shared head and tail and maps point.
;; Spec = GNU 31.1 (par-file-eol.gnu).  Charset detection beyond UTF-8
;; (Latin-1, Shift_JIS, EUC-JP files) is not covered: those files are only
;; checked for byte identity.
(setq print-escape-newlines t make-backup-files nil auto-save-default nil
      create-lockfiles nil mode-require-final-newline nil
      require-final-newline nil)
;; GNU sets this default from the locale; fix it so that the rows don't depend on one.
(setq-default buffer-file-coding-system 'utf-8-unix)

(defvar pfe-dir (make-temp-file "par-file-eol-" t))
(defvar pfe-f (expand-file-name "a.txt" pfe-dir))
(defvar pfe-g (expand-file-name "b.txt" pfe-dir))
(defun pfe-put (f bytes)
  (let ((coding-system-for-write 'no-conversion))
    (with-temp-buffer (set-buffer-multibyte nil) (insert bytes)
                      (write-region (point-min) (point-max) f nil 'quiet))))
(defun pfe-raw (f)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion)) (insert-file-contents-literally f))
    (buffer-string)))
(defun pfe-chars (s) (string-to-list s))
(defun pfe-size (r) (if (consp r) (cadr r) r))
(defmacro pfe-row (name &rest body)
  `(princ (format "%S\n" (list ,(if (consp name) `(list ',(car name) ,@(cdr name)) `',name)
                               (condition-case e (progn ,@body)
                                 (error (list 'ERR (car e))))))))
(defvar pfe-samples
  '(("lf" . "a\nb\n") ("crlf" . "a\r\nb\r\n") ("cr" . "a\rb\r")
    ("lf+crlf" . "a\r\nb\nc\r\n") ("lf+cr" . "a\rb\nc") ("crlf+cr" . "a\r\nb\rc")
    ("nofinal" . "a\nb") ("nofinal-crlf" . "a\r\nb") ("empty" . "") ("nonl" . "abc")
    ("lonecr" . "a\r") ("nul" . "a\0b\r\n") ("ja" . "\346\227\245\346\234\254\n")
    ("ja-crlf" . "\346\227\245\346\234\254\r\n") ("bom" . "\357\273\277h\n")
    ("bom-crlf" . "\357\273\277h\r\n") ("bom-only" . "\357\273\277")
    ("blank-crlf" . "\r\n\r\n") ("trail" . "a\r\n\r")))
;; A. Reads: size, text, last-coding-system-used, buffer-file-coding-system.
(defun pfe-read (bytes &rest args)
  (pfe-put pfe-f bytes)
  (with-temp-buffer
    (let ((r (apply #'insert-file-contents pfe-f args)))
      (list (pfe-size r) (pfe-chars (buffer-string)) last-coding-system-used
            buffer-file-coding-system (point)))))
(dolist (s pfe-samples)
  (pfe-row (read (car s)) (pfe-read (cdr s)))
  (pfe-row (read-visit (car s)) (pfe-read (cdr s) t))
  (pfe-row (read-literal (car s))
           (pfe-put pfe-f (cdr s))
           (with-temp-buffer (insert-file-contents-literally pfe-f)
                             (list (pfe-chars (buffer-string)) last-coding-system-used
                                   buffer-file-coding-system)))
  (pfe-row (read-u8dos (car s)) (let ((coding-system-for-read 'utf-8-dos)) (pfe-read (cdr s))))
  (pfe-row (read-u8unix (car s)) (let ((coding-system-for-read 'utf-8-unix)) (pfe-read (cdr s))))
  (pfe-row (read-u8mac (car s)) (let ((coding-system-for-read 'utf-8-mac)) (pfe-read (cdr s))))
  (pfe-row (read-u8 (car s)) (let ((coding-system-for-read 'utf-8)) (pfe-read (cdr s))))
  (pfe-row (read-sig (car s)) (let ((coding-system-for-read 'utf-8-with-signature)) (pfe-read (cdr s))))
  (pfe-row (read-nocv (car s)) (let ((coding-system-for-read 'no-conversion)) (pfe-read (cdr s))))
  (pfe-row (read-raw (car s)) (let ((coding-system-for-read 'raw-text)) (pfe-read (cdr s))))
  (pfe-row (read-inhibit (car s)) (let ((inhibit-eol-conversion t)) (pfe-read (cdr s))))
  (pfe-row (read-unibyte (car s))
           (pfe-put pfe-f (cdr s))
           (with-temp-buffer (set-buffer-multibyte nil)
                             (let ((r (insert-file-contents pfe-f)))
                               (list (pfe-size r) (pfe-chars (buffer-string)) last-coding-system-used))))
  (pfe-row (read-unibyte-inhibit (car s))
           (pfe-put pfe-f (cdr s))
           (with-temp-buffer (set-buffer-multibyte nil)
                             (let* ((inhibit-eol-conversion t) (r (insert-file-contents pfe-f)))
                               (list (pfe-size r) (pfe-chars (buffer-string)) last-coding-system-used)))))
(pfe-row read-range-ascii (pfe-read "ab\r\ncd\r\n" nil 1 5))
(pfe-row read-range-from0 (pfe-read "ab\r\ncd\r\n" nil 0 4))
(pfe-row read-range-lf (pfe-read "ab\ncd\n" nil 1 4))
(pfe-row read-range-bom (pfe-read "\357\273\277h\n" nil 0 3))
(pfe-row read-missing (insert-file-contents (expand-file-name "nope" pfe-dir)))
;; B. Visit: modified flag, file name, coding.
(dolist (s '("a\r\nb\r\n" "a\nb\n"))
  (pfe-row (visit-state s)
           (pfe-put pfe-f s)
           (with-temp-buffer
             (insert-file-contents pfe-f t)
             (list (buffer-modified-p) (and buffer-file-name t) buffer-file-coding-system
                   (eq (current-buffer) (get-file-buffer pfe-f))))))
(pfe-row visit-nonempty
         (pfe-put pfe-f "a\n")
         (with-temp-buffer (insert "zz")
                           (condition-case e (insert-file-contents pfe-f t) (error (cdr e)))))
;; C. REPLACE keeps the shared head and tail; point maps proportionally.
(dolist (file '("a\nb\n" "a\r\nb\r\n" "abcdef\r\n" "abcdef\n" "\r\n"))
  (pfe-put pfe-f file)
  (dolist (buf '("XY" "" "a" "abcdefgh" "a\nb\n"))
    (dolist (pt '(1 2 3 5 9))
      (when (<= pt (1+ (length buf)))
        (pfe-row (replace file buf pt)
                 (with-temp-buffer
                   (insert buf) (goto-char pt)
                   (let ((r (insert-file-contents pfe-f nil nil nil t)))
                     (list (point) (pfe-size r) (pfe-chars (buffer-string))
                           last-coding-system-used))))))))
(pfe-row replace-visit
         (pfe-put pfe-f "a\r\nb\r\n")
         (with-temp-buffer (insert "zz") (goto-char 2)
                           (let ((r (insert-file-contents pfe-f t nil nil t)))
                             (list (pfe-size r) (buffer-modified-p) (point)
                                   buffer-file-coding-system (and buffer-file-name t)))))
;; D. Writes.
(defmacro pfe-w (name text bfcs &rest body)
  `(pfe-row ,name
     (when (file-exists-p pfe-g) (delete-file pfe-g))
     (with-temp-buffer
       (insert ,text)
       (setq buffer-file-coding-system ',bfcs)
       (let ((ret (progn ,@body)))
         (list (pfe-chars (pfe-raw pfe-g)) last-coding-system-used ret)))))
(pfe-w w-unix "a\nb\n" utf-8-unix (write-region (point-min) (point-max) pfe-g))
(pfe-w w-dos "a\nb\n" utf-8-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-mac "a\nb\n" utf-8-mac (write-region (point-min) (point-max) pfe-g))
(pfe-w w-dos-ja (string #x65e5 ?\n) utf-8-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-suffixless "a\nb\n" utf-8 (write-region (point-min) (point-max) pfe-g))
(pfe-w w-undecided-dos "a\nb\n" undecided-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-undecided-ja (string #x65e5 ?\n) undecided-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-bfcs-nil "a\nb\n" nil (setq buffer-file-coding-system nil) (write-region (point-min) (point-max) pfe-g))
(pfe-w w-raw-dos (string ?a #x3fffe9 ?\n) raw-text-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-nocv "a\nb\n" no-conversion (write-region (point-min) (point-max) pfe-g))
(pfe-w w-latin1-dos (string ?c ?a ?f #xe9 ?\n) iso-latin-1-dos (write-region (point-min) (point-max) pfe-g))
(pfe-w w-str-dos "a\nb\n" utf-8-dos (write-region "x\ny\n" nil pfe-g))
(pfe-w w-nil-narrowed "a\nb\nc\n" utf-8-dos (narrow-to-region 3 5) (write-region nil nil pfe-g))
(pfe-w w-range-narrowed "a\nb\nc\n" utf-8-dos (narrow-to-region 3 5) (write-region (point-min) (point-max) pfe-g))
(pfe-w w-cfw-sig "hi\n" utf-8 (let ((coding-system-for-write 'utf-8-with-signature-dos)) (write-region (point-min) (point-max) pfe-g)))
(pfe-w w-cfw-nocv "a\nb\n" utf-8-dos (let ((coding-system-for-write 'no-conversion)) (write-region (point-min) (point-max) pfe-g)))
(pfe-w w-cfw-latin (string #x65e5 ?x ?\n) utf-8 (let ((coding-system-for-write 'iso-latin-1)) (write-region (point-min) (point-max) pfe-g)))
(pfe-w w-bfcs-sig "hi\n" utf-8-with-signature-unix (write-region (point-min) (point-max) pfe-g))
(pfe-w w-append-dos "a\nb\n" utf-8-dos (write-region "p\n" nil pfe-g) (write-region (point-min) (point-max) pfe-g t))
(pfe-w w-append-sig "a\n" utf-8-unix (write-region "p\n" nil pfe-g)
       (let ((coding-system-for-write 'utf-8-with-signature-unix)) (write-region "q\n" nil pfe-g t)))
(pfe-w w-append-ja (string #x65e5 ?\n) utf-8-dos (write-region "p\n" nil pfe-g) (write-region (point-min) (point-max) pfe-g t))
(pfe-w w-visit "a\nb\n" utf-8-dos (write-region (point-min) (point-max) pfe-g nil t)
       (list (and buffer-file-name t) (buffer-modified-p) buffer-file-coding-system))
(pfe-w w-visit-modified "a\nb\n" utf-8-dos (set-buffer-modified-p t)
       (write-region (point-min) (point-max) pfe-g nil 'quiet) (buffer-modified-p))
(pfe-w w-unibyte-dos "x" utf-8-dos (set-buffer-multibyte nil) (erase-buffer) (insert "a\351\n")
       (write-region (point-min) (point-max) pfe-g))
;; Raw-byte characters that did not come from a file read.
(pfe-row raw-insert
         (when (file-exists-p pfe-g) (delete-file pfe-g))
         (with-temp-buffer (insert "a" (string #x3fffe9 #x3fffff) (string ?\n))
                           (let ((coding-system-for-write 'utf-8-unix))
                             (write-region (point-min) (point-max) pfe-g)))
         (pfe-chars (pfe-raw pfe-g)))
(pfe-row raw-yank
         (when (file-exists-p pfe-g) (delete-file pfe-g))
         (let ((kill-ring nil) (kill-ring-yank-pointer nil))
           (kill-new (string ?x #x3fffe9 #x65e5))
           (with-temp-buffer (let ((inhibit-message t)) (yank))
                             (let ((coding-system-for-write 'utf-8-unix))
                               (write-region (point-min) (point-max) pfe-g))))
         (pfe-chars (pfe-raw pfe-g)))
(pfe-row raw-string-start
         (when (file-exists-p pfe-g) (delete-file pfe-g))
         (let ((coding-system-for-write 'utf-8-dos))
           (write-region (string ?x #x3fffe9 ?\n) nil pfe-g))
         (pfe-chars (pfe-raw pfe-g)))
(pfe-row raw-append
         (when (file-exists-p pfe-g) (delete-file pfe-g))
         (let ((coding-system-for-write 'utf-8-unix))
           (write-region "p" nil pfe-g)
           (write-region (string #x3fffe9 ?\n) nil pfe-g t))
         (pfe-chars (pfe-raw pfe-g)))
(pfe-row raw-temp-visit
         (pfe-put pfe-f "a\377\n")
         (let ((b (generate-new-buffer "pfe")))
           (unwind-protect
               (with-current-buffer b
                 (let ((coding-system-for-read 'utf-8-unix))
                   (insert-file-contents pfe-f))
                 (let ((coding-system-for-write 'utf-8-unix))
                   (write-region (point-min) (point-max) pfe-g))
                 (pfe-chars (pfe-raw pfe-g)))
             (kill-buffer b))))
;; MUSTBENEW, and a failing encoder leaves the old file alone.
(pfe-row mustbenew-excl
         (pfe-put pfe-g "OLD")
         (list (condition-case e (with-temp-buffer (insert "new") (write-region (point-min) (point-max) pfe-g nil nil nil 'excl)) (file-already-exists 'exists))
               (pfe-chars (pfe-raw pfe-g))))
(pfe-row mustbenew-fresh
         (delete-file pfe-g)
         (with-temp-buffer (insert "new") (write-region (point-min) (point-max) pfe-g nil nil nil 'excl))
         (pfe-chars (pfe-raw pfe-g)))
(pfe-row bad-coding-for-write
         (pfe-put pfe-g "OLD")
         (list (condition-case e (with-temp-buffer (insert "new") (let ((coding-system-for-write 'no-such-coding)) (write-region (point-min) (point-max) pfe-g))) (error (car e)))
               (pfe-chars (pfe-raw pfe-g))))
(pfe-row bad-buffer-coding
         (pfe-put pfe-g "OLD")
         (list (condition-case e (with-temp-buffer (insert "new") (setq buffer-file-coding-system 'no-such-coding) (write-region (point-min) (point-max) pfe-g)) (error (car e)))
               (pfe-chars (pfe-raw pfe-g))))
;; E. Byte identity: visit, mark modified, save without a change.
(defvar pfe-ident-samples
  (append (assoc-delete-all "bom-only" (copy-alist pfe-samples))
          '(("badutf8" . "a\377\376b\n") ("latin1" . "caf\351\n") ("sjis" . "\223\372\226\173\n")
            ("eucjp" . "\306\374\313\334\n") ("c1" . "\302\200\n"))))
(dolist (s pfe-ident-samples)
  (dolist (variant '(plain crlf))
    (let* ((bytes (if (eq variant 'crlf) (replace-regexp-in-string "\n" "\r\n" (cdr s) t t) (cdr s)))
           (bytes (string-to-unibyte bytes)))
      (pfe-row (ident (car s) variant)
               (pfe-put pfe-f bytes)
               (let ((b (find-file-noselect pfe-f)))
                 (unwind-protect
                     (with-current-buffer b
                       (set-buffer-modified-p t)
                       (save-buffer)
                       (equal (pfe-raw pfe-f) bytes))
                   (with-current-buffer b (set-buffer-modified-p nil))
                   (kill-buffer b)))))))
(pfe-row ident-edited-crlf
         (pfe-put pfe-f "a\r\nb\r\n")
         (let ((b (find-file-noselect pfe-f)))
           (unwind-protect
               (with-current-buffer b
                 (goto-char (point-max)) (insert "c\n") (save-buffer)
                 (pfe-chars (pfe-raw pfe-f)))
             (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))))
(pfe-row ident-edited-ja-dos
         (pfe-put pfe-f "\346\227\245\r\n")
         (let ((b (find-file-noselect pfe-f)))
           (unwind-protect
               (with-current-buffer b
                 (goto-char (point-max)) (insert (string #x672c ?\n)) (save-buffer)
                 (list buffer-file-coding-system (pfe-chars (pfe-raw pfe-f))))
             (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))))
(pfe-row ident-bom-edited
         (pfe-put pfe-f "\357\273\277h\r\n")
         (let ((b (find-file-noselect pfe-f)))
           (unwind-protect
               (with-current-buffer b
                 (goto-char (point-max)) (insert "x\n") (save-buffer)
                 (list buffer-file-coding-system (pfe-chars (buffer-string)) (pfe-chars (pfe-raw pfe-f))))
             (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))))
;; F. Defaults, and a larger file.
(pfe-row defaults (list (default-value 'buffer-file-coding-system)
                        (with-temp-buffer buffer-file-coding-system)))
(pfe-row large-crlf
         (pfe-put pfe-f (apply #'concat (mapcar (lambda (i) (format "line %d\r\n" i)) (number-sequence 1 5000))))
         (with-temp-buffer (let ((r (insert-file-contents pfe-f)))
                             (list (pfe-size r) (buffer-size) (count-lines (point-min) (point-max))
                                   last-coding-system-used (buffer-substring 1 9)
                                   (progn (goto-char (point-max)) (forward-line -1) (point))))))
(delete-directory pfe-dir t)
(princ (format "%S\n" (file-exists-p pfe-dir)))
