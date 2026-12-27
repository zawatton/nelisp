;;; par-langs2-common.el --- shared helpers of the par-langs2 rows -*- lexical-binding: t; -*-

;; Loaded by test/par-langs2-*.el.  It has no .gnu file of its own, so the
;; row runner skips it.  The sources under test/par-langs2-files/ are copied
;; from the GNU Emacs 31.1 tree (test/lisp/progmodes resources,
;; test/manual/indent, etc/ and a few C, Java and awk files), except css.css,
;; sql.sql and lisp.lisp, for which GNU ships no sample.

(require 'cl-lib)

(setq debug-on-error nil
      enable-local-variables nil
      enable-dir-local-variables nil)

(defvar pl2-dir
  (expand-file-name "par-langs2-files/" (file-name-directory load-file-name)))

(defvar pl2-files
  '("elisp.el" "c.c" "c2.c" "cpp.cpp" "java.java" "python.py" "js.js"
    "js-chain.js" "sh.sh" "perl.pl" "ruby.rb" "sql.sql" "css.css" "scss.scss"
    "less.less" "html.html" "xml.xml" "Makefile" "awk.awk" "lisp.lisp"
    "scheme.scm"))

(defun pl2-say (fmt &rest args)
  (princ (apply #'format fmt args))
  (terpri))

(defmacro pl2-try (label &rest body)
  "Run BODY; print an error it signals under LABEL."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body)
     (error (pl2-say "%s ERROR %S" ,label err))))

(defmacro pl2-with-file (name &rest body)
  "Visit a copy of source file NAME in its own mode and run BODY there."
  (declare (indent 1))
  `(let ((buf (generate-new-buffer ,name)))
     (unwind-protect
         (with-current-buffer buf
           (insert-file-contents (expand-file-name ,name pl2-dir))
           (goto-char (point-min))
           (pl2-try ,name
             (setq buffer-file-name (expand-file-name ,name pl2-dir))
             (set-auto-mode)
             (set-buffer-modified-p nil)
             ,@body))
       (with-current-buffer buf
         (set-buffer-modified-p nil)
         (setq buffer-file-name nil))
       (kill-buffer buf))))

(defun pl2-line (&optional pos)
  (line-number-at-pos (or pos (point)) t))

(defun pl2-pos (pos)
  "POS as LINE:COLUMN."
  (and pos
       (save-excursion
         (goto-char pos)
         (format "%d:%d" (pl2-line) (- pos (line-beginning-position))))))

(provide 'par-langs2-common)
;;; par-langs2-common.el ends here
