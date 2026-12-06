;;; org-journal-ascii-ir.el --- POSIX class instruction-count rows -*- lexical-binding: t; -*-

;; After restoring the runtime dump and reinitializing, load this file and
;; call (org-journal-ascii-ir-run ROW COUNT CONTROL). Run work and control
;; with the same count and subtract control Ir. For the subdirs row, set
;; ORG_JOURNAL_GNU_LISP to the absolute path of GNU 31.1's installed lisp tree.
;; The optional START and STOP functions bracket only the measured loop.

(defvar normal-top-level-add-subdirs-inode-list)

(defun org-journal-ascii-ir-run (row count control &optional start stop)
  (let ((case-fold-search t)
        (regexp "\\`[[:alnum:]]")
        (subject "progmodes")
        (operation (if control #'ignore (symbol-function row)))
        result)
    (cond
     ((memq row '(string-match string-match-p))
      (funcall operation regexp subject)
      (when start (funcall start))
      (dotimes (_ count) (setq result (funcall operation regexp subject)))
      (when stop (funcall stop))
      (unless (or control (= result 0))
        (error "Expected an ASCII match at zero")))
     ((memq row '(ascii-buffer cjk-buffer))
      (with-temp-buffer
        (dotimes (_ 24)
          (insert (if (eq row 'ascii-buffer) "progmodes   " "日本語　　")))
        (let ((operation (if control #'ignore #'re-search-forward))
              (regexp "[[:space:]]+")
              (hits 0))
          (goto-char (point-min))
          (re-search-forward regexp nil t)
          (when start (funcall start))
          (dotimes (_ count)
            (goto-char (point-min))
            (dotimes (_ 24)
              (when (funcall operation regexp nil t)
                (setq hits (1+ hits)))))
          (when stop (funcall stop))
          (unless (= hits (if control 0 (* count 24)))
            (error "Unexpected space match count: %s" hits)))))
     ((eq row 'subdirs)
      (let* ((directory (or (getenv "ORG_JOURNAL_GNU_LISP")
                            (error "Set ORG_JOURNAL_GNU_LISP")))
             (default-directory (file-name-as-directory directory))
             (file-name-handler-alist nil)
             (operation (if control #'ignore #'normal-top-level-add-subdirs-to-load-path)))
        (unless (file-name-absolute-p directory)
          (error "Expected an absolute GNU Lisp directory"))
        (when start (funcall start))
        (dotimes (_ count)
          (let ((load-path (list (directory-file-name directory)))
                (normal-top-level-add-subdirs-inode-list nil))
            (funcall operation)
            (setq result load-path)))
        (when stop (funcall stop))
        (unless (or control
                    (member (expand-file-name "progmodes" directory) result))
          (error "The walk did not reach progmodes"))))
     (t (error "Unknown Ir row: %s" row)))
    (princ "IR-DONE\n")))
