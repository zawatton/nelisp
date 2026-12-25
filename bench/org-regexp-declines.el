;;; org-regexp-declines.el --- Native regexp declines in Org context -*- lexical-binding: t; -*-
;; Set ORG_JOURNAL and ORG_JOURNAL_POSITIONS to files from org-journal-generate.py.
(require 'org)
(require 'org-element)

(let ((positions (with-temp-buffer
                   (insert-file-contents (getenv "ORG_JOURNAL_POSITIONS"))
                   (goto-char (point-min))
                   (read (current-buffer))))
      (counts (make-hash-table :test 'eq))
      (native (symbol-function 'nlre--nat-looking-at-program))
      (rows '(list-item begin keyword bracket drawer plain-link begin-src)))
  (with-temp-buffer
    (insert-file-contents (getenv "ORG_JOURNAL"))
    (org-mode)
    (unwind-protect
        (progn
          (fset 'nlre--nat-looking-at-program
                (lambda (regexp)
                  (let ((result (funcall native regexp))
                        (row (cond
                              ((equal regexp org-list-full-item-re) 'list-item)
                              ((equal regexp "[ \t]*#\\+BEGIN_\\(\\S-+\\)") 'begin)
                              ((equal regexp "[ \t]*#\\+\\(\\S-+\\)\\[.*\\]:") 'keyword)
                              ((equal regexp org-link-bracket-re) 'bracket)
                              ((equal regexp org-property-drawer-re) 'drawer)
                              ((equal regexp org-link-plain-re) 'plain-link)
                              ((string-prefix-p "^[ \t]*#\\+BEGIN_SRC" regexp) 'begin-src))))
                    (when row
                      (let ((counts (or (gethash row counts)
                                        (puthash row (cons 0 0) counts))))
                        (setcar counts (1+ (car counts)))
                        (when (eq result t) (setcdr counts (1+ (cdr counts))))))
                    result)))
          (dotimes (index 60)
            (goto-char (nth index positions))
            (org-element-context)))
      (fset 'nlre--nat-looking-at-program native)))
  (dolist (row rows)
    (prin1 (cons row (or (gethash row counts) '(0 . 0))))
    (terpri)))
