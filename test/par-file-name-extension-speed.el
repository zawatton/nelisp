;;; -*- lexical-binding: t -*-
(defmacro cxs3-file-extension-row (label form)
  `(progn
     (princ ,label) (princ " ")
     (prin1 (condition-case err ,form (error (list 'error (car err) (cdr err)))))
     (terpri)))
(dolist (path '("alpha.txt"
                "/long/path/with/abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyz.el"
                "文/字.txt" ".profile" "file." "name.tar.gz"
                "dir.with.dot/name" "foo.c~" "foo.c.~42~"))
  (dolist (period '(nil t))
    (cxs3-file-extension-row (list 'case path period)
                             (file-name-extension path period))))
(dolist (path '(nil 5))
  (cxs3-file-extension-row (list 'error-case path)
                           (file-name-extension path)))
(string-match "\\(keep\\)" "keep")
(let ((before (match-data)))
  (file-name-extension "name.tar.gz")
  (cxs3-file-extension-row 'match-data-preserved (equal before (match-data))))
