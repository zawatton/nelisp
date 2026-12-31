;;; par-delete-tree.el --- A tree with files is deleted as GNU does  -*- lexical-binding: t; -*-

;; 2026-12-31: on Windows the removal of a file inside the tree ended in
;; permission-denied, because "not a directory" had no errno of its own.

;;; Code:

(let* ((dir (make-temp-file "par-delete-tree" t))
       (file (expand-file-name "a.xml" dir))
       (sub (expand-file-name "sub" dir))
       (try (lambda (f) (condition-case err (funcall f)
                          (error (list (car err) (nth 1 err) (nth 2 err)))))))
  (make-directory (expand-file-name "deeper" sub) t)
  (dolist (f (list file (expand-file-name "b.txt" sub)
                   (expand-file-name "deeper/c.txt" sub)))
    (write-region "x" nil f nil 'silent))
  (prin1 (list 'not-empty (funcall try (lambda () (delete-directory sub)))
               (file-directory-p sub)))
  (terpri)
  (prin1 (list 'subtree (funcall try (lambda () (delete-directory sub t)))
               (file-exists-p sub) (file-exists-p file)))
  (terpri)
  (prin1 (list 'tree (funcall try (lambda () (delete-directory dir t)))
               (file-exists-p dir)))
  (terpri)
  (prin1 (list 'gone (funcall try (lambda () (delete-directory dir t)))))
  (terpri))

;;; par-delete-tree.el ends here
