;;; par-subdirs-walk-order.el --- Startup walk exclusions and ordering -*- lexical-binding: t; -*-

(defvar normal-top-level-add-subdirs-inode-list)

(let* ((root (make-temp-file "par-subdirs-walk-" t))
       (default-directory (file-name-as-directory root))
       (normal-top-level-add-subdirs-inode-list nil))
  (unwind-protect
      (progn
        (dolist (dir '("zeta/deep/leaf" "Beta/deep" "alpha/one" "alpha/two"
                       "skip/child" "RCS/child" "CVS/child" "rcs/child"
                       "cvs/child" ".hidden/child" "alpha/.private/child"
                       "_excluded/child"))
          (make-directory dir t))
        (write-region "" nil "skip/.nosearch" nil 'silent)
        (write-region "" nil "regular.el" nil 'silent)
        (make-symbolic-link "alpha" "linked")
        (make-symbolic-link "missing" "dangling")
        (make-symbolic-link ".." "zeta/back")
        (dolist (pass '(first repeat))
          (let ((load-path (list "/before" root "/after" nil)))
            (normal-top-level-add-subdirs-to-load-path)
            (prin1 (cons pass
                         (mapcar (lambda (path)
                                   (cond ((equal path root) :root)
                                         ((and path (string-prefix-p default-directory path))
                                          (substring path (length default-directory)))
                                         (t path)))
                                 load-path)))
            (terpri))))
    (delete-directory root t)))
