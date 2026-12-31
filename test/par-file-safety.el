;;; -*- lexical-binding: t; -*-
(let* ((root (make-temp-file "par-files-" t))
       (default-directory (file-name-as-directory root)))
  (unwind-protect
      (progn
        (make-directory (expand-file-name "target/child" root) t)
        (make-symbolic-link "target/child" (expand-file-name "alias" root))
        (make-symbolic-link "/" (expand-file-name "atroot" root))
        (make-symbolic-link "loop" (expand-file-name "loop" root))
        (write-region "data" nil (expand-file-name "target/child/file" root) nil 'silent)
        (make-symbolic-link "target/child/file" (expand-file-name "linked-file" root))
        (dolist (name '("alias/file" "alias/../missing" "alias/missing" "linked-file" "missing"))
          (prin1 (substring (file-truename name) (length root))) (terpri))
        (prin1 (file-truename "atroot/dev/null")) (terpri)
        (prin1 (condition-case err (file-truename "loop") (error (car err)))) (terpri)
        (unless (= 0 (call-process "mkfifo" nil nil nil (expand-file-name "fifo" root)))
          (error "Cannot create FIFO fixture"))
        (dolist (name '("target/child/file" "linked-file" "target" "missing" "/dev/null" "fifo"))
          (prin1 (file-regular-p (expand-file-name name root))) (terpri)))
    ;; The plain reader's recursive directory deletion may follow links.
    ;; Unlink every fixture link before removing the temporary directory.
    (dolist (name '("atroot" "alias" "loop" "linked-file"))
      (let ((link (expand-file-name name root)))
        (when (file-symlink-p link) (delete-file link))))
    (delete-directory root t)))
