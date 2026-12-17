;;; par-startup-buffer-directory.el --- Startup buffer directories -*- lexical-binding: t; -*-
(prin1 (list 'messages-absolute
             (with-current-buffer "*Messages*"
               (file-name-absolute-p default-directory))))
(terpri)
(prin1 (list 'messages-truename-absolute
             (with-current-buffer "*Messages*"
               (file-name-absolute-p (file-truename ".")))))
(terpri)

;; Do not collapse link/.. lexically while anchoring a relative name.
(let ((directory (make-temp-file "par-truename-relative-" t)))
  (unwind-protect
      (progn
        (make-directory (expand-file-name "a/b" directory) t)
        (make-symbolic-link "a/b" (expand-file-name "link" directory))
        (let ((default-directory (file-name-as-directory directory)))
          (prin1 (list 'relative-symlink-parent
                       (equal (file-truename "link/..")
                              (file-truename "a"))))
          (terpri)))
    (delete-directory directory t)))
