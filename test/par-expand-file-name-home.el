;;; par-expand-file-name-home.el --- HOME after startup -*- lexical-binding: t; -*-

(let ((home (getenv "HOME")))
  (unless (and home (file-directory-p home))
    (error "The test requires an isolated startup HOME"))
  (let* ((temporary (make-temp-file "par-file-name-home-" t))
         (startup (equal (expand-file-name "~") (directory-file-name home))))
    (unwind-protect
        (let ((process-environment (copy-sequence process-environment)))
          (setenv "HOME" temporary)
          (prin1 (list startup
                       (equal (expand-file-name "~") temporary)
                       (equal (expand-file-name "~/child")
                              (concat temporary "/child"))))
          (terpri))
      (delete-directory temporary))))
