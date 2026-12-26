;;; par-locate-library-speed.el --- locate-library comparison shapes -*- lexical-binding: t; -*-
(let ((root (make-temp-file "par-locate-library-speed-" t)))
  (unwind-protect
      (let* ((long-name (concat (make-string 180 ?x) ".el"))
             (unicode-name "cxspeed-文.el"))
        (write-region "" nil (expand-file-name long-name root) nil 'silent)
        (write-region "" nil (expand-file-name unicode-name root) nil 'silent)
        (let ((load-path (list root)))
          (prin1 (list (and (locate-library (file-name-sans-extension long-name))
                            (file-name-nondirectory
                             (locate-library (file-name-sans-extension long-name))))
                       (and (locate-library "cxspeed-文")
                            (file-name-nondirectory (locate-library "cxspeed-文")))
                       (locate-library "missing-cxspeed-library")
                       (condition-case err (locate-library 7)
                         (error (list (car err) (cdr err))))))
          (terpri)))
    (delete-directory root t)))
