;; -*- lexical-binding: t -*-
;; When lock files are taken and dropped: editing a visiting buffer and
;; write-region with VISIT or LOCKNAME.
(setq default-directory (file-name-as-directory (make-temp-file "lk" t))
      create-lockfiles t inhibit-message t)
(defmacro k (label &rest body)
  `(princ (format "%s: %S\n" ,label (condition-case e (progn ,@body) (error (car e))))))
(defvar k-seen nil)
(add-hook 'write-region-annotate-functions
          (lambda (&rest _) (push (file-locked-p (expand-file-name "f")) k-seen) nil))
(k "write-visit" (progn (write-region "a" nil "f" nil t)
                        (list (length k-seen) (file-locked-p "f"))))
(k "write-lockname" (progn (setq k-seen nil) (write-region "a" nil "g" nil nil "f")
                           (list (length k-seen) (file-locked-p "f"))))
(with-current-buffer (find-file-noselect "q")
  (k "edit" (progn (insert "z") (file-locked-p "q")))
  (k "unmodify" (progn (set-buffer-modified-p nil) (file-locked-p "q")))
  (k "modify-flag" (progn (set-buffer-modified-p t) (file-locked-p "q")))
  (k "kill-after-save" (progn (basic-save-buffer) (file-locked-p "q")))
  (set-buffer-modified-p nil))
(with-current-buffer (find-file-noselect "r")
  (k "empty-delete" (progn (delete-region (point-min) (point-min)) (file-locked-p "r")))
  (k "text-property" (progn (put-text-property (point-min) (point-max) 'a 1) (file-locked-p "r"))))
