;;; -*- lexical-binding: t; -*-
(when (boundp 'nelisp--current-buffer)
  (let* ((root (expand-file-name ".." (file-name-directory load-file-name)))
         (core (expand-file-name "packages/emacs-lib-core/src/" root))
         (source (expand-file-name "emacs-edit-builtins.el" core))
         form)
    (load (expand-file-name "emacs-word-boundary-data.el" core) nil t)
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (let ((lexical-binding t))
        (while (condition-case nil (setq form (read (current-buffer))) (end-of-file nil))
          (when (and (memq (car-safe form) '(defun defsubst))
                     (memq (cadr form) '(emacs-edit--word-data-code
                                         emacs-edit--word-has-category-p)))
            (eval form t)))))))
(let ((word-separating-categories '((?k . ?r)))
      (word-combining-categories '((?k . ?r) (?r . ?k))))
  (with-temp-buffer
    (insert "abcdｶﾀｶﾅ")
    (goto-char (point-max))
    (forward-word -1)
    (prin1 (buffer-substring (point) (point-max)))
    (terpri)))
