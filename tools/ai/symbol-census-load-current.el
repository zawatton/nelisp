;;; symbol-census-load-current.el --- load current comparison owners -*- lexical-binding: t; -*-
(let ((root (expand-file-name "../.." (file-name-directory load-file-name))))
  (load (expand-file-name "packages/emacs-lib-core/src/emacs-c-vars-gnu.el" root)
        nil t)
  (when (fboundp 'nl-ffi-call)
    (let ((source (expand-file-name "packages/emacs-lib-core/src/emacs-fns.el" root)))
      (with-temp-buffer
        (insert-file-contents source)
        (goto-char (point-min))
        (unless (search-forward ";; GNU's `null' is a C subr with no variable cell."
                                nil t)
          (error "null owner cleanup not found"))
        (goto-char (match-beginning 0))
        (eval (read (current-buffer))))))
  ;; Default-value comparisons load only their relevant owners in the row.
  (when (fboundp 'emacs-buffer--copy-buffer-properties-to-string)
    (when (and (fboundp 'advice-remove)
               (fboundp 'emacs-buffer--native-buffer-string-around))
      (advice-remove 'buffer-string 'emacs-buffer--native-buffer-string-around))
    (let ((source (expand-file-name
                   "packages/emacs-lib-core/src/files-standalone-buffer.el" root)))
      (with-temp-buffer
        (insert-file-contents source)
        (goto-char (point-min))
        (unless (search-forward "(defun buffer-string" nil t)
          (error "buffer-string owner definition not found"))
        (goto-char (match-beginning 0))
        (eval (read (current-buffer)))))))
