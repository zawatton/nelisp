;;; par-cxman4-connection-local-file-settings.el --- connection-local file settings parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-files-gnu.el"
                         (file-name-directory test-file)))
      (dolist (name '("emacs-files-gnu--original-null-device"
                      "emacs-files-gnu--original-exec-suffixes"
                      "null-device" "exec-suffixes"))
        (goto-char (point-min))
        (let ((start (concat "(def" (if (string-prefix-p "emacs-files-gnu--original" name) "var " "un ") name)))
          (search-forward start)
          (backward-char (length start))
          (eval (read (current-buffer)) t))))))
(defun cxman4-file-setting-capture (function &rest args)
  (condition-case err (apply function args)
    (error (list (car err) (cdr err)))))
(prin1
 (list (let ((null-device "stub-null") (exec-suffixes '(".unit")))
         (list (null-device) (exec-suffixes)))
       (let ((null-device "") (exec-suffixes nil))
         (list (null-device) (exec-suffixes)))
       (cxman4-file-setting-capture #'null-device 1)
       (cxman4-file-setting-capture #'exec-suffixes 1)))
(terpri)
