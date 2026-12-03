;;; stage-ddskk.el --- Transcode public DDSKK source for the benchmark -*- lexical-binding: t; -*-

(let ((source (getenv "TREE_BENCH_DDSKK_CHECKOUT"))
      (destination (getenv "TREE_BENCH_DDSKK")))
  (make-directory destination)
  (dolist (file (directory-files source t "\\.el\\'"))
    (with-temp-buffer
      ;; GNU's decoder handles the ISO-2022-JP variants used by DDSKK.
      (insert-file-contents file)
      (goto-char (point-min))
      (when (re-search-forward "\\bcoding:[ \t]*[-a-zA-Z0-9_]+" (line-end-position) t)
        (replace-match "coding: utf-8" t t))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region nil nil (expand-file-name (file-name-nondirectory file) destination)
                      nil 'silent)))))
