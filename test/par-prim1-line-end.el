;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert (propertize "x日本a\n語\tbb\n末尾z" 'face 'bold))
  (narrow-to-region 2 (1- (point-max)))
  (goto-char 7)
  (prin1 (list (line-end-position) (line-end-position 2)
               (line-end-position 0) (line-end-position -7)
               (line-end-position 99) (point)))
  (terpri)
  (insert "\n")
  (setq-local cache-long-scans nil)
  (prin1 (list (line-end-position) (line-end-position 0) (point)))
  (terpri))
