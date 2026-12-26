;;; par-cxpkg2-vertical-motion-wrap.el --- batch visual line motion -*- lexical-binding: t; -*-
(let ((width (max 1 (1- (window-body-width)))))
  (with-temp-buffer
    (insert (make-string (* 3 width) ?a))
    (goto-char (point-min))
    (prin1 (list (vertical-motion 1) (point)))
    (terpri)))
