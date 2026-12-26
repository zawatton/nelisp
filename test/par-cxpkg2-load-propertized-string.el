;;; par-cxpkg2-load-propertized-string.el --- load literal properties -*- lexical-binding: t; -*-
(let ((value #("a" 0 1 (face bold))))
  (prin1 (text-properties-at 0 value)))
(terpri)
