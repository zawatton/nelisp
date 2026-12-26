;;; -*- lexical-binding: t; -*-
(when (or (not (fboundp 'color-values-from-color-spec))
          (null (color-values-from-color-spec "rgbi:1e-3/1.0e-2/1e0")))
  (when (fboundp 'color-values-from-color-spec)
    (fmakunbound 'color-values-from-color-spec))
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-xfaces-1.el"
                          (file-name-directory load-file-name)) nil t))
(prin1 (list (color-values-from-color-spec "rgbi:1e-3/1.0e-2/1e0")
             (color-values-from-color-spec "rgbi:.5/1./0")
             (color-values-from-color-spec "rgbi:1e--3/0/0")))
(terpri)
