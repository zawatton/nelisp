;;; par-langs2-imenu.el --- imenu and which-function -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'imenu)
(require 'which-func)

(defun pl2-index (alist depth)
  (dolist (item alist)
    (cond
     ((imenu--subalist-p item)
      (pl2-say "%s%s/" (make-string depth ?\s) (car item))
      (pl2-index (cdr item) (1+ depth)))
     (t
      (let ((pos (if (consp (cdr item)) (cadr item) (cdr item))))
        (pl2-say "%s%s %s" (make-string depth ?\s)
                 (substring-no-properties (car item))
                 (cond ((markerp pos) (pl2-line (marker-position pos)))
                       ((overlayp pos) (pl2-line (overlay-start pos)))
                       ((and (integerp pos) (> pos 0)) (pl2-line pos))
                       (t pos))))))))

(dolist (name pl2-files)
  (pl2-with-file name
    (pl2-say "== %s %S" name major-mode)
    (pl2-try "imenu"
      (pl2-index (funcall imenu-create-index-function) 0))
    (pl2-try "which"
      (setq imenu--index-alist nil)
      (which-function-mode 1)
      (let ((line 1) last)
        (goto-char (point-min))
        (while (not (eobp))
          (when (= 1 (% line 4))
            (let ((f (save-excursion (end-of-line) (which-function))))
              (unless (equal f last)
                (setq last f)
                (pl2-say "which %d %s" line (and f (substring-no-properties f))))))
          (forward-line 1)
          (setq line (1+ line)))))))
