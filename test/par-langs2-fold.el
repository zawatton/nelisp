;;; par-langs2-fold.el --- hideshow and outline -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'hideshow)
(require 'outline)

(defun pl2-hidden (prop)
  (let (acc)
    (dolist (o (overlays-in (point-min) (point-max)))
      (when (overlay-get o 'invisible)
        (push (cons (overlay-start o) (overlay-end o)) acc)))
    (mapconcat (lambda (r) (format "%s-%s" (pl2-pos (car r)) (pl2-pos (cdr r))))
               (sort acc (lambda (a b) (< (car a) (car b))))
               " ")))

(dolist (name pl2-files)
  (pl2-with-file name
    (pl2-say "== %s %S" name major-mode)
    (pl2-try "hs"
      (hs-minor-mode 1)
      (let ((inhibit-message t))
        (hs-hide-all))
      (pl2-say "hs %s" (pl2-hidden 'hs))
      (hs-show-all)
      (pl2-say "hs-shown %s" (pl2-hidden 'hs)))
    (pl2-try "outline"
      (outline-minor-mode 1)
      (goto-char (point-min))
      (let ((n 0) acc)
        (when (outline-on-heading-p t)
          (push (format "%d/%d" (pl2-line) (funcall outline-level)) acc))
        (while (and (< n 300) (outline-next-heading) (not (eobp)))
          (setq n (1+ n))
          (push (format "%d/%d" (pl2-line) (funcall outline-level)) acc))
        (pl2-say "headings %s" (mapconcat #'identity (nreverse acc) " ")))
      (outline-hide-body)
      (pl2-say "outline %s" (pl2-hidden 'outline))
      (outline-show-all))))
