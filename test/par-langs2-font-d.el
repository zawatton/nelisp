;;; par-langs2-font-d.el --- font-lock faces of whole files -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(dolist (name '("html.html" "xml.xml" "Makefile" "awk.awk" "lisp.lisp" "scheme.scm"))
  (pl2-with-file name
    (pl2-say "== %s %S" name major-mode)
    (font-lock-set-defaults)
    (font-lock-ensure)
    (let ((pos (point-min)))
      (while (< pos (point-max))
        (let ((next (next-single-property-change pos 'face nil (point-max)))
              (face (get-text-property pos 'face)))
          (when face
            (pl2-say "%s+%d %S" (pl2-pos pos) (- next pos) face))
          (setq pos next))))))
