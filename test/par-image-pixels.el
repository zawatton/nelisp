;;; -*- lexical-binding: t; -*-
;; Computed from the literal source colors and Cairo's BGRA byte order.
(require 'image)
(let* ((xbm "#define x_width 3\n#define x_height 1\nstatic unsigned char x_bits[] = {0x05};")
       (xpm "/* XPM */\nstatic char *x[] = {\n\"3 1 3 1\",\n\". c #f00\",\n\"x c None\",\n\"o c #00f\",\n\".xo\"};")
       (p4 (concat "P4\n3 1\n" (unibyte-string 160)))
       (p5 (concat "P5\n2 1\n65535\n" (unibyte-string 128 0 255 255)))
       (p6 (concat "P6\n1 1\n255\n" (unibyte-string 12 34 56))))
  (clear-image-cache t)
  (dolist (case (list (list 'xbm xbm) (list 'xpm xpm)
                      (list 'pbm "P1\n3 1\n101") (list 'pbm "P2\n2 1\n255\n128 255")
                      (list 'pbm "P3\n1 1\n255\n12 34 56")
                      (list 'pbm p4) (list 'pbm p5) (list 'pbm p6)))
    (let* ((spec (create-image (cadr case) (car case) t
                               :foreground "#000000" :background "#ffffff"))
           (surface (emacs-image-surface spec)))
      (princ (format "%s %S %S %S %S\n" (car case) (aref surface 0)
                     (aref surface 2) (append (aref surface 4) nil)
                     (eq surface (emacs-image-surface (copy-tree spec)))))))
  (princ (format "invalid %S\n"
                 (emacs-image-surface '(image :type pbm :data "P4\n8 8\n"))))
  (clear-image-cache t))
