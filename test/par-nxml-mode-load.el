;;; par-nxml-mode-load.el --- nxml-mode starts  -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "<a x=\"1\"><b>t</b><!-- c --></a>\n")
  (nxml-mode)
  (princ (format "%S\n" major-mode))
  (font-lock-ensure)
  (princ (format "%S\n" (list (get-text-property 2 'face) (get-text-property 1 'face) (get-text-property 5 'face) (get-text-property 12 'face)))))
;;; par-nxml-mode-load.el ends here
