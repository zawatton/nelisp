;;; par-frame-char-size-batch.el --- character cell size in batch mode  -*- lexical-binding: t; -*-
(princ (format "%S %S %S %S\n" (frame-char-width) (frame-char-height) (frame-char-width (selected-frame)) (frame-char-height (selected-frame))))
(princ (format "%S %S\n" (default-font-width) (default-font-height)))
(princ (format "%S\n" (list (frame-width) (frame-pixel-width))))
(princ (format "%S\n" (list (window-text-width) (window-body-width nil t) (window-pixel-width) (window-font-width))))
;;; par-frame-char-size-batch.el ends here
