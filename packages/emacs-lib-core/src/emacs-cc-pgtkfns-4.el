;;; emacs-cc-pgtkfns-4.el --- pgtkfns.c color primitives -*- lexical-binding: t; -*-

;;; Code:

(defun emacs-cc-pgtkfns-4--check-frame (frame)
  "Signal the GNU-compatible error for an invalid FRAME."
  (unless (and (fboundp 'frame-live-p) (frame-live-p frame))
    (signal 'wrong-type-argument (list 'frame-live-p frame))))

(defun emacs-cc-pgtkfns-4--color-values (color frame)
  "Return COLOR's RGB values on FRAME, or nil when its name is unknown."
  (let ((frame (or frame (and (fboundp 'selected-frame) (selected-frame)))))
    (emacs-cc-pgtkfns-4--check-frame frame)
    (unless (and (fboundp 'window-system) (eq (window-system frame) 'x))
      (signal 'error (list "Window system frame should be used")))
    (unless (stringp color)
      (signal 'wrong-type-argument (list 'stringp color)))
    (or (and (fboundp 'color-values-from-color-spec)
             (color-values-from-color-spec color))
        (and (fboundp 'nelisp-gui-pango-color-values)
             (nelisp-gui-pango-color-values color)))))

(unless (fboundp 'xw-color-defined-p)
  (defun xw-color-defined-p (color &optional frame)
    "Internal function called by `color-defined-p'.
(Note that the Nextstep version of this function ignores FRAME.)"
    (and (emacs-cc-pgtkfns-4--color-values color frame) t)))

(unless (fboundp 'xw-color-values)
  (defun xw-color-values (color &optional frame)
    "Internal function called by `color-values'.
(Note that the Nextstep version of this function ignores FRAME.)"
    (emacs-cc-pgtkfns-4--color-values color frame)))

(unless (fboundp 'xw-display-color-p)
  (defun xw-display-color-p (&optional terminal)
    "Internal function called by `display-color-p'."
    (when terminal (emacs-cc-pgtkfns-4--check-frame terminal))
    (let ((frame (or terminal
                     (and (fboundp 'selected-frame) (selected-frame)))))
      (if (and frame
               (fboundp 'frame-live-p) (frame-live-p frame)
               (fboundp 'window-system) (eq (window-system frame) 'x))
          (let ((cells (and (fboundp 'x-display-color-cells)
                            (x-display-color-cells frame))))
            (and (numberp cells) (> cells 2)))
        (signal 'error
                (list (if terminal
                          "Window system frame should be used"
                        "Frames are not in use or not initialized")))))))

(provide 'emacs-cc-pgtkfns-4)

;;; emacs-cc-pgtkfns-4.el ends here
