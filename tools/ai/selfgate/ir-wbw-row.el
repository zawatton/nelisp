;;; ir-wbw-row.el --- window-body-width in a side-by-side split -*- lexical-binding: t; -*-

;; Packages ask for the body width of a window many times per command.  In a
;; side-by-side split it comes from the painter's geometry, cached per window
;; with the layout tick; the row also checks the cached value.

(load (expand-file-name "gui-font-lock-rows.el" (file-name-directory load-file-name))
      nil t t)

(declare-function pcf-ir-request nil (which))

(defun selfgate-wbw (n)
  "Call `window-body-width' N times in the left window of a GUI split."
  (selfgate-gfl--load)
  (fset 'display-graphic-p (lambda (&rest _) t))
  (let* ((handle (emacs-redisplay-init))
         (renderer (vector 0 0 0 0 nil 80 25 (vector 0)
                           nil nil nil (make-vector 4 nil)))
         (noninteractive nil)
         (window nil) (width nil))
    (setq nelisp-gui-frontend--redisplay handle)
    (switch-to-buffer (get-buffer-create "selfgate-wbw"))
    (insert (make-string 200 ?x) "\n")
    (split-window-right)
    (setq window (emacs-window-selected-window))
    (unless (emacs-redisplay--window-xcb-p window)
      (error "The window is not taken for a GUI window"))
    (nelisp-gui-pango-paint renderer handle)
    ;; The first calls fill the cache.
    (dotimes (_ 4) (setq width (window-body-width window)))
    (pcf-ir-request 0)
    (dotimes (_ n) (setq width (window-body-width window)))
    (pcf-ir-request 1)
    (unless (and (integerp width) (<= 1 width (window-total-width window)))
      (error "window-body-width gave %S in a split of %S columns"
             width (window-total-width window)))
    ;; The cached width must be what a fresh computation gives.
    (when (fboundp 'emacs-window-builtins--body-width)
      (let ((fresh (emacs-window-builtins--body-width window)))
        (unless (equal (cons width (window-body-width window t)) fresh)
          (error "window-body-width cached %S, computed %S"
                 (cons width (window-body-width window t)) fresh)))))
  (princ "IR-ROW-COMPLETE\n"))

;;; ir-wbw-row.el ends here
