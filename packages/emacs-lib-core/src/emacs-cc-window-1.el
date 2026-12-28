;;; emacs-cc-window-1.el --- window.c primitives -*- lexical-binding: t; -*-

;;; Code:

(declare-function emacs-window-builtins--batch-motion-scan "scroll/emacs-window-batch-scroll")
(declare-function emacs-window-builtins--batch-scroll-width "scroll/emacs-window-batch-scroll")
(declare-function emacs-redisplay--full-row-count "emacs-redisplay")
(declare-function emacs-window-builtins--gui-motion-scan "emacs-window-builtins")

(unless (fboundp 'combine-windows)
  (defun combine-windows (first last)
    "Combine windows from FIRST to LAST inclusive."
    (let ((a (or first (selected-window)))
          (b (or last (selected-window))))
      (unless (window-valid-p a) (signal 'wrong-type-argument (list 'window-valid-p a)))
      (unless (window-valid-p b) (signal 'wrong-type-argument (list 'window-valid-p b)))
      (if (eq a b)
          (error "Cannot combine a window with itself")
        nil))))
(unless (fboundp 'coordinates-in-window-p)
  (defun coordinates-in-window-p (coordinates window)
    "Return non-nil if COORDINATES are in WINDOW."
    (unless (or (null window) (window-live-p window)) (signal 'wrong-type-argument (list 'window-live-p window)))
    (unless (consp coordinates) (signal 'wrong-type-argument (list 'consp coordinates)))
    (let* ((edges (emacs-window-window-edges window))
           (x (car coordinates)) (y (cdr coordinates)))
      (when (and (numberp x) (numberp y)
                 (<= (car edges) x) (< x (nth 2 edges))
                 (<= (cadr edges) y) (< y (nth 3 edges)))
        (cons (- x (car edges)) (- y (cadr edges)))))))
(unless (fboundp 'delete-other-windows-internal)
  (defun delete-other-windows-internal (&optional window root)
    "Make WINDOW fill its frame."
    (ignore root)
    (unless (window-valid-p (or window (selected-window)))
      (signal 'wrong-type-argument (list 'window-valid-p window)))
    (emacs-window-delete-other-windows (or window (selected-window)))))
(unless (fboundp 'delete-window-internal)
  (defun delete-window-internal (window)
    "Remove WINDOW from its frame."
    (unless (or (null window) (windowp window))
      (signal 'wrong-type-argument (list 'windowp window)))
    (if (or (not (window-live-p window)) (one-window-p t))
        (error "Attempt to delete minibuffer or sole ordinary window")
      (emacs-window-delete-window window))))
(unless (fboundp 'frame-old-selected-window)
  (defun frame-old-selected-window (&optional frame)
    "Return old selected window of FRAME."
    (unless (frame-live-p (or frame (selected-frame)))
      (signal 'wrong-type-argument (list 'frame-live-p frame)))
    nil))
(unless (fboundp 'frame-root-window)
  (defun frame-root-window (&optional frame-or-window)
    "Return the root window of FRAME-OR-WINDOW."
    (cond ((null frame-or-window) (selected-window))
          ((windowp frame-or-window) (selected-window))
          ((frame-live-p frame-or-window) (selected-window))
          (t (signal 'wrong-type-argument (list 'frame-live-p frame-or-window))))))
(unless (fboundp 'minibuffer-selected-window)
  (defun minibuffer-selected-window ()
    "Return window selected just before minibuffer window was selected."
    (let ((mini (and (boundp 'emacs-minibuffer--window)
                     emacs-minibuffer--window))
          (saved (and (boundp 'emacs-minibuffer--saved-window)
                      emacs-minibuffer--saved-window)))
      (when (and mini saved
                 (boundp 'emacs-minibuffer--depth)
                 (> emacs-minibuffer--depth 0)
                 (fboundp 'emacs-window-selected-window)
                 (fboundp 'emacs-window-window-live-p)
                 (eq (emacs-window-selected-window) mini)
                 (emacs-window-window-live-p mini)
                 (emacs-window-window-live-p saved))
        saved))))
(unless (fboundp 'move-to-window-line)
  (defun move-to-window-line (arg)
    "Position point relative to the selected window's first screen line."
    (let ((window (and (not noninteractive) (selected-window))))
      (if (and window (display-graphic-p (window-frame window)))
          (let* ((start (max (point-min) (min (point-max) (window-start window))))
                 (height (if (fboundp 'emacs-redisplay--full-row-count)
                             (emacs-redisplay--full-row-count
                              window start (window-body-height window))
                           (window-body-height window)))
                 ;; With the end of the text in view GNU counts the rows
                 ;; above it and the empty ones below it.
                 (height (if (< (cdr (emacs-window-builtins--gui-motion-scan
                                      start height window))
                                (1- height))
                             (1- height)
                           height))
                 (line (if arg (prefix-numeric-value arg) (/ height 2)))
                 ;; A row above the window moves point back from its start.
                 (row (if (< line 0) (+ height line) line))
                 (motion (emacs-window-builtins--gui-motion-scan start row window)))
            (goto-char (car motion))
            (if (and (>= (car motion) (point-max)) (> row (cdr motion)))
                row
              (cdr motion)))
        0))))

(unless (fboundp 'old-selected-window)
  (defun old-selected-window ()
    "Return the old selected window."
    (selected-window)))
(unless (fboundp 'other-window-for-scrolling)
  (defun other-window-for-scrolling ()
    "Return the other window for other window scroll commands."
    (let ((windows (window-list nil 'nomini)))
      (or (cadr (memq (selected-window) windows))
          (and (> (length windows) 1) (car windows))
          (error "There is no other window")))))
(unless (fboundp 'resize-mini-window-internal)
  (defun resize-mini-window-internal (window)
    "Resize mini window WINDOW."
    (unless (windowp window)
      (signal 'wrong-type-argument (list 'window-live-p window)))
    (unless (and (window-live-p window) (window-minibuffer-p window))
      (error "Not a valid minibuffer window"))
    nil))
(unless (fboundp 'run-window-scroll-functions)
  (defun run-window-scroll-functions (&optional window)
    "Run `window-scroll-functions' for WINDOW."
    (let ((win (or window (selected-window))))
      (unless (window-live-p win)
        (signal 'wrong-type-argument (list 'window-live-p win)))
      (run-hook-with-args 'window-scroll-functions win))))

(provide 'emacs-cc-window-1)
;;; emacs-cc-window-1.el ends here
