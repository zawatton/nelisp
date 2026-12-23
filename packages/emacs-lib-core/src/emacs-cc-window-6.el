;;; emacs-cc-window-6.el --- Window geometry C-core primitives -*- lexical-binding: t; -*-

(defun emacs-cc-window-6--check (window predicate)
  (unless (funcall predicate window)
    (signal 'wrong-type-argument (list predicate window)))
  window)

(defun emacs-cc-window-6--window (window predicate)
  (emacs-cc-window-6--check (or window (selected-window)) predicate))

(unless (fboundp 'window-text-height)
  (defun window-text-height (&optional window pixelwise)
    "Return the height in lines of the text display area of WINDOW."
    (window-body-height (emacs-cc-window-6--window window 'window-live-p) pixelwise)))

(unless (fboundp 'window-text-width)
  (defun window-text-width (&optional window pixelwise)
    "Return the width in columns of the text display area of WINDOW."
    (window-body-width (emacs-cc-window-6--window window 'window-live-p) pixelwise)))

(unless (fboundp 'window-top-child)
  (defun window-top-child (&optional window)
    "Return the topmost child window of window WINDOW."
    (let ((win (emacs-cc-window-6--window window 'window-valid-p)))
      (when (eq (emacs-window-direction win) 'vertical)
        (car (emacs-window-children win))))))

(unless (fboundp 'window-top-line)
  (defun window-top-line (&optional window)
    "Return top line of window WINDOW."
    (let ((win (emacs-cc-window-6--window window 'window-valid-p)))
      (- (cadr (emacs-window-window-edges win))
         (emacs-cc-window-5--top-offset win)))))

(unless (fboundp 'window-total-height)
  (defun window-total-height (&optional window round)
    "Return the height of window WINDOW in canonical lines."
    (ignore round)
    (emacs-window-total-lines
     (emacs-cc-window-6--window window 'window-valid-p))))

(unless (fboundp 'window-total-width)
  (defun window-total-width (&optional window round)
    "Return the total width of window WINDOW in canonical columns."
    (ignore round)
    (emacs-window-total-cols
     (emacs-cc-window-6--window window 'window-valid-p))))

(unless (fboundp 'window-use-time)
  (defun window-use-time (&optional window)
    "Return the use time of window WINDOW."
    (emacs-window-use-time
     (emacs-cc-window-6--window window 'window-live-p))))

(unless (fboundp 'window-vscroll)
  (defun window-vscroll (&optional window pixels-p)
    "Return the amount by which WINDOW is scrolled vertically."
    (emacs-cc-window-6--window window 'window-valid-p)
    (ignore pixels-p)
    0))

(unless (fboundp 'window-full-width-p)
  ;; GNU lisp/window.el (not vendored); org-fit-window-to-buffer calls it.
  (defun window-full-width-p (&optional window)
    "Return non-nil if WINDOW is as wide as its frame."
    (let ((window (or window (selected-window))))
      (= (window-total-width window)
         (window-total-width (frame-root-window window))))))

;; Verbatim from GNU lisp/window.el; `line-move' in simple.el needs it.
(unless (fboundp 'window-normalize-window)
(defun window-normalize-window (window &optional live-only)
  "Return window specified by WINDOW.
If WINDOW is nil, return the selected window.  Otherwise, if
WINDOW is a live or an internal window, return WINDOW; if
LIVE-ONLY is non-nil, return WINDOW for a live window only.
Otherwise, signal an error.

This function is commonly used to process the (usually optional)
\"WINDOW\" argument of window related functions where nil stands
for the selected window."
  (cond
   ((null window)
    (selected-window))
   (live-only
    (if (window-live-p window)
	window
      (error "%s is not a live window" window)))
   ((window-valid-p window)
    window)
   (t
    (error "%s is not a valid window" window)))))

;; Verbatim from GNU lisp/window.el; `line-move' in simple.el needs it.
(unless (fboundp 'truncated-partial-width-window-p)
(defun truncated-partial-width-window-p (&optional window)
  "Return non-nil if lines in WINDOW are specifically truncated due to its width.
WINDOW must be a live window and defaults to the selected one.
Return nil if WINDOW is not a partial-width window
 (regardless of the value of `truncate-lines').
Otherwise, consult the value of `truncate-partial-width-windows'
 for the buffer shown in WINDOW."
  (setq window (window-normalize-window window t))
  (unless (window-full-width-p window)
    (let ((t-p-w-w (buffer-local-value 'truncate-partial-width-windows
				       (window-buffer window))))
      (if (integerp t-p-w-w)
	  (< (window-total-width window) t-p-w-w)
        t-p-w-w)))))

;; A terminal window has no scroll bars; `window-edges' below asks for them.
(unless (fboundp 'window-current-scroll-bars)
  (defun window-current-scroll-bars (&optional window)
    "Return WINDOW's current scroll bar types, none in this backend."
    (ignore window)
    (cons nil nil)))

;; Verbatim from GNU lisp/window.el; `line-move' in simple.el needs it.
(unless (fboundp 'window-edges)
(defun window-edges (&optional window body absolute pixelwise)
  "Return a list of the edge distances of WINDOW.
WINDOW must be a valid window and defaults to the selected one.
The list returned has the form (LEFT TOP RIGHT BOTTOM).

If the optional argument BODY is nil, this means to return the
edges corresponding to the total size of WINDOW.  BODY non-nil
means to return the edges of WINDOW's body (aka text area).  If
BODY is non-nil, WINDOW must specify a live window.

Optional argument ABSOLUTE nil means to return edges relative to
the position of WINDOW's native frame.  ABSOLUTE non-nil means to
return coordinates relative to the origin - the position (0, 0) -
of FRAME's display.  On non-graphical systems this argument has
no effect.

Optional argument PIXELWISE nil means to return the coordinates
in terms of the canonical character width and height of WINDOW's
frame, rounded if necessary.  PIXELWISE non-nil means to return
the coordinates in pixels where the values for RIGHT and BOTTOM
are one more than the actual value of these edges.  Note that if
ABSOLUTE is non-nil, PIXELWISE is implicitly non-nil too."
  (declare (side-effect-free t))
  (let* ((window (window-normalize-window window body))
	 (frame (window-frame window))
	 (border-width (frame-internal-border-width frame))
	 (char-width (frame-char-width frame))
	 (char-height (frame-char-height frame))
	 (left (if pixelwise
		   (+ (window-pixel-left window) border-width)
		 (+ (window-left-column window)
		    (/ border-width char-width))))
	 (left-body
	  (when body
	    (+ (window-pixel-left window) border-width
	       (if (eq (car (window-current-scroll-bars window)) 'left)
		   (window-scroll-bar-width window)
		 0)
	       (nth 0 (window-fringes window))
	       (* (or (nth 0 (window-margins window)) 0) char-width))))
	 (top (if pixelwise
		  (+ (window-pixel-top window) border-width)
		(+ (window-top-line window)
		   (/ border-width char-height))))
	 (top-body
	  (when body
	    (+ (window-pixel-top window) border-width
	       (window-header-line-height window)
	       (window-tab-line-height window))))
	 (right (+ left (if pixelwise
			    (window-pixel-width window)
			  (window-total-width window))))
	 (right-body (and body (+ left-body (window-body-width window t))))
	 (bottom (+ top (if pixelwise
			    (window-pixel-height window)
			  (window-total-height window))))
	 (bottom-body (and body (+ top-body (window-body-height window t)))))
    (if absolute
	(let* ((native-edges (frame-edges frame 'native-edges))
	       (left-off (nth 0 native-edges))
	       (top-off (nth 1 native-edges)))
	      (if body
		  (list (+ left-body left-off) (+ top-body top-off)
			(+ right-body left-off) (+ bottom-body top-off))
		(list (+ left left-off) (+ top top-off)
		      (+ right left-off) (+ bottom top-off))))
      (if body
	  (if pixelwise
	      (list left-body top-body right-body bottom-body)
	    (list (/ left-body char-width) (/ top-body char-height)
		  ;; Round up.
		  (/ (+ right-body char-width -1) char-width)
		  (/ (+ bottom-body char-height -1) char-height)))
	(list left top right bottom))))))

;; Verbatim from GNU lisp/window.el; `line-move' in simple.el needs it.
(unless (fboundp 'window-body-edges)
(defun window-body-edges (&optional window)
  "Return a list of the edge coordinates of WINDOW's body.
The return value is that of `window-edges' called with argument
BODY non-nil."
  (declare (side-effect-free t))
  (window-edges window t)))

;; Verbatim from GNU lisp/window.el; `line-move' in simple.el needs it.
(unless (fboundp 'window-body-pixel-edges)
(defun window-body-pixel-edges (&optional window)
  "Return a list of the edge pixel coordinates of WINDOW's body.
The return value is that of `window-edges' called with arguments
BODY and PIXELWISE non-nil."
  (declare (side-effect-free t))
  (window-edges window t nil t)))

(unless (fboundp 'window-inside-edges)
  (defalias 'window-inside-edges 'window-body-edges))

(unless (fboundp 'window-inside-pixel-edges)
  (defalias 'window-inside-pixel-edges 'window-body-pixel-edges))

(provide 'emacs-cc-window-6)
