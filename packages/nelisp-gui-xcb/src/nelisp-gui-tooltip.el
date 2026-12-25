;;; nelisp-gui-tooltip.el --- help-echo tooltips for the XCB frontend -*- lexical-binding: t; -*-

;; GNU's `tooltip-mode' shows a `help-echo' (mode line) or menu `:help'
;; text after the pointer rests for `tooltip-delay' seconds, in a GTK
;; tooltip window.  This draws the same GTK tooltip styling from an
;; offscreen GtkLabel into the frame, next to the pointer.

(require 'nelisp-gui-xcb)

(declare-function ptr-read-u32 "ext:nelisp" (address &optional offset))

(defvar nelisp-gui-frontend--paint-needed)
(defvar nelisp-gui-pango-force-paint)
(defvar tooltip-delay)

(defvar nelisp-gui-tooltip--state nil
  "Shown tooltip: [ROOT X Y WIDTH HEIGHT SCALE TEXT], or nil.")
(defvar nelisp-gui-tooltip--pending nil
  "(KEY TEXT X Y TIMER) of a tooltip waiting for its delay, or nil.")

(defun nelisp-gui-tooltip--repaint ()
  (setq nelisp-gui-frontend--paint-needed t)
  (when (boundp 'nelisp-gui-pango-force-paint)
    (setq nelisp-gui-pango-force-paint t)))

(defun nelisp-gui-tooltip-hide ()
  "Remove the shown or pending tooltip."
  (when nelisp-gui-tooltip--pending
    (let ((timer (nth 4 nelisp-gui-tooltip--pending)))
      (when timer (cancel-timer timer)))
    (setq nelisp-gui-tooltip--pending nil))
  (when nelisp-gui-tooltip--state
    (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer]
                         (aref nelisp-gui-tooltip--state 0))
    (setq nelisp-gui-tooltip--state nil)
    (nelisp-gui-tooltip--repaint)))

(defun nelisp-gui-tooltip--style (widget css)
  "Apply CSS to WIDGET through its own provider (user priority)."
  (let ((provider (nelisp-gui-xcb-call "gtk_css_provider_new" [:pointer]))
        (data (nl-ffi-memory-cstring css)))
    (unwind-protect
        (progn
          (nelisp-gui-xcb-call "gtk_css_provider_load_from_data"
                               [:sint32 :pointer :pointer :sint64 :pointer]
                               provider (nl-ffi-memory-address data) -1 0)
          (nelisp-gui-xcb-call "gtk_style_context_add_provider"
                               [:void :pointer :pointer :uint32]
                               (nelisp-gui-xcb-call "gtk_widget_get_style_context"
                                                    [:pointer :pointer] widget)
                               provider 800))
      (nl-ffi-memory-release data))))

(defun nelisp-gui-tooltip--build (text x y)
  "Render TEXT as a GTK tooltip offscreen and record it at pixel X, Y."
  (when (and (fboundp 'nelisp-gui-menu-bar--gtk-init) (nelisp-gui-menu-bar--gtk-init))
    (let* ((root (nelisp-gui-xcb-call "gtk_offscreen_window_new" [:pointer]))
           (label (nelisp-gui-menu-bar--gtk-string "gtk_label_new" text)))
      ;; Adwaita styles the `tooltip' CSS node, which an offscreen window is
      ;; not; give it the same dark tooltip look explicitly.
      (nelisp-gui-tooltip--style root
        "* { background-color: rgba(0,0,0,0.85); border-radius: 5px; }")
      (nelisp-gui-tooltip--style label "* { color: #ffffff; }")
      (dolist (edge '("start" "end" "top" "bottom"))
        (nelisp-gui-xcb-call (concat "gtk_widget_set_margin_" edge)
                             [:void :pointer :sint32] label 6))
      (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] root label)
      (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] root)
      (nelisp-gui-xcb-call "gtk_widget_show_now" [:void :pointer] root)
      (let* ((size (nelisp-gui-menu-bar--native-size root))
             (scale (cdr size))
             (alloc (nl-ffi-memory-allocate 16)))
        (unwind-protect
            (let ((p (nl-ffi-memory-address alloc)))
              (dotimes (_ 8)
                (when (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32]))
                  (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)))
              (nelisp-gui-xcb-call "gtk_widget_get_allocation" [:void :pointer :pointer] root p)
              (let* ((w (* scale (ptr-read-u32 p 8))) (h (* scale (ptr-read-u32 p 12)))
                     (frame (emacs-frame-selected-frame))
                     (fw (emacs-frame-frame-pixel-width frame))
                     (fh (emacs-frame-frame-pixel-height frame))
                     ;; Below-right of the pointer, kept inside the frame.
                     (tx (max 0 (min (+ x 12) (- fw w))))
                     (ty (if (< (+ y 20 h) fh) (+ y 20) (max 0 (- y h 8)))))
                (setq nelisp-gui-tooltip--state (vector root tx ty w h scale text))))
          (nl-ffi-memory-release alloc))))))

(defun nelisp-gui-tooltip-request (key text x y)
  "Show TEXT for the pointer target KEY at X, Y after `tooltip-delay'.
A request for the target already shown or pending does nothing; a nil
TEXT hides any tooltip."
  (cond
   ((or (null text) (not (stringp text)) (string-empty-p text))
    (nelisp-gui-tooltip-hide))
   ((and nelisp-gui-tooltip--pending (equal (car nelisp-gui-tooltip--pending) key)))
   ((and nelisp-gui-tooltip--state (null nelisp-gui-tooltip--pending)
         (equal (aref nelisp-gui-tooltip--state 6) text)))
   (t
    (nelisp-gui-tooltip-hide)
    (let ((delay (if (and (boundp 'tooltip-delay) (numberp tooltip-delay)) tooltip-delay 0.7)))
      (setq nelisp-gui-tooltip--pending
            (list key text x y
                  (run-at-time delay nil
                               (lambda ()
                                 (let ((pending nelisp-gui-tooltip--pending))
                                   (setq nelisp-gui-tooltip--pending nil)
                                   (when pending
                                     (condition-case nil
                                         (progn
                                           (nelisp-gui-tooltip--build
                                            (nth 1 pending) (nth 2 pending) (nth 3 pending))
                                           (nelisp-gui-tooltip--repaint))
                                       (error nil))))))))))))

(defun nelisp-gui-tooltip-paint (renderer)
  "Draw the shown tooltip into RENDERER."
  (let ((state nelisp-gui-tooltip--state))
    (when state
      (let ((cr (aref renderer 1)) (scale (aref state 5)))
        (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
        (nelisp-gui-xcb-call "cairo_translate" [:void :pointer :double :double]
                             cr (float (aref state 1)) (float (aref state 2)))
        (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                             cr (float scale) (float scale))
        (nelisp-gui-xcb-widget-draw (aref state 0) cr)
        (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr)))))

(provide 'nelisp-gui-tooltip)
;;; nelisp-gui-tooltip.el ends here
