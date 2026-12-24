;;; nelisp-gui-display.el --- X display queries for the XCB frontend -*- lexical-binding: t; -*-

;; GNU answers `x-display-pixel-width', `x-display-mm-width',
;; `display-monitor-attributes-list' and similar from the X connection
;; (xfns.c).  The standalone stubs signal "Frames are not in use" even when
;; an XCB frame is open, which made packages that query the display while
;; loading (e.g. claude-code-ide) fail in the GUI.  Answer them from the
;; connected screen (xcb_screen_t), as one monitor covering the screen.
;; The reference is GNU's PGTK build: it has no x-server-vendor/-version
;; and its x-display-grayscale-p stub is kept.

(require 'nelisp-gui-xcb)

(declare-function ptr-read-u8 "ext:nelisp" (address &optional offset))

(defvar nelisp-gui-frontend--xcb)

(defvar nelisp-gui-display--name nil
  "Display name of the open connection, recorded when it was opened.")

(defun nelisp-gui-display--check-terminal (terminal)
  "Signal unless TERMINAL designates this XCB display, as xfns.c
check_x_display_info: nil, a live frame or terminal, or this display name."
  (cond ((null terminal) nil)
        ((and (fboundp 'framep) (framep terminal)) nil)
        ((and (fboundp 'terminal-live-p) (terminal-live-p terminal)) nil)
        ((stringp terminal)
         (unless (equal terminal nelisp-gui-display--name)
           (error "Display %s can't be opened" terminal)))
        (t (signal 'wrong-type-argument (list 'frame-live-p terminal)))))

(defun nelisp-gui-display--screen ()
  "Return the connected XCB screen pointer, or signal like GNU."
  (let ((state (and (boundp 'nelisp-gui-frontend--xcb) nelisp-gui-frontend--xcb)))
    (unless (and state (aref state 3) (> (aref state 3) 0))
      (error "Frames are not in use or not initialized"))
    (aref state 3)))

;; xcb_screen_t offsets: width_in_pixels 20, height_in_pixels 22,
;; width_in_millimeters 24, height_in_millimeters 26, backing_stores 36,
;; save_unders 37 (all little-endian).
(defun nelisp-gui-display--u16 (offset)
  (nl-ffi-libffi-u16 (nelisp-gui-display--screen) offset))

(defun nelisp-gui-display--u8 (offset)
  (ptr-read-u8 (nelisp-gui-display--screen) offset))

(defun nelisp-gui-display-pixel-width (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (nelisp-gui-display--u16 20))
(defun nelisp-gui-display-pixel-height (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (nelisp-gui-display--u16 22))
(defun nelisp-gui-display-mm-width (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (nelisp-gui-display--u16 24))
(defun nelisp-gui-display-mm-height (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (nelisp-gui-display--u16 26))
(defun nelisp-gui-display-screens (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (nelisp-gui-display--screen)
  1)
(defun nelisp-gui-display-save-under (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (/= 0 (nelisp-gui-display--u8 37)))
(defun nelisp-gui-display-backing-store (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  (pcase (nelisp-gui-display--u8 36)
    (0 'not-useful) (1 'when-mapped) (_ 'always)))
(defun nelisp-gui-display-max-request-size (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  "GNU returns XMaxRequestSize: the setup's maximum request length in 4-byte
units, not the BIG-REQUESTS limit xcb_get_maximum_request_length reports."
  (nelisp-gui-display--screen)
  (let ((setup (nelisp-gui-xcb-call "xcb_get_setup" [:pointer :pointer]
                                    (aref nelisp-gui-frontend--xcb 0))))
    ;; xcb_setup_t.maximum_request_length: u16 at offset 26.
    (nl-ffi-libffi-u16 setup 26)))

(defun nelisp-gui-display-monitor-attributes-list (&optional terminal)
  (nelisp-gui-display--check-terminal terminal)
  "One monitor spanning the X screen, in GNU's attribute list format."
  (let ((w (nelisp-gui-display-pixel-width)) (h (nelisp-gui-display-pixel-height)))
    (list (list (list 'geometry 0 0 w h)
                (list 'workarea 0 0 w h)
                (list 'mm-size (nelisp-gui-display-mm-width)
                      (nelisp-gui-display-mm-height))
                (cons 'frames (and (fboundp 'frame-list) (frame-list)))
                (cons 'source "XCB")))))

(defun nelisp-gui-display-list ()
  "Names of the displays with an open connection."
  (and (boundp 'nelisp-gui-frontend--xcb) nelisp-gui-frontend--xcb
       nelisp-gui-display--name
       (list nelisp-gui-display--name)))

(defun nelisp-gui-display-get-resource (attribute class &optional component subclass)
  "Look up ATTRIBUTE of CLASS in the window system's resource database.
COMPONENT and SUBCLASS give the optional instance path.  The XCB frontend
reads no resource database, so every lookup answers nil, as GNU does for a
resource that is not set.  The batch definition signals because no window
system is initialized; once a GUI frame exists, packages such as ddskk call
this at load time and must not fail."
  (unless (stringp attribute) (signal 'wrong-type-argument (list 'stringp attribute)))
  (unless (stringp class) (signal 'wrong-type-argument (list 'stringp class)))
  (when component
    (unless (stringp component) (signal 'wrong-type-argument (list 'stringp component))))
  (when subclass
    (unless (stringp subclass) (signal 'wrong-type-argument (list 'stringp subclass))))
  (when (not (eq (null component) (null subclass)))
    (error "x-get-resource: must specify both COMPONENT and SUBCLASS or neither"))
  nil)

(defun nelisp-gui-display-install ()
  "Answer the X display queries from the open XCB connection."
  (setq nelisp-gui-display--name (or (getenv "DISPLAY") ":0"))
  (dolist (entry '((x-display-pixel-width . nelisp-gui-display-pixel-width)
                   (x-display-pixel-height . nelisp-gui-display-pixel-height)
                   (x-display-mm-width . nelisp-gui-display-mm-width)
                   (x-display-mm-height . nelisp-gui-display-mm-height)
                   (x-display-screens . nelisp-gui-display-screens)
                   (x-display-save-under . nelisp-gui-display-save-under)
                   (x-display-backing-store . nelisp-gui-display-backing-store)
                   (x-server-max-request-size . nelisp-gui-display-max-request-size)
                   (x-display-monitor-attributes-list
                    . nelisp-gui-display-monitor-attributes-list)
                   (x-display-list . nelisp-gui-display-list)
                   (x-get-resource . nelisp-gui-display-get-resource)
                   (pgtk-display-monitor-attributes-list
                    . nelisp-gui-display-monitor-attributes-list)))
    (defalias (car entry) (cdr entry))))

(provide 'nelisp-gui-display)
;;; nelisp-gui-display.el ends here
