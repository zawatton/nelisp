;;; gui-font-lock-rows.el --- Keys in fontified GUI buffers -*- lexical-binding: t; -*-

;; Shared by rows tfe tfo (typed key), cfe cfo (cursor key) and sfe sfo (scroll
;; by three lines) in an Emacs Lisp and an Org buffer with Font Lock on.  Each
;; iteration is one command and the GUI paint that follows it.  The native
;; drawing calls are stubs, so the rows need no display.  From 2026-12-04 to
;; r160 redisplay never fontified, so every row fails unless the text it shows
;; is fontified and the painted glyphs carry faces.

(defvar selfgate-gfl-painted nil)
(defvar nelisp-gui-pango--default-monospace-p)
(defvar nelisp-gui-pango-cell-width)
(defvar nelisp-gui-pango-line-height)
(defvar nelisp-gui-frontend--xcb)

(defun selfgate-gfl--load ()
  "Load the GUI and stub its native drawing calls."
  (let ((load-prefer-newer t) (root (or (getenv "NELISP_HOME") default-directory)))
    (nemacs-main--relocate-load-path root)
    (let ((load-path
           (cons (expand-file-name "packages/nelisp-gui-xcb/src" root) load-path)))
      (load "nelisp-gui-pango" nil t)
      (load "nelisp-gui-frontend" nil t)
      (nelisp-gui-frontend--ensure-full-redisplay)))
  (dolist (stub '((nelisp-gui-xcb-check . t) (nelisp-gui-xcb-call . 0)
                  (nelisp-gui-pango--source) (nelisp-gui-pango--rect)
                  (nelisp-gui-pango-run) (nelisp-gui-menu-paint)))
    (let ((value (cdr stub)))
      (fset (car stub) (lambda (&rest _) value))))
  (fset 'nelisp-gui-pango-row
        (lambda (_r row &rest _) (push row selfgate-gfl-painted)))
  ;; What opening the renderer sets; see ir-tkr-row.el.
  (setq nelisp-gui-pango--default-monospace-p t
        nelisp-gui-pango-cell-width 8 nelisp-gui-pango-line-height 16
        nelisp-gui-frontend--xcb (make-vector 8 0)))

(defun selfgate-gfl--fill (kind)
  "Fill the current buffer with KIND, `el' or `org', and turn on Font Lock."
  (dotimes (i 60)
    (insert
     (if (eq kind 'el)
         (format ";; Function %d does a thing.\n(defun ty-fn-%d (x &optional y)\n  \"Docstring %d with `quoted' text.\"\n  (let ((s \"string\") (n %d))\n    (when (and x y) (message \"%%s %%d\" s n))))\n\n" i i i i)
       (format "* TODO Heading %d :tag:\nSCHEDULED: <2026-01-05 Mon>\n:PROPERTIES:\n:ID: ok-%d\n:END:\nPlain body text of entry %d here.\n- item one\n- item two with *bold*\n** Child %d\nMore text.\n\n" i i i i))))
  (if (eq kind 'el) (emacs-lisp-mode) (org-mode))
  (let ((noninteractive nil)) (font-lock-mode 1)))

(defun selfgate-gfl--check-faces (window)
  "Fail unless the text WINDOW shows is fontified and painted with faces."
  (let ((start (window-start window)))
    (when (text-property-any start (save-excursion (goto-char start)
                                                   (forward-line 15) (point))
                             'fontified nil)
      (error "Visible text is not fontified"))
    (unless (cl-some (lambda (row)
                       (cl-some (lambda (glyph)
                                  (and glyph (emacs-redisplay-glyph-face glyph)))
                                (append (emacs-redisplay-glyph-row-glyphs row) nil)))
                     selfgate-gfl-painted)
      (error "No painted glyph has a face"))))

(defun selfgate-gfl-run (kind operation n)
  "Run OPERATION, `type', `cursor' or `scroll', N times in a KIND buffer."
  (selfgate-gfl--load)
  (let* ((buffer (get-buffer-create "selfgate-gfl"))
         (handle (emacs-redisplay-init))
         (window (emacs-window-selected-window))
         (renderer (vector 0 0 0 0 nil 80 25 (vector 0)
                           nil nil nil (make-vector 4 nil)))
         (last-command-event ?x)
         (paint (lambda ()
                  (emacs-window-set-window-point window (point))
                  (nelisp-gui-pango-paint renderer handle)))
         (step
          (pcase operation
            ('type (lambda () (self-insert-command 1 ?x) (funcall paint)))
            ('cursor (lambda ()
                       (setq this-command 'next-line)
                       (call-interactively #'next-line)
                       (setq last-command 'next-line)
                       (funcall paint)))
            ('scroll (lambda ()
                       ;; Batch mode scrolls by other rules than a GUI frame.
                       (let ((noninteractive nil)) (scroll-up 3))
                       (funcall paint))))))
    (unless (emacs-redisplay--window-xcb-p window)
      (error "The window is not taken for a GUI window"))
    (switch-to-buffer buffer)
    (selfgate-gfl--fill kind)
    (goto-char (point-min))
    (when (eq operation 'type)
      (search-forward (if (eq kind 'el) "Function 2 does a thing."
                        "Plain body text of entry 2 here.")))
    (funcall paint)
    (dotimes (_ (if (eq operation 'cursor) 2 8)) (funcall step))
    (selfgate-gfl--check-faces window)
    (let ((size (buffer-size)) (line (line-number-at-pos))
          (top (line-number-at-pos (window-start window))))
      (pcf-ir-request 0)
      (dotimes (_ n) (funcall step))
      (pcf-ir-request 1)
      (unless (pcase operation
                ('type (= (buffer-size) (+ size n)))
                ('cursor (= (line-number-at-pos) (+ line n)))
                ('scroll (= (line-number-at-pos (window-start window))
                            (+ top (* 3 n)))))
        (error "The %s steps did not move as expected" operation))
      (setq selfgate-gfl-painted nil)
      (nelisp-gui-pango-paint (vector 0 0 0 0 nil 80 25 (vector 0)
                                      nil nil nil (make-vector 4 nil))
                              handle)
      (selfgate-gfl--check-faces window)))
  (princ "IR-ROW-COMPLETE\n"))
