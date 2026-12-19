;;; ir-ckr-row.el --- Cursor key and its paint -*- lexical-binding: t; -*-

;; One `next-line' in a plain 480-line buffer and the GUI paint that follows it.
;; The native drawing calls are stubs, so the row needs no display.  The row
;; fails unless every key moved the painted cursor down one row and was painted
;; by the retained cursor path.

(defvar selfgate-ckr-painted nil)
(defvar nelisp-gui-pango--default-monospace-p)

(defun selfgate-ckr (n)
  "Type N characters at the end of a line, painting after each.
The line has 35 characters and 9 more keys are typed outside the window, so
N must stay below 36 to keep it on one 80-column row."
  (let ((load-prefer-newer t) (root (or (getenv "NELISP_HOME") default-directory)))
    (nemacs-main--relocate-load-path root)
    (let ((load-path
           (cons (expand-file-name "packages/nelisp-gui-xcb/src" root) load-path)))
      (load "nelisp-gui-pango" nil t)
      (load "nelisp-gui-frontend" nil t)
      ;; The dump holds the small terminal redisplay; the GUI start replaces it.
      (nelisp-gui-frontend--ensure-full-redisplay)))
  (dolist (stub '((nelisp-gui-xcb-check . t) (nelisp-gui-xcb-call . 0)
                  (nelisp-gui-pango--source) (nelisp-gui-pango--rect)
                  (nelisp-gui-pango-run) (nelisp-gui-menu-paint)))
    (let ((value (cdr stub)))
      (fset (car stub) (lambda (&rest _) value))))
  (fset 'nelisp-gui-pango-row
        (lambda (_r row &rest _) (push row selfgate-ckr-painted)))
  ;; Opening the renderer sets this for the default font.  Without it every
  ;; character is measured alone, which a real frame does not do.
  (setq nelisp-gui-pango--default-monospace-p t)
  ;; The renderer also sets the cell size from the font; the stub frame's
  ;; characters are 8 by 16 pixels.
  (defvar nelisp-gui-pango-cell-width)
  (defvar nelisp-gui-pango-line-height)
  (setq nelisp-gui-pango-cell-width 8 nelisp-gui-pango-line-height 16)
  ;; The frontend holds its connection here.  Without it redisplay takes the
  ;; window for a terminal's and runs other code than the GUI does.
  (defvar nelisp-gui-frontend--xcb)
  (setq nelisp-gui-frontend--xcb (make-vector 8 0))
  (let ((buffer (get-buffer-create "selfgate-ckr"))
        (handle (emacs-redisplay-init))
        (window (emacs-window-selected-window))
        (renderer (vector 0 0 0 0 nil 80 25 (vector 0)
                          nil nil nil (make-vector 4 nil)))
        (last-command-event ?x))
    (unless (emacs-redisplay--window-xcb-p window)
      (error "The window is not taken for a GUI window"))
    (switch-to-buffer buffer)
    (dotimes (i 60)
      (insert (format ";; Function %d does a thing.\n(defun ty-fn-%d (x &optional y)\n  \"Docstring %d with `quoted' text.\"\n  (let ((s \"string\") (n %d))\n    (when (and x y) (message \"%%s %%d\" s n))))\n\n" i i i i)))
    (fundamental-mode)
    (goto-char (point-min))
    (forward-line 20)
    (end-of-line)
    (goto-char (point-min))
    (let* ((moves 0) (retained 0)
           (cursor-row (lambda () (car (nth 2 (nth 1 (aref renderer 9))))))
           (key (lambda ()
                  (setq this-command 'next-line)
                  (call-interactively #'next-line)
                  (setq last-command 'next-line)
                  (emacs-window-set-window-point window (point))
                  (nelisp-gui-pango-paint renderer handle))))
      (emacs-window-set-window-point window (point))
      (nelisp-gui-pango-paint renderer handle)
      ;; Check the path on keys that are not measured.
      (let ((paint (symbol-function 'nelisp-gui-pango--paint-retained-cursor)))
        (fset 'nelisp-gui-pango--paint-retained-cursor
              (lambda (&rest args)
                (let ((done (apply paint args)))
                  (when done (setq retained (1+ retained)))
                  done)))
        (dotimes (_ 4)
          (let ((before (funcall cursor-row)))
            (funcall key)
            (when (eql (funcall cursor-row) (1+ before)) (setq moves (1+ moves)))))
        (fset 'nelisp-gui-pango--paint-retained-cursor paint))
      (let ((line (line-number-at-pos)) (row (funcall cursor-row)))
        (pcf-ir-request 0)
        (dotimes (_ n) (funcall key))
        (pcf-ir-request 1)
        (unless (and (= moves 4) (= retained 4)
                     (= (line-number-at-pos) (+ line n))
                     (eql (funcall cursor-row) (+ row n)))
          (error "Cursor keys not painted: moves %S retained %S line %S -> %S row %S -> %S"
                 moves retained line (line-number-at-pos) row (funcall cursor-row))))))
  (princ "IR-ROW-COMPLETE\n"))
