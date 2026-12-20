;;; ir-tkr-row.el --- Typed key and forced redisplay -*- lexical-binding: t; -*-

;; One self-inserted character in a plain 480-line buffer and the GUI paint
;; that follows it, as `redisplay' with a non-nil argument does.  The native
;; drawing calls are stubs, so the row needs no display; rebuilding the edited
;; line and choosing what to paint are measured.  The row fails unless the last
;; paint drew the typed text: r144 to r159 were cheap here because they painted
;; a row that nobody had rebuilt.
;; Provisional goal: GNU Emacs 31.1 takes 0.8 ms per key on the same workload
;; with a real display, where r160 takes about 3.8 ms.  GNU's figure may leave
;; out part of the drawing.  Lower this row toward it.

(defvar selfgate-tkr-painted nil)
(defvar nelisp-gui-pango--default-monospace-p)

(defun selfgate-tkr (n)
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
        (lambda (_r row &rest _) (push row selfgate-tkr-painted)))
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
  (let ((buffer (get-buffer-create "selfgate-tkr"))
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
    (cl-flet ((key ()
                (self-insert-command 1 ?x)
                (emacs-window-set-window-point window (point))
                (nelisp-gui-pango-paint renderer handle)))
      (emacs-window-set-window-point window (point))
      (nelisp-gui-pango-paint renderer handle)
      (dotimes (_ 8) (key))
      (pcf-ir-request 0)
      (dotimes (_ n) (key))
      (pcf-ir-request 1)
      (setq selfgate-tkr-painted nil)
      (key)
      (let ((line (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position))))
        (unless (cl-some (lambda (row)
                           (equal line (string-trim-right
                                        (emacs-redisplay-glyph-row-text row))))
                         selfgate-tkr-painted)
          (error "The typed text was not painted")))))
  (princ "IR-ROW-COMPLETE\n"))
