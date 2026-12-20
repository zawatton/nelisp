;;; gui-font-lock-rows.el --- Keys in fontified GUI buffers -*- lexical-binding: t; -*-

;; Shared by rows tfe tfo (typed key), cfe cfo (cursor key) and sfe sfo (scroll
;; by three lines) in an Emacs Lisp and an Org buffer with Font Lock on.  Each
;; iteration is one command and the GUI paint that follows it.  The native
;; drawing calls are stubs, so the rows need no display.  From 2026-12-04 to
;; r160 redisplay never fontified, so every row fails unless the text it shows
;; is fontified and the painted glyphs carry faces.
;;
;; Rows lto lco lso (typed key, cursor key, scroll) use an Org buffer of 4,000
;; entries, about 600 KB, whose first 100,000 characters are fontified, as after
;; some use.  Work that grows with the buffer or with its property runs shows
;; only there.  Row lst scrolls the same amount of plain text without faces.
;; Rows gft (typed key) and gfs (scroll) use the large Org buffer folded to its
;; top headings: thousands of hiding overlays lie outside the window.
;; Row fme moves point up and down at the end of a folded Org buffer of 1,100
;; lines with a scroll margin: the rows are painted already, so no key may lay
;; the window out again.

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
  ;; Normal startup ends with this.  While it is set, all text counts as
  ;; left-to-right and the cost of finding the paragraph direction is hidden.
  (setq redisplay--inhibit-bidi nil)
  ;; What opening the renderer sets; see ir-tkr-row.el.
  (setq nelisp-gui-pango--default-monospace-p t
        nelisp-gui-pango-cell-width 8 nelisp-gui-pango-line-height 16
        nelisp-gui-frontend--xcb (make-vector 8 0)))

(defun selfgate-gfl--fill (kind &optional entries)
  "Fill the current buffer with ENTRIES of KIND and turn on Font Lock.
KIND is `el', `org', or `text' for the Org text in Fundamental mode."
  (dotimes (i (or entries 60))
    (insert
     (if (eq kind 'el)
         (format ";; Function %d does a thing.\n(defun ty-fn-%d (x &optional y)\n  \"Docstring %d with `quoted' text.\"\n  (let ((s \"string\") (n %d))\n    (when (and x y) (message \"%%s %%d\" s n))))\n\n" i i i i)
       (format "* TODO Heading %d :tag:\nSCHEDULED: <2026-01-05 Mon>\n:PROPERTIES:\n:ID: ok-%d\n:END:\nPlain body text of entry %d here.\n- item one\n- item two with *bold*\n** Child %d\nMore text.\n\n" i i i i))))
  (unless (eq kind 'text)
    (if (eq kind 'el) (emacs-lisp-mode) (org-mode))
    (let ((noninteractive nil)) (font-lock-mode 1))
    (when entries
      (let ((noninteractive nil)) (jit-lock-fontify-now 1 100001)))))

(defun selfgate-gfl--check-faces (window &optional folded)
  "Fail unless the text WINDOW shows is fontified and painted with faces.
FOLDED text stays unfontified while hidden, so only its glyphs are checked."
  (let ((start (window-start window)))
    (when (and (not folded)
               (text-property-any start (save-excursion (goto-char start)
                                                   (forward-line 15) (point))
                             'fontified nil))
      (error "Visible text is not fontified"))
    (unless (cl-some (lambda (row)
                       (cl-some (lambda (glyph)
                                  (and glyph (emacs-redisplay-glyph-face glyph)))
                                (append (emacs-redisplay-glyph-row-glyphs row) nil)))
                     selfgate-gfl-painted)
      (error "No painted glyph has a face"))))

(defun selfgate-gfl--as-gui (command)
  "Call COMMAND as in a GUI frame: batch mode moves and scrolls by other rules."
  (let ((noninteractive nil)) (funcall command)))

(defun selfgate-gfl-run (kind operation n &optional entries folded)
  "Run OPERATION, `type', `cursor', `margin' or `scroll', N times in a KIND buffer.
ENTRIES makes it a large buffer; see `selfgate-gfl--fill'.  With FOLDED, show
only the top headings of an Org buffer."
  (selfgate-gfl--load)
  ;; Once, outside the steps: each redefinition costs the next calls.
  (fset 'display-graphic-p (lambda (&rest _) t))
  (let* ((buffer (get-buffer-create "selfgate-gfl"))
         (handle (emacs-redisplay-init))
         (window (emacs-window-selected-window))
         (renderer (vector 0 0 0 0 nil 80 25 (vector 0)
                           nil nil nil (make-vector 4 nil)))
         (last-command-event ?x)
         (paint (lambda ()
                  (emacs-window-set-window-point window (point))
                  (nelisp-gui-pango-paint renderer handle)))
         (direction 1)
         (step
          (pcase operation
            ('type (lambda () (self-insert-command 1 ?x) (funcall paint)))
            ('cursor (lambda ()
                       (setq this-command 'next-line)
                       (selfgate-gfl--as-gui
                        (lambda () (call-interactively #'next-line)))
                       (setq last-command 'next-line)
                       (funcall paint)))
            ('margin (lambda ()
                       (forward-line (setq direction (- direction)))
                       (selfgate-gfl--as-gui paint)))
            ('scroll (lambda ()
                       (selfgate-gfl--as-gui (lambda () (scroll-up 3)))
                       (funcall paint))))))
    (unless (emacs-redisplay--window-xcb-p window)
      (error "The window is not taken for a GUI window"))
    ;; As in a GUI frame, so that commands find the painted rows.
    (setq nelisp-gui-frontend--redisplay handle)
    (switch-to-buffer buffer)
    (selfgate-gfl--fill kind entries)
    (goto-char (point-min))
    (when (eq operation 'type)
      (search-forward (if (eq kind 'el) "Function 2 does a thing."
                        "Plain body text of entry 2 here.")))
    (when folded
      (org-overview)
      (goto-char (point-min))
      (when (eq operation 'type)
        (org-next-visible-heading 3)
        (end-of-visual-line))
      (when (eq operation 'margin)
        (setq-default scroll-margin 3 scroll-conservatively 101)
        (goto-char (point-max))
        (forward-line -1)))
    (funcall paint)
    (dotimes (_ (if (eq operation 'cursor) 2 8)) (funcall step))
    (unless (eq kind 'text) (selfgate-gfl--check-faces window folded))
    (let ((size (buffer-size)) (line (line-number-at-pos))
          (top (line-number-at-pos (window-start window))))
      (pcf-ir-request 0)
      (dotimes (_ n) (funcall step))
      (pcf-ir-request 1)
      (unless (pcase operation
                ('type (= (buffer-size) (+ size n)))
                ('cursor (= (line-number-at-pos) (+ line n)))
                ('margin (and (= (line-number-at-pos) line)
                              (= (line-number-at-pos (window-start window)) top)))
                ;; An entry has 11 lines, and only its first is shown.
                ('scroll (= (line-number-at-pos (window-start window))
                            (+ top (* (if folded 33 3) n)))))
        (error "The %s steps did not move as expected" operation))
      (setq selfgate-gfl-painted nil)
      (nelisp-gui-pango-paint (vector 0 0 0 0 nil 80 25 (vector 0)
                                      nil nil nil (make-vector 4 nil))
                              handle)
      (unless (eq kind 'text) (selfgate-gfl--check-faces window folded))))
  (princ "IR-ROW-COMPLETE\n"))
