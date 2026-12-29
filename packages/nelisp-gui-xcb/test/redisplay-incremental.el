;;; redisplay-incremental.el --- Shared row reuse and GUI damage regressions -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'emacs-redisplay)
(require 'emacs-window-builtins)
(require 'nelisp-gui-pango)
(require 'nelisp-gui-frontend)
(require 'emacs-frame-builtins)
(require 'emacs-edit-builtins)
(require 'emacs-command-loop)
(defvar nelisp-gui-frontend--renderer)
(defvar org-fold-core-style)
(defvar gui-incremental--cursor-damaged-cells nil)
(defvar emacs-redisplay--frame-title-update-needed nil)

(ert-deftest gui-fast-call-falls-back-with-name-signature-and-arguments ()
  "An unresolved call site passes its original call to the generic entry."
  (require 'nelisp-gui-xcb-macros)
  (let ((nelisp-gui-xcb--call-sites (make-hash-table :test 'eq))
        (nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        calls)
    (cl-letf (((symbol-function 'nelisp-gui-xcb-call)
               (lambda (&rest call) (push call calls) 7)))
      (dolist (call '(("gui_test_one" [:sint32 :pointer] 3)
                      ("gui_test_void" [:void :pointer] 4)
                      ("gui_test_point" [:void :pointer :double :double] 5 1.5 2)
                      ("gui_test_types" [:uint64 :sint8 :sint16 :sint64 :uint8 :uint16 :uint32]
                       1 2 3 4 5 6)
                      ("gui_test_none" [:pointer])))
        (setq calls nil)
        (let ((value (eval (cons 'nelisp-gui-xcb-fast-call call) t)))
          (should (equal calls (list call)))
          (unless (eq (aref (cadr call) 0) :void)
            (should (equal value 7)))))
      (should (zerop (hash-table-count nelisp-gui-xcb--call-sites))))))

(ert-deftest gui-incremental/pango-cursor-number-painters-are-precompiled ()
  "Register the measured number-only painter and its hot callees."
  (let (registered)
    (cl-letf (((symbol-function 'nelisp--fx-register)
               (lambda (function) (push function registered))))
      (emacs-redisplay--precompile-hot-path-functions))
    (dolist (function
             '(nelisp-gui-pango--cursor-number-only-fast-path-p
               nelisp-gui-pango--cursor-number-compatible-damage-only-p
               nelisp-gui-pango--paint-cursor-number-only-rows
               nelisp-gui-pango--cursor-number-block-plan
               nelisp-gui-pango--paint-cursor-number-block
               nelisp-gui-pango--number-prefix-field
               nelisp-gui-pango--update-number-only-cache
               nelisp-gui-pango--cursor-cell-for-point
               nelisp-gui-pango--restore-old-cursor-cell
               nelisp-gui-pango-run
               nelisp-gui-pango--layout))
      (should (memq function registered)))
    ;; Negative control: the old core list leaves the painter unregistered.
    (let ((reverted nil)
          (emacs-redisplay--hot-path-functions
           (delq 'nelisp-gui-pango--cursor-number-compatible-damage-only-p
                 (delq 'nelisp-gui-pango--cursor-number-only-fast-path-p
                       (delq 'nelisp-gui-pango--paint-cursor-number-only-rows
                             (copy-sequence emacs-redisplay--hot-path-functions))))))
      (cl-letf (((symbol-function 'nelisp--fx-register)
                 (lambda (function) (push function reverted))))
        (emacs-redisplay--precompile-hot-path-functions))
      (should-not (memq 'nelisp-gui-pango--paint-cursor-number-only-rows
                        reverted))
      (should-not (memq 'nelisp-gui-pango--cursor-number-only-fast-path-p
                        reverted))
      (should-not (memq 'nelisp-gui-pango--cursor-number-compatible-damage-only-p
                        reverted)))))

(ert-deftest gui-incremental/plain-glyph-row-keeps-baseline-shape-and-number-state-is-lazy ()
  (let ((emacs-redisplay--line-number-row-states nil)
        (row (emacs-redisplay--make-glyph-row)))
    ;; The tag plus the original twelve slots; number-only data lives outside.
    (should (= 13 (length row)))
    (emacs-redisplay--record-line-number-row-state row 0)
    (should-not emacs-redisplay--line-number-row-states)
    (emacs-redisplay--record-line-number-row-state row 1 1 1)
    (should (hash-table-p emacs-redisplay--line-number-row-states))
    (should (= 13 (length row)))
    ;; Negative control: the numbered row still has its cache after metadata
    ;; is moved off the struct, and the ordinary row allocated no table.
    (should (= 1 (emacs-redisplay-glyph-row-number-columns row)))))

(ert-deftest gui-incremental/relative-number-damage-is-gutter-only-and-body-checked ()
  (let* ((glyphs (vector (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?4 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?x :face 'default)))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 4))
         (body-hash nil)
         old)
    (emacs-redisplay--record-line-number-row-state row 3)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq body-hash (emacs-redisplay-glyph-row-number-body-hash row)
          old (vector nil nil 0 nil 1 0 body-hash 3))
    (should (equal " 4 "
                   (emacs-redisplay-glyph-row-text
                    (nelisp-gui-pango--number-prefix-row row))))
    (should (nelisp-gui-pango--number-only-damage-p row old nil nil))
    ;; Negative control: body mutation or a changed gutter width must reject
    ;; the partial-paint path and leave the caller on a full-row repaint.
    (aset (emacs-redisplay--line-number-row-state row) 1 (1+ body-hash))
    (should-not (nelisp-gui-pango--number-only-damage-p row old nil nil))
    (aset (emacs-redisplay--line-number-row-state row) 1 body-hash)
    (aset (emacs-redisplay--line-number-row-state row) 0 4)
    (should-not (nelisp-gui-pango--number-only-damage-p row old nil nil))))

(ert-deftest gui-incremental/number-only-damage-reuses-fringe-state-only-for-unchanged-body ()
  (let* ((glyphs (vector (emacs-redisplay--make-glyph :char ?1 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?x :face 'default)))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 2))
         old)
    (setf (emacs-redisplay-glyph-row-direction row) 'left-to-right)
    (emacs-redisplay--record-line-number-row-state row 1)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq old (vector nil nil 0 nil 1 0
                      (emacs-redisplay-glyph-row-number-body-hash row)
                      1 "0" 'line-number))
    (should (nelisp-gui-pango--number-only-damage-p row old nil nil))
    ;; Negative control: a body change must take the full row path, which
    ;; recomputes continuation and truncation state.
    (aset old 6 (1+ (aref old 6)))
    (should-not (nelisp-gui-pango--number-only-damage-p row old nil nil))))

(ert-deftest gui-incremental/number-only-repaint-keeps-proven-fringes-untouched ()
  (should (nelisp-gui-pango--row-needs-fringe-repaint-p t nil nil))
  ;; Negative controls: band rows and gutter-only damage retain their pixels.
  (should-not (nelisp-gui-pango--row-needs-fringe-repaint-p t t nil))
  (should-not (nelisp-gui-pango--row-needs-fringe-repaint-p t nil t))
  (should-not (nelisp-gui-pango--row-needs-fringe-repaint-p nil nil nil)))

(ert-deftest gui-incremental/number-only-paint-trims-padding-and-skips-blank-labels ()
  (let* ((glyphs (vector
                  (emacs-redisplay--make-glyph :char ?\s :face 'line-number
                                               :realized-face 'line-number)
                  (emacs-redisplay--make-glyph :char ?\s :face 'line-number
                                               :realized-face 'line-number)
                  (emacs-redisplay--make-glyph :char ?1 :face 'line-number
                                               :realized-face 'line-number)
                  (emacs-redisplay--make-glyph :char ?2 :face 'line-number
                                               :realized-face 'line-number)
                  (emacs-redisplay--make-glyph :char ?\s :face 'line-number
                                               :realized-face 'line-number)))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 5)))
    (emacs-redisplay--record-line-number-row-state row 5)
    (let ((number (nelisp-gui-pango--number-prefix-text row))
          (calls nil))
      (should (equal ["12" 2 line-number] number))
      (cl-letf (((symbol-function 'nelisp-gui-pango-run)
                 (lambda (&rest args) (push args calls))))
        (nelisp-gui-pango--paint-number-prefix 'renderer number 4 9))
      (should (equal '((renderer "12" line-number 6 9 2))
                     (nreverse calls))))
    ;; Negative control: a blank/suppressed line has no visible run to shape
    ;; or paint.
    (dotimes (i 5)
      (aset glyphs i (emacs-redisplay--make-glyph
                      :char ?\s :face 'line-number :realized-face 'line-number)))
    ;; Direct fixture mutation invalidates the cached padded label.
    (aset (emacs-redisplay--line-number-row-state row) 6 nil)
    (let ((calls nil))
      (cl-letf (((symbol-function 'nelisp-gui-pango-run)
                 (lambda (&rest args) (push args calls))))
        (nelisp-gui-pango--paint-number-prefix
         'renderer (nelisp-gui-pango--number-prefix-text row) 4 9))
      (should-not calls))))

(ert-deftest gui-incremental/plain-row-cache-omits-unused-number-fields ()
  (let* ((row (emacs-redisplay--make-glyph-row))
         (lookups 0)
         plain numbered)
    (cl-letf (((symbol-function 'emacs-redisplay-glyph-row-number-columns)
               (lambda (_row) (setq lookups (1+ lookups)) 1)))
      (setq plain (nelisp-gui-pango--row-cache-entry
                   'key 0 nil 1 0 row nil nil))
      (should (= 0 lookups))
      (emacs-redisplay--record-line-number-row-state row 1)
      (aset (emacs-redisplay--line-number-row-state row) 1 23)
      (setq numbered
            (nelisp-gui-pango--row-cache-entry
             'key 0 nil 1 0 row (vector " 1 " 'line-number) t))
      ;; Negative control: the numbered path must consult and retain the gutter.
      (should (> lookups 0)))
    (should (= 6 (length plain)))
    (should (= 10 (length numbered)))
    (should (= 23 (aref numbered 6)))
    (should (= 1 (aref numbered 7)))
    (should (equal " 1 " (aref numbered 8)))
    (should (eq 'line-number (aref numbered 9)))))

(ert-deftest gui-incremental/cursor-number-damage-paints-cells-and-refreshes-cache-in-place ()
  (let* ((glyphs (vector (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?1 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?x :face 'default)))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 4))
         (body-hash nil)
         (old nil)
         (calls nil)
         (rects nil)
         (nelisp-gui-pango-cell-width 12))
    (emacs-redisplay--record-line-number-row-state row 3)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq body-hash (emacs-redisplay-glyph-row-number-body-hash row)
          old (vector (list 'input 0 nil nil nil) nil 0 nil 1 0
                      body-hash 3 " 1 " 'line-number))
    (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'background))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (&rest args) (push args rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls))))
      (nelisp-gui-pango--paint-number-only-damage
       [renderer context] row old [" 2 " line-number] 3 10 40 '(0 0) 4 2 16 nil 0))
    (should (equal '(([renderer context] "2" line-number 1 4 1)) calls))
    (should (equal '(([renderer context] 22 2 12 16)) rects))
    (should (equal " 2 " (aref old 8)))
    (should (= (emacs-redisplay-glyph-row-hash row)
               (cadr (aref old 0))))
    (should-not (emacs-redisplay-glyph-row-number-only-dirty-p row))
    ;; Negative control: unchanged cells issue no clears or text runs.
    (let ((calls nil) (rects nil))
      (emacs-redisplay--set-line-number-row-dirty row t)
      (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
                 (lambda (&rest _) 'background))
                ((symbol-function 'nelisp-gui-pango--source)
                 (lambda (&rest _) nil))
                ((symbol-function 'nelisp-gui-pango--rect)
                 (lambda (&rest args) (push args rects)))
                ((symbol-function 'nelisp-gui-xcb-call)
                 (lambda (&rest _) nil))
                ((symbol-function 'nelisp-gui-pango-run)
                 (lambda (&rest args) (push args calls))))
        (nelisp-gui-pango--paint-number-only-damage
         [renderer context] row old [" 2 " line-number] 3 10 40 '(0 0) 4 2 16 nil 0))
      (should-not calls)
      (should-not rects))))

(ert-deftest gui-incremental/number-only-paint-clears-only-changed-cells ()
  (let* ((glyphs (vector (emacs-redisplay--make-glyph :char ?1 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?0 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?0 :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                         (emacs-redisplay--make-glyph :char ?x :face 'default)))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 5))
         (old nil) (runs nil) (rects nil) (fills 0)
         (nelisp-gui-pango-cell-width 12))
    (emacs-redisplay--record-line-number-row-state row 4)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq old (vector (list 'input 0 nil nil nil) nil 0 nil 1 0
                      (emacs-redisplay-glyph-row-number-body-hash row)
                      4 " 98 " 'line-number))
    (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'background))
              ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (&rest args) (push args rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _args)
                 (when (equal name "cairo_fill")
                   (setq fills (1+ fills)))))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args runs)))
              )
      (nelisp-gui-pango--paint-number-only-damage
       [renderer context] row old ["100 " line-number] 4 10 50 '(0 0) 4 2 16 nil 0))
    (should (= 3 fills))
    (should (equal '(12 12 12) (mapcar (lambda (rect) (nth 3 rect)) (nreverse rects))))
    (should (equal '(([renderer context] "1" line-number 0 4 1)
                     ([renderer context] "0" line-number 1 4 1)
                     ([renderer context] "0" line-number 2 4 1))
                   (nreverse runs)))
    ;; Negative control: unchanged trailing padding is left untouched.
    (should (= ?\s (emacs-redisplay-glyph-char
                    (aref (emacs-redisplay-glyph-row-glyphs row) 3))))))

(ert-deftest gui-incremental/number-only-damage-tracks-changed-cells-and-faces ()
  (let* ((old (vector " 4 " 'line-number))
         (new (vector " 5 " 'line-number)))
    (should (equal '((1 ?5 line-number))
                   (nelisp-gui-pango--number-cell-changes old new)))
    (should-not (nelisp-gui-pango--number-cell-changes old old))
    ;; Negative control: a face change repaints the full prefix, including
    ;; blank cells that may carry a face background.
    (should (= 3 (length (nelisp-gui-pango--number-cell-changes
                          old (vector " 4 " 'line-number-current-line)))))))

(ert-deftest gui-incremental/number-only-batch-paints-only-changed-cells-with-cached-glyphs ()
  (let* ((nelisp-gui-pango-cell-width 12)
         (nelisp-gui-pango-line-height 10)
         (nelisp-gui-pango-baseline 8)
         (renderer [:renderer :context])
         (calls nil) (path-starts nil) (layouts 0) (runs 0)
         (make-row
          (lambda (text body)
            (let* ((glyphs
                    (vconcat
                     (mapcar (lambda (char)
                               (emacs-redisplay--make-glyph
                                :char char :face 'line-number))
                             (append text nil))
                     (vector (emacs-redisplay--make-glyph
                              :char body :face 'default))))
                   (row (emacs-redisplay--make-glyph-row
                         :glyphs glyphs :used (length glyphs))))
              (emacs-redisplay--record-line-number-row-state row 3)
              row)))
         (rows (list (funcall make-row " 2 " ?a)
                     (funcall make-row " 5 " ?b)
                     (funcall make-row " 6 " ?c)))
         (fields (list [" 3 " line-number]
                       [" 4 " line-number]
                       [" 4 " line-number]))
         (entries nil))
    (dolist (spec (list (list 0 (nth 0 rows) " 2 " (nth 0 fields) 10)
                        (list 1 (nth 1 rows) " 5 " (nth 1 fields) 20)
                        (list 2 (nth 2 rows) " 6 " (nth 2 fields) 30)))
      (let* ((row (nth 1 spec))
             (key (list 'input 0 nil nil nil))
             (old (vector key nil 0 nil 1 0
                          (emacs-redisplay-glyph-row-number-body-hash row)
                          3 (nth 2 spec) 'line-number)))
        (emacs-redisplay--set-line-number-row-dirty row t)
        (push (list (nth 0 spec) row old (nth 3 spec) 3
                    (nth 4 spec) 10 nil)
              entries)))
    (setq entries (nreverse entries))
    (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'default-color))
              ((symbol-function 'nelisp-gui-pango--color)
               (lambda (value fallback) (or value fallback)))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text _face _x _row)
                 (setq layouts (1+ layouts))
                 (vector text :layout 8 12 12)))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest _) (setq runs (1+ runs))))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name signature &rest args)
                 (when (> (cl-count :double signature) 2)
                   (error "unsupported FFI signature: %s %S" name signature))
                 (push (cons name args) calls)
                 (when (equal name "cairo_move_to")
                   (push (last args 2) path-starts)))))
      (should (nelisp-gui-pango--paint-number-only-damage-batch
               renderer entries 10 10))
      (should (= 3 (length (cl-remove-if-not
                            (lambda (call) (equal (car call) "pango_cairo_show_layout"))
                            calls))))
      (should (= 1 (length (cl-remove-if-not
                            (lambda (call) (equal (car call) "cairo_paint"))
                            calls))))
      (should (= 3 (length (cl-remove-if-not
                            (lambda (call) (equal (car call) "cairo_close_path"))
                            calls))))
      (should (equal '(22.0 10.0)
                     (mapcar #'float (car (nreverse path-starts)))))
      (should (= 2 layouts))
      (should (= 0 runs))
      ;; Negative control: cached labels create no clip rectangles or paints.
      (setq calls nil path-starts nil layouts 0)
      (should (nelisp-gui-pango--paint-number-only-damage-batch
               renderer entries 10 10))
      (should-not path-starts)
      (should (= 0 layouts))
      (should (= 0 (length (cl-remove-if-not
                            (lambda (call) (equal (car call) "pango_cairo_show_layout"))
                            calls)))))))

(ert-deftest gui-incremental/cursor-number-batch-uses-only-supported-double-ffi-arity ()
  (let* ((nelisp-gui-pango-cell-width 12)
         (nelisp-gui-pango-line-height 10)
         (nelisp-gui-pango-baseline 8)
         (renderer [:renderer :context])
         (row (emacs-redisplay--make-glyph-row
               :glyphs (vector
                        (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                        (emacs-redisplay--make-glyph :char ?3 :face 'line-number)
                        (emacs-redisplay--make-glyph :char ?\s :face 'line-number)
                        (emacs-redisplay--make-glyph :char ?x :face 'default))
               :used 4))
         (old (vector 'key nil 0 nil 1 0 0 3 " 2 " 'line-number))
         (entry nil)
         (seen nil))
    (emacs-redisplay--record-line-number-row-state row 3)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq entry (list 0 row old [" 3 " line-number] 3 10 10 nil))
    (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'default-color))
              ((symbol-function 'nelisp-gui-pango--color)
               (lambda (value fallback) (or value fallback)))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text _face _x _row)
                 (vector text :layout 8 12 12)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name signature &rest _args)
                 (when (> (cl-count :double signature) 2)
                   (error "unsupported FFI signature: %s %S" name signature))
                 (push name seen))))
      (should (nelisp-gui-pango--paint-number-only-damage-batch
               renderer (list entry) 10 10)))
    (should (member "cairo_move_to" seen))
    (should (member "pango_cairo_show_layout" seen))
    ;; Negative control: the cache-only repeat must issue no drawing FFI calls.
    (setq seen nil)
    (cl-letf (((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'default-color))
              ((symbol-function 'nelisp-gui-pango--color)
               (lambda (value fallback) (or value fallback)))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--layout)
               (lambda (&rest _) (error "cached label reshaped")))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name signature &rest _args)
                 (when (> (cl-count :double signature) 2)
                   (error "unsupported FFI signature: %s %S" name signature))
                 (push name seen))))
      (should (nelisp-gui-pango--paint-number-only-damage-batch
               renderer (list entry) 10 10)))
    (should-not seen)))

(ert-deftest gui-incremental/cursor-number-field-uses-cached-row-lines-and-point-context ()
  (let* ((buffer (generate-new-buffer " *gui-dln-lazy-label*"))
         (row (emacs-redisplay--make-glyph-row
               :glyphs (vector
                        (emacs-redisplay--make-glyph
                         :char ?\s :face 'line-number :realized-face 'line-number)
                        (emacs-redisplay--make-glyph
                         :char ?8 :face 'line-number :realized-face 'line-number)
                        (emacs-redisplay--make-glyph
                         :char ?\s :face 'line-number :realized-face 'line-number)
                        (emacs-redisplay--make-glyph :char ?x :face 'default))
               :used 4))
         (emacs-redisplay--face-generation 17)
         (nelisp-gui-pango--number-label-context nil)
         (realized-calls nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer (insert "one\ntwo\nthree\n"))
          (emacs-redisplay--record-line-number-row-state row 3 10 1 nil)
          (cl-letf (((symbol-function 'emacs-redisplay--cursor-number-face-data)
                     (lambda (face)
                       (push face realized-calls)
                       (vector face 0))))
            (let* ((relative
                    (nelisp-gui-pango--number-prefix-field
                     row (vector buffer 'relative 12 0 nil nil 0 0)))
                   (current
                    (nelisp-gui-pango--number-prefix-field
                     row (vector buffer 'relative 10 0 nil nil 0 0)))
                   (absolute
                    (nelisp-gui-pango--number-prefix-field
                     row (vector buffer t 12 1 nil nil 0 0))))
              (should (equal " 2 " (aref relative 0)))
              (should (equal 'line-number (aref relative 1)))
              ;; The cached label must be invalidated when the row's logical
              ;; line changes while the point context stays the same.
              (aset (emacs-redisplay--line-number-row-state row) 3 11)
              (should (equal " 1 "
                             (aref (nelisp-gui-pango--number-prefix-field
                                    row (vector buffer 'relative 12 0 nil nil 0 0))
                                   0)))
              (aset (emacs-redisplay--line-number-row-state row) 3 10)
              (setq absolute
                    (nelisp-gui-pango--number-prefix-field
                     row (vector buffer t 12 1 nil nil 0 0)))
              (should (equal " 0 " (aref current 0)))
              (should (equal 'line-number-current-line (aref current 1)))
              (should (equal "11 " (aref absolute 0)))
              (should (equal 'line-number (aref absolute 1)))
              ;; Negative control: the no-context fallback first synchronizes
              ;; deferred glyphs, then returns the same absolute label.
              (should (equal "11 "
                             (aref (nelisp-gui-pango--number-prefix-field row) 0)))
              (should (or (member 'line-number realized-calls)
                          (member 'line-number-current-line realized-calls))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/cursor-number-context-reuses-settings-only-on-cursor-fast-path ()
  (let* ((renderer (make-vector 16 nil))
         (buffer (generate-new-buffer " *gui-dln-context-cache*"))
         (window-id 91)
         (lookups nil))
    (unwind-protect
        (progn
          (aset renderer 15
                (list (cons window-id (vector buffer 'relative 10 0 nil t 5 10))))
          (cl-letf (((symbol-function 'emacs-redisplay--ml-local)
                     (lambda (symbol _buffer default)
                       (push symbol lookups)
                       (pcase symbol
                         ('display-line-numbers-offset 4)
                         ('display-line-numbers-current-absolute nil)
                         ('display-line-numbers-major-tick 6)
                         ('display-line-numbers-minor-tick 12)
                         (_ default))))
                    ((symbol-function 'emacs-redisplay--line-number-widen-p)
                     (lambda (_buffer) (push 'widen lookups) t)))
            (should (equal (vector buffer 'relative 11 0 nil t 5 10)
                           (nelisp-gui-pango--cursor-number-label-context
                            renderer window-id buffer 'relative 11 t)))
            (should-not lookups)
            ;; A full/rebuilt paint and a changed number mode must fetch the
            ;; live settings. These are the negative controls for the reuse
            ;; guard and ensure a stale cached context cannot mask a change.
            (should (equal (vector buffer 'relative 12 4 t nil 6 12)
                           (nelisp-gui-pango--cursor-number-label-context
                            renderer window-id buffer 'relative 12 nil)))
            (should (= 5 (length lookups)))
            (setq lookups nil)
            (should (equal (vector buffer t 13 4 t nil 6 12)
                           (nelisp-gui-pango--cursor-number-label-context
                            renderer window-id buffer t 13 t)))
            (should (= 5 (length lookups)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/cursor-number-only-fast-path-requires-unchanged-body ()
  (let* ((row (emacs-redisplay--make-glyph-row
               :glyphs (vector (emacs-redisplay--make-glyph
                                :char ?\s :face 'line-number)
                               (emacs-redisplay--make-glyph
                                :char ?1 :face 'line-number)
                               (emacs-redisplay--make-glyph
                                :char ?\s :face 'line-number)
                               (emacs-redisplay--make-glyph
                                :char ?x :face 'default))
               :used 4))
         (dirty (vector t))
         (old nil))
    (emacs-redisplay--record-line-number-row-state row 3)
    (emacs-redisplay--set-line-number-row-dirty row t)
    (setq old (vector (list 'input 0 nil nil nil) nil 0 nil 1 0
                      (emacs-redisplay-glyph-row-number-body-hash row)
                      3 " 1 " 'line-number))
    (should (nelisp-gui-pango--cursor-number-only-rows-p
             (vector row) (vector old) dirty 1))
    ;; Negative control: a changed body hash must take the full row path.
    (aset old 6 (1+ (aref old 6)))
    (should-not (nelisp-gui-pango--cursor-number-only-rows-p
                 (vector row) (vector old) dirty 1))))

(defun gui-incremental--relative-number-labels (matrix)
  "Return the visible relative-number labels rendered in MATRIX."
  (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
           for columns = (emacs-redisplay-glyph-row-number-columns row)
           when (> columns 0)
           collect
           (replace-regexp-in-string
            "\\` +\\| +\\'" ""
            (substring (emacs-redisplay-glyph-row-text row) 0 columns))))

(defun gui-incremental--expected-relative-number-labels (matrix buffer point)
  "Return the relative labels MATRIX should render at BUFFER's POINT."
  (let ((current (with-current-buffer buffer (line-number-at-pos point))))
    (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
             for columns = (emacs-redisplay-glyph-row-number-columns row)
             when (> columns 0)
             collect
             (number-to-string
              (abs (- (emacs-redisplay-glyph-row-line-number-value row)
                      current))))))

(ert-deftest gui-incremental/token-cache-shifts-suffix-keys-and-glyph-positions ()
  (let* ((prefix (cons (list 1 "old\n" nil nil 'style) nil))
         (suffix-glyph (emacs-redisplay--make-glyph :char ?x :buf-pos 21))
         (suffix (cons (list 20 "tail\n" nil nil 'style)
                       (list suffix-glyph '(newline 25 nil))))
         (overlay-suffix
          (cons (list 30 "decorated" nil '((overlay (30 . 39))) 'style)
                (list (emacs-redisplay--make-glyph :char ?y :buf-pos 30))))
         (shifted (emacs-redisplay--token-cache-outside-edit
                   (list prefix suffix overlay-suffix) 20 21 1)))
    (should (eq prefix (car shifted)))
    (should (= 2 (length shifted)))
    (let* ((moved (cadr shifted))
           (key (car moved))
           (cached-glyph (car (cdr moved))))
      (should (= 21 (car key)))
      (should (= 1 (emacs-redisplay--token-cache-position-delta moved)))
      (should (= 21 (emacs-redisplay-glyph-buf-pos cached-glyph)))
      (let* ((tokens (emacs-redisplay--token-cache-entry-tokens moved))
             (glyph (car tokens))
             (newline (cadr tokens)))
        (should (= 22 (emacs-redisplay-glyph-buf-pos glyph)))
        (should (equal '(newline 26 nil) newline))
        (should-not (eq cached-glyph glyph)))
      ;; Negative control: shifting a cached line must leave the original
      ;; entry and its glyph positions available to other windows.
      (should (= 20 (car (car suffix))))
      (should (= 21 (emacs-redisplay-glyph-buf-pos suffix-glyph))))))

(ert-deftest gui-incremental/relative-numbers-after-inline-insert-and-follow-up-frame ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *relative-inline-insert*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (base-point nil) (follow-point nil) (insert-point nil)
          (control-branch nil) (after-branch nil)
          (after nil) (next nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\nfour five\nsix\nseven\neight\nnine\nten")
             (setq-local display-line-numbers 'relative
                         display-line-numbers-current-absolute nil
                         line-number-mode nil)
             (goto-char (point-min))
             (forward-line 3)
             (forward-char 2)
             (setq base-point (point)
                   follow-point (save-excursion
                                  (forward-line -1)
                                  (point))))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point window base-point)
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer (goto-char follow-point))
           (emacs-window-set-window-point window follow-point)
           (let* ((branches nil)
                  (emacs-redisplay-window-branch-hook
                  (list (lambda (_window branch) (push branch branches)))))
             (emacs-redisplay-redisplay-window handle window)
             (setq control-branch (car branches)))
           (should (eq control-branch 'cursor))
           (with-current-buffer buffer (goto-char base-point))
           (emacs-window-set-window-point window base-point)
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer
             (goto-char base-point)
             (insert "x")
             (setq insert-point (point)))
           (emacs-window-set-window-point window insert-point)
           (setq after (emacs-redisplay-redisplay-window handle window))
           (should (equal (gui-incremental--expected-relative-number-labels
                           after buffer insert-point)
                          (gui-incremental--relative-number-labels after)))
           (with-current-buffer buffer (goto-char follow-point))
           (emacs-window-set-window-point window follow-point)
           (let* ((branches nil)
                  (emacs-redisplay-window-branch-hook
                  (list (lambda (_window branch) (push branch branches)))))
             (setq next (emacs-redisplay-redisplay-window handle window))
             (setq after-branch (car branches)))
           (should (eq after-branch control-branch))
           (should (equal (gui-incremental--expected-relative-number-labels
                           next buffer follow-point)
                          (gui-incremental--relative-number-labels next)))
           ;; This is the production guard that bypasses the normal row loop
           ;; when the frame only needs relative-number and cursor painting.
           (let* ((saved (emacs-redisplay-glyph-matrix-fingerprint after))
                  (current (emacs-redisplay-glyph-matrix-fingerprint next))
                  (dirty (emacs-redisplay-glyph-matrix-dirty-set next))
                  (rows (emacs-redisplay-glyph-matrix-rows next))
                  (inputs (emacs-redisplay-glyph-matrix-line-cache next))
                  (height (emacs-redisplay-glyph-matrix-height next))
                  (cursor (nelisp-gui-pango--cursor-cell-for-point
                           next follow-point buffer)))
             (should
              (nelisp-gui-pango--cursor-number-only-fast-path-p
               nil saved current dirty height t 'relative cursor rows
               (make-vector height nil) nil nil nil inputs))
             ;; Negative control: a dirty nonempty row without a gutter must
             ;; stay on the general painter.
             (let* ((unsafe-rows (copy-sequence rows))
                    (empty-index
                     (cl-position-if
                      (lambda (row)
                        (and (emacs-redisplay-glyph-row-p row)
                             (zerop (emacs-redisplay-glyph-row-used row))
                             (zerop (emacs-redisplay-glyph-row-number-columns row))))
                      unsafe-rows)))
               (when empty-index
                 (aset unsafe-rows empty-index
                       (emacs-redisplay--make-glyph-row
                        :glyphs (vector (emacs-redisplay--make-glyph :char ?x))
                        :used 1))
                 (should-not
                  (nelisp-gui-pango--cursor-number-only-fast-path-p
                   nil saved current dirty height t 'relative cursor unsafe-rows
                   (make-vector height nil) nil nil nil inputs))))
             ;; The paint path can skip empty capacity rows only if it also
             ;; consumes their damage, while retaining actual gutter damage.
             (let* ((number-index
                     (cl-position-if
                      (lambda (row)
                        (> (emacs-redisplay-glyph-row-number-columns row) 0))
                      rows))
                    (test-rows
                     (vector (aref rows number-index)
                             (emacs-redisplay--make-glyph-row)
                             (emacs-redisplay--make-glyph-row)))
                    (test-inputs (vector :source nil '(:mode)))
                    (test-dirty (vector t t t)))
               (nelisp-gui-pango--clear-cursor-number-damage
                test-rows test-inputs test-dirty 3)
               (should-not (aref test-dirty 0))
               (should-not (aref test-dirty 1))
               (should (aref test-dirty 2)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/relative-numbers-after-newline-insert ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *relative-newline-insert*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (insert-point nil) (matrix nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\nfour five\nsix\nseven\neight\nnine\nten")
             (setq-local display-line-numbers 'relative
                         display-line-numbers-current-absolute nil
                         line-number-mode nil)
             (goto-char (point-min))
             (forward-line 3)
             (forward-char 2))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point
            window (with-current-buffer buffer (point)))
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer
             (insert "\n")
             (setq insert-point (point)))
           (emacs-window-set-window-point window insert-point)
           (setq matrix (emacs-redisplay-redisplay-window handle window))
           (should (equal (gui-incremental--expected-relative-number-labels
                           matrix buffer insert-point)
                          (gui-incremental--relative-number-labels matrix))))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/relative-numbers-after-point-move ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *relative-point-move*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (matrix nil) (point nil) (branches nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight")
             (setq-local display-line-numbers 'relative
                         display-line-numbers-current-absolute nil
                         line-number-mode nil)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point window 1)
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer
             (goto-char (point-min))
             (forward-line 5)
             (setq point (point)))
           (emacs-window-set-window-point window point)
           (let ((emacs-redisplay-window-branch-hook
                  (list (lambda (_window branch) (push branch branches)))))
             (setq matrix (emacs-redisplay-redisplay-window handle window)))
           (should (equal '(cursor) branches))
           (should (equal (gui-incremental--expected-relative-number-labels
                           matrix buffer point)
                          (gui-incremental--relative-number-labels matrix))))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/relative-cursor-move-refreshes-number-glyphs ()
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (emacs-window--id-counter 0)
        (emacs-window--root nil)
        (emacs-window--selected nil))
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *gui-dln-relative-cursor*"))
           (branches nil))
      (cl-labels
          ((labels (matrix)
             (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
                      for columns = (emacs-redisplay-glyph-row-number-columns row)
                      when (> columns 0)
                      collect
                      (replace-regexp-in-string
                       "\\` +\\| +\\'" ""
                       (substring (emacs-redisplay-glyph-row-text row) 0 columns))))
           (bodies (matrix)
             (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
                      collect
                      (substring (emacs-redisplay-glyph-row-text row)
                                 (emacs-redisplay-glyph-row-number-columns row))))
           (expected (matrix point)
             (let ((current (with-current-buffer buffer
                              (line-number-at-pos point))))
               (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
                        for columns = (emacs-redisplay-glyph-row-number-columns row)
                        when (> columns 0)
                        collect
                        (let ((line (emacs-redisplay-glyph-row-line-number-value row)))
                          (number-to-string (abs (- line current))))))))
        (unwind-protect
            (progn
              (with-current-buffer buffer
                (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight")
                (setq-local display-line-numbers 'relative line-number-mode nil)
                (setq-local display-line-numbers-current-absolute nil))
              (emacs-window-set-window-buffer window buffer)
              (emacs-window-set-window-point window 1)
              (let* ((before (emacs-redisplay-redisplay-window handle window))
                     (old-labels (labels before))
                     (old-bodies (bodies before)))
                (with-current-buffer buffer (goto-char (point-max)))
                (emacs-window-set-window-point
                 window (with-current-buffer buffer (point)))
                (let ((emacs-redisplay-window-branch-hook
                       (list (lambda (_window branch) (push branch branches)))))
                  (let* ((after (emacs-redisplay-redisplay-window handle window))
                         (after-labels (labels after))
                         (after-bodies (bodies after))
                         (dirty (emacs-redisplay-glyph-matrix-dirty-set after)))
                    (should (equal '(cursor) branches))
                    (should (equal old-bodies after-bodies))
                    (should (equal (expected after (with-current-buffer buffer
                                                     (point-max)))
                                   after-labels))
                    (should-not (equal old-labels after-labels))
                    (should (cl-some
                             (lambda (row)
                               (emacs-redisplay-glyph-row-number-only-dirty-p row))
                             (append (emacs-redisplay-glyph-matrix-rows after) nil)))
                    (should (cl-some #'identity (append dirty nil)))))
                ;; Negative control: without the cursor number refresh, the
                ;; cursor-only branch retains stale relative labels.
                (setq branches nil)
                (emacs-window-set-window-point window 1)
                (emacs-redisplay-redisplay-window handle window)
                (with-current-buffer buffer (goto-char (point-max)))
                (emacs-window-set-window-point
                 window (with-current-buffer buffer (point)))
                (let ((emacs-redisplay-window-branch-hook
                       (list (lambda (_window branch) (push branch branches)))))
                  (cl-letf (((symbol-function
                              'emacs-redisplay--refresh-cursor-only-numbered-rows)
                             (lambda (&rest _) nil)))
                    (let* ((stale (emacs-redisplay-redisplay-window handle window))
                           (stale-labels (labels stale)))
                      (should (equal '(cursor) branches))
                      (should (equal old-labels stale-labels))
                      (should-not (equal (expected stale (with-current-buffer buffer
                                                          (point-max)))
                                         stale-labels)))))))
          (when (buffer-live-p buffer) (kill-buffer buffer))
          (emacs-redisplay-shutdown handle))))))

(ert-deftest gui-incremental/cursor-number-fast-path-restores-old-cursor-cell ()
  (let* ((rows (vector (emacs-redisplay--make-glyph-row
                        :glyphs (vector (emacs-redisplay--make-glyph :char ?a)
                                        (emacs-redisplay--make-glyph :char ?b)
                                        (emacs-redisplay--make-glyph :char ?c))
                        :used 3)
                       (emacs-redisplay--make-glyph-row :glyphs [] :used 0))))
    (let ((gui-incremental--cursor-damaged-cells nil))
      (cl-letf (((symbol-function 'nelisp-gui-pango--paint-cursor-cell)
                 (lambda (_renderer _row row-index column _edges _text-left
                          _text-right _body-top _row-height _offset _inset _region)
                   (setq gui-incremental--cursor-damaged-cells
                         (cons (list row-index column)
                               gui-incremental--cursor-damaged-cells)))))
        (nelisp-gui-pango--paint-cursor-number-only-rows
         [renderer context] rows [nil nil] [nil nil] 2 '(1 . 1) '(0 0)
         0 36 0 10 nil 0 36 0 '(0 . 2) nil)
        (should (equal '((0 2)) gui-incremental--cursor-damaged-cells))
        ;; An old cursor at end of line has no glyph, but its overlay still
        ;; needs clearing.
        (setq gui-incremental--cursor-damaged-cells nil)
        (nelisp-gui-pango--paint-cursor-number-only-rows
         [renderer context] rows [nil nil] [nil nil] 2 '(1 . 1) '(0 0)
         0 36 0 10 nil 0 36 0 '(0 . 3) nil)
        (should (equal '((0 3)) gui-incremental--cursor-damaged-cells))
        ;; Negative control: when the cursor has not moved, no cell is damaged.
        (setq gui-incremental--cursor-damaged-cells nil)
        (nelisp-gui-pango--paint-cursor-number-only-rows
         [renderer context] rows [nil nil] [nil nil] 2 '(0 . 2) '(0 0)
         0 36 0 10 nil 0 36 0 '(0 . 2) nil)
        (should-not gui-incremental--cursor-damaged-cells)))))

(ert-deftest gui-incremental/cursor-row-scan-restores-old-cursor-before-gutter-paint ()
  (let* ((row (emacs-redisplay--make-glyph-row :glyphs [] :used 0))
         (rows (vector row row))
         (calls nil))
    (cl-letf (((symbol-function 'nelisp-gui-pango--restore-old-cursor-cell)
               (lambda (&rest _) (push 'restore calls)))
              ((symbol-function 'nelisp-gui-pango--paint-number-only-damage)
               (lambda (&rest _) (push 'gutter calls))))
      ;; The fallback row scan handles the old cursor row as gutter-only
      ;; damage when the new cursor row has variable-height geometry.
      (nelisp-gui-pango--paint-cursor-only-row-number-damage
       'renderer row 'old 'field 1 0 100 '(0 0) 0 0 18 nil 0
       rows 2 '(1 . 1) '(0 . 2) 0 18 [0 0] nil)
      (should (equal '(restore gutter) (nreverse calls)))
      ;; The current cursor row only needs its gutter repaint.
      (setq calls nil)
      (nelisp-gui-pango--paint-cursor-only-row-number-damage
       'renderer row 'old 'field 1 0 100 '(0 0) 1 18 36 nil 0
       rows 2 '(1 . 1) '(0 . 2) 0 18 [0 0] nil)
      (should (equal '(gutter) (nreverse calls)))
      ;; A malformed cursor cell must not reach numeric comparison; restoring
      ;; the valid old cell is still safe when the new cursor is malformed.
      (setq calls nil)
      (nelisp-gui-pango--paint-cursor-only-row-number-damage
       'renderer row 'old 'field 1 0 100 '(0 0) 0 0 18 nil 0
       rows 2 '(1 . malformed) '(0 . 2) 0 18 [0 0] nil)
      (should (equal '(restore gutter) (nreverse calls))))))

(ert-deftest gui-incremental/cursor-empty-source-row-uses-column-zero ()
  (let* ((emacs-redisplay--line-number-row-states
          (make-hash-table :test #'eq :weakness 'key))
         (empty-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?\s)
                           (emacs-redisplay--make-glyph :char ?\s)
                           (emacs-redisplay--make-glyph :char ?\s))
           :used 3 :start-pos 10 :end-pos 10))
         (empty-matrix
          (emacs-redisplay--make-glyph-matrix
           :rows (vector empty-row) :width 3 :height 1 :cursor '(0 . 3)
           :line-cache [(:source)]))
         (text-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?a :buf-pos 10)
                           (emacs-redisplay--make-glyph :char ?b :buf-pos 11))
           :used 2 :start-pos 10 :end-pos 12))
         (text-matrix
          (emacs-redisplay--make-glyph-matrix
           :rows (vector text-row) :width 2 :height 1 :cursor '(0 . 2)
           :line-cache [(:source)]))
         (newline-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?\n :buf-pos 10))
           :used 1 :start-pos 10 :end-pos 11))
         (newline-matrix
          (emacs-redisplay--make-glyph-matrix
           :rows (vector newline-row) :width 1 :height 1 :cursor '(0 . 1)
           :line-cache [(:source)]))
         (numbered-empty-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?1 :synthetic t)
                           (emacs-redisplay--make-glyph :char ?2 :synthetic t)
                           (emacs-redisplay--make-glyph :char ?3 :synthetic t))
           :used 3 :start-pos 10 :end-pos 10))
         (numbered-empty-matrix
          (emacs-redisplay--make-glyph-matrix
           :rows (vector numbered-empty-row) :width 3 :height 1 :cursor '(0 . 3)
           :line-cache [(:source)])))
    (emacs-redisplay--record-line-number-row-state numbered-empty-row 3)
    (should (equal '(0 . 0)
                   (nelisp-gui-pango--cursor-cell-for-point empty-matrix 10)))
    ;; A source newline has a buffer position but occupies no visible cell.
    (should (equal '(0 . 0)
                   (nelisp-gui-pango--cursor-cell-for-point newline-matrix 11)))
    ;; Matrix columns include synthetic line-number prefixes; visual column 0
    ;; begins immediately after that prefix.
    (should (equal '(0 . 3)
                   (nelisp-gui-pango--cursor-cell-for-point numbered-empty-matrix 10)))
    ;; Non-empty source rows keep their real end-of-line cell.
    (should (equal '(0 . 2)
                   (nelisp-gui-pango--cursor-cell-for-point text-matrix 12)))))

(ert-deftest gui-incremental/relative-empty-line-cursor-uses-gutter-column ()
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (emacs-window--id-counter 0)
        (emacs-window--root nil)
        (emacs-window--selected nil)
        (nelisp-gui-pango-cell-width 10))
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *gui-empty-relative-cursor*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "abc\n\nxyz\n")
              (setq-local display-line-numbers 'relative)
              (setq-local display-line-numbers-current-absolute nil))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 5)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (cursor (emacs-redisplay--visual-cursor-for-point matrix 5))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
                   (row (aref rows (car cursor)))
                   (columns (emacs-redisplay-glyph-row-number-columns row))
                   (expected (cons (car cursor) columns))
                   (actual (nelisp-gui-pango--cursor-cell-for-point matrix 5 buffer)))
              ;; This is the production token-row path used with relative line
              ;; numbers; its cache key is not the :source sentinel.
              (should-not (eq :source (car-safe (aref inputs (car cursor)))))
              (should (= 80 (cdr cursor)))
              (should (= 4 columns))
              ;; Negative control: restoring the core cursor mapping leaves the
              ;; bar at the far edge of the text area.
              (cl-letf (((symbol-function 'nelisp-gui-pango--cursor-cell-for-point)
                         (lambda (m point &optional _buffer)
                           (emacs-redisplay--visual-cursor-for-point m point))))
                (should (= 80
                           (cdr (nelisp-gui-pango--cursor-cell-for-point
                                 matrix 5 buffer)))))
              (should (equal expected actual))
              (should (< (emacs-redisplay-glyph-row-pixel-offset
                          row columns nelisp-gui-pango-cell-width)
                         (emacs-redisplay-glyph-row-pixel-offset
                          row (cdr cursor) nelisp-gui-pango-cell-width)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/cursor-cell-restore-includes-empty-and-end-boundaries ()
  (let* ((nelisp-gui-pango-cell-width 10)
         (empty-row (emacs-redisplay--make-glyph-row :glyphs [] :used 0))
         (eol-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?a)
                           (emacs-redisplay--make-glyph :char ?b)
                           (emacs-redisplay--make-glyph :char ?c))
           :used 3))
         (calls nil)
         (rectangles nil)
         (source-colors nil))
    (cl-letf (((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _) (push name calls)))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (_renderer x y width height)
                 (push (list x y width height) rectangles)))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (_renderer color) (push color source-colors)))
              ((symbol-function 'nelisp-gui-pango-row)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--fringe-background)
               (lambda (_frame) '(242 242 242)))
              ((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'background))
              ((symbol-function 'emacs-redisplay-glyph-row-pixel-offset)
               (lambda (_row column width) (* column width))))
      (nelisp-gui-pango--restore-old-cursor-cell
       [nil context] (vector empty-row) 1 nil '(0 . 0) '(0 0)
       10 10 0 18 nil 0 nil)
      (should (member '(10 0 2 18) rectangles))
      (should (member "cairo_paint" calls))
      (setq calls nil rectangles nil source-colors nil)
      (nelisp-gui-pango--restore-old-cursor-cell
       [nil context] (vector eol-row) 1 nil '(0 . 3) '(0 0)
       0 30 0 18 nil 0 nil)
      (should (member '(30 0 2 18) rectangles))
      (should (member "cairo_paint" calls))
      ;; The EOL stripe starts in the fringe, so restore the fringe face
      ;; background rather than painting the frame background over it.
      (should (equal '((242 242 242)) source-colors))
      ;; Negative control: a stationary cursor cell must not be restored.
      (setq calls nil rectangles nil)
      (nelisp-gui-pango--restore-old-cursor-cell
       [nil context] (vector empty-row) 1 '(0 . 0) '(0 . 0) '(0 0)
       10 10 0 18 nil 0 nil)
      (should-not rectangles)
      (should-not calls))))

(ert-deftest gui-incremental/cursor-cell-restore-redraws-neighbouring-glyphs ()
  (let* ((nelisp-gui-pango-cell-width 10)
         (row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph :char ?a)
                           (emacs-redisplay--make-glyph :char ?b)
                           (emacs-redisplay--make-glyph :char ?日)
                           (emacs-redisplay--make-glyph :char ?c))
           :used 4))
         (painted-row nil))
    (cl-letf (((symbol-function 'nelisp-gui-xcb-call)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--configured-color)
               (lambda (&rest _) 'background))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango-row)
               (lambda (_renderer painted left top width)
                 (setq painted-row (list painted left top width))))
              ((symbol-function 'emacs-redisplay-glyph-row-pixel-offset)
               (lambda (_row column width) (* column width)))
              ((symbol-function 'nelisp-gui-pango--fringe-background)
               (lambda (&rest _) nil)))
      ;; The previous cursor cell is column 1.  The 日 glyph in column 2 can
      ;; spill left into its restore stripe, so repaint the full row under the
      ;; stripe clip instead of drawing only column 1's glyph.
      (nelisp-gui-pango--restore-old-cursor-cell
       [nil context] (vector row) 1 nil '(0 . 1) '(0 0)
       0 40 0 18 nil 0 nil)
      (should (equal (list row 0 0 4) painted-row)))))

(ert-deftest gui-incremental/cursor-number-only-nil-dirty-loop-is-bounded ()
  (let* ((height 9)
         (rows (make-vector height nil))
         (cache (make-vector height nil))
         (iterations 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--cursor-number-block-plan)
               (lambda (_) nil))
              ((symbol-function 'nelisp-gui-pango--paint-number-only-damage-batch)
               (lambda (&rest _) t))
              ((symbol-function 'nelisp-gui-pango--restore-old-cursor-cell)
               (lambda (&rest _) nil)))
      (should
       (equal '(0 . nil)
              (nelisp-gui-pango--paint-cursor-number-only-rows
               [renderer context] rows cache nil height nil '(0 0)
               0 100 0 18 nil 0 180 0 nil nil
               (lambda (_index)
                 (setq iterations (1+ iterations))
                 (when (> iterations height)
                   (error "nil dirty-row loop exceeded its bound"))))))
      (should (= height iterations)))))

(ert-deftest gui-incremental/cursor-number-trace-is-inclusive-and-not-text-rows ()
  (let ((nelisp-gui-pango--trace-fields (make-vector 28 0.0)))
    (aset nelisp-gui-pango--trace-fields 25 2.5)
    (cl-letf (((symbol-function 'float-time) (lambda () 10.02)))
      (nelisp-gui-pango--trace-cursor-number-ms 10.0 2.5))
    (should (< (abs (- 22.5 (aref nelisp-gui-pango--trace-fields 25))) 1e-9))
    (should (= 0.0 (aref nelisp-gui-pango--trace-fields 8)))
    ;; Negative control: no timing window means neither bucket changes.
    (nelisp-gui-pango--trace-cursor-number-ms nil 22.5)
    (should (< (abs (- 22.5 (aref nelisp-gui-pango--trace-fields 25))) 1e-9))
    (should (= 0.0 (aref nelisp-gui-pango--trace-fields 8)))))

(ert-deftest gui-incremental/cursor-number-only-path-skips-cached-numberless-rows ()
  (let* ((row (emacs-redisplay--make-glyph-row :glyphs [] :used 0))
         (old (vector 'cached-row nil 0 nil 1 0))
         (rows (vector row))
         (cache (vector old))
         (dirty [t]))
    (should (nelisp-gui-pango--cursor-number-only-rows-p
             rows cache dirty 1))
    (should (equal '(0 . nil)
                   (nelisp-gui-pango--paint-cursor-number-only-rows
                    nil rows cache dirty 1 nil '(0 0) 0 0 0 10 nil 0 nil 0)))
    ;; A row with no retained paint entry cannot be proven safe to skip.
    (should-not (nelisp-gui-pango--cursor-number-only-rows-p
                 rows [nil] dirty 1))))

(ert-deftest gui-incremental/number-only-paint-warms-digit-layouts-once-per-face ()
  (let* ((field (vector " 4 " 'line-number))
         (calls nil))
    (cl-letf (((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text face _x _row &rest _)
                 (push (cons text face) calls))))
      (nelisp-gui-pango--warm-number-cell-layouts 'renderer field))
    (should (= 12 (length calls)))
    (should (member '("7" . line-number) calls))
    (should (member '(" " . line-number) calls))
    ;; Negative control: a field with no realized face has nothing to warm.
    (let ((calls nil))
      (cl-letf (((symbol-function 'nelisp-gui-pango--layout)
                 (lambda (&rest args) (push args calls))))
        (nelisp-gui-pango--warm-number-cell-layouts 'renderer ["   " nil]))
      (should-not calls))))

(ert-deftest gui-incremental/string-columns-fast-ascii-preserves-wide-and-combining-chars ()
  (should (= 9 (emacs-frame-pixels-string-columns "abc\n12\t3" 8)))
  (should (= 5 (emacs-frame-pixels-string-columns (concat "a" (string #x301) "日本")))))

(ert-deftest gui-incremental/startup-redisplay-uses-row-damage ()
  (let ((nelisp-gui-frontend--in-loop nil)
        (nelisp-gui-pango-force-paint nil)
        (nelisp-gui-frontend--startup-paint-time 42.0)
        (paint-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-frontend--startup-redisplay)
               (lambda ()
                 (setq paint-calls (1+ paint-calls))
                 (should (= nelisp-gui-frontend--startup-paint-time 0.0)))))
      (nelisp-gui-frontend--startup-redisplay-now)
      (should-not nelisp-gui-pango-force-paint)
      (should (= paint-calls 1))))
  (let ((nelisp-gui-frontend--in-loop t)
        (nelisp-gui-frontend--painting nil)
        (nelisp-gui-frontend--state nil)
        (paint-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-frontend--paint)
               (lambda () (setq paint-calls (1+ paint-calls)))))
      (nelisp-gui-frontend--startup-redisplay-now)
      (should (= paint-calls 1)))))

(ert-deftest gui-incremental/in-loop-redisplay-suppresses-reentrant-paint ()
  (let ((nelisp-gui-frontend--painting t) (calls 0))
    (nelisp-gui-frontend--paint-reentrant-guard
     (lambda () (setq calls (1+ calls))))
    (should (= calls 0)))
  (let ((nelisp-gui-frontend--painting nil) (calls 0))
    (nelisp-gui-frontend--paint-reentrant-guard
     (lambda () (setq calls (1+ calls))))
    (should (= calls 1))))

(ert-deftest gui-incremental/posn-cell-applies-row-y-correction ()
  (let* ((cell (list 'window 10 8 100 9 18 0 4 "x" 0))
         (corrected (emacs-frame-pixels--cell-with-y-correction cell 27)))
    (should (= 127 (nth 3 corrected)))
    (should (= 100 (nth 3 cell)))
    (should (eq cell
                (emacs-frame-pixels--cell-with-y-correction cell 0)))))

(ert-deftest gui-incremental/posn-uses-current-gui-cell-query ()
  (let ((nelisp-gui-frontend--redisplay 'handle)
        (nelisp-gui-frontend--painting nil)
        (calls nil))
    (cl-letf (((symbol-function 'emacs-frame-pixels-query)
               (lambda (operation &rest args)
                 (push (cons operation args) calls)
                 (pcase operation
                   (:cell-at-point (list 'window 10 8 100 9 18 0 4 "x" 0))
                   (:row-y-correction 0))))
              ((symbol-function 'emacs-frame-pixels-cell-posn)
               (lambda (&rest _args) 'current-cell)))
      (should (eq 'current-cell
                  (emacs-frame-pixels-posn-at-point 10 'window)))
      (should (equal (caar (last calls)) :cell-at-point))
      (should (equal (caar calls) :row-y-correction)))))

(ert-deftest gui-incremental/variable-row-heights-drive-pixel-viewport ()
  (let* ((first (emacs-redisplay--make-glyph :char ?a :pixel-height 27))
         (second (emacs-redisplay--make-glyph :char ?b))
         (third (emacs-redisplay--make-glyph :char ?c :pixel-height 27))
         (entries (list (list (vector first) 1 2)
                        (list (vector second) 2 3)
                        (list (vector third) 3 4)))
         (row-a (emacs-redisplay--make-glyph-row :pixel-height 27))
         (row-b (emacs-redisplay--make-glyph-row))
         (row-c (emacs-redisplay--make-glyph-row :pixel-height 27))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows (vector row-a row-b row-c)
                  :line-cache [(:source) (:source) (:source)])))
    (should (= 27 (emacs-redisplay--entry-pixel-height (car entries) 18)))
    (should (= 2 (emacs-redisplay--entries-visible-pixel-count entries 2 18 3)))
    (should (equal [0 9 9]
                   (emacs-redisplay--matrix-pixel-row-offsets matrix 18)))
    (should-not (emacs-redisplay--matrix-pixel-row-offsets
                 (emacs-redisplay--make-glyph-matrix
                  :rows (vector row-b) :line-cache [(:source)]) 18))))

(ert-deftest gui-incremental/variable-height-source-reuses-equal-rows ()
  (let* ((emacs-redisplay--pixel-variable-row-height-p t)
         (text (propertize "heading with 日本語\n" 'face 'default))
         (key (list text 80 nil nil nil nil nil nil nil))
         (row (vector :cached-row))
         (old (list (cons key (cons 10 (list row)))))
         (result (emacs-redisplay--source-value key 10 29 old nil)))
    (should (eq row (cadr result)))))

(ert-deftest gui-incremental/prepare-redisplay-precompiles-after-loading ()
  "Startup registers redisplay hot paths after loading the complete engine."
  (let (calls)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--ensure-full-redisplay)
               (lambda () (push 'loaded calls)))
              ((symbol-function 'emacs-redisplay--precompile-hot-path-functions)
               (lambda () (push 'compiled calls))))
      (nelisp-gui-frontend--prepare-redisplay))
    (should (equal '(loaded compiled) (nreverse calls)))))

(ert-deftest gui-incremental/pango-paint-consumes-matrix-damage ()
  (let ((matrix (emacs-redisplay--make-glyph-matrix
                 :rows [] :width 10 :height 3 :dirty-set [t nil t])))
    (nelisp-gui-pango--consume-matrix-damage matrix)
    (should (equal [nil nil nil]
                   (emacs-redisplay-glyph-matrix-dirty-set matrix)))))

(ert-deftest gui-incremental/pango-keeps-an-unchanged-text-inset-write-free ()
  (let ((inset 8) (writes 0))
    (cl-letf (((symbol-function 'emacs-window-window-parameter)
               (lambda (_window parameter)
                 (and (eq parameter 'text-pixel-inset) inset)))
              ((symbol-function 'emacs-window-set-window-parameter)
               (lambda (_window _parameter value)
                 (setq writes (1+ writes) inset value))))
      (nelisp-gui-pango--set-window-text-pixel-inset 'window 8)
      (should (= writes 0))
      (nelisp-gui-pango--set-window-text-pixel-inset 'window 9)
      (should (= writes 1))
      (should (= inset 9)))))

(ert-deftest gui-incremental/pango-resizes-window-row-cache-between-paints ()
  (let* ((renderer (make-vector 11 nil))
         (old-cache (make-vector 34 nil))
         (old-row (vector :row))
         (fingerprint (vector :same)))
    (aset old-cache 0 old-row)
    (aset renderer 8 (list (cons 'window old-cache)))
    ;; Growing adds empty slots without discarding valid rows.  Shrinking then
    ;; reuses the larger cache, so a folded matrix does not force a full walk.
    (let* ((first-paint (nelisp-gui-pango--window-row-cache
                         renderer 'window 34))
           (second-paint (nelisp-gui-pango--window-row-cache
                          renderer 'window 36))
           (grown-cache (aref second-paint 0))
           (third-paint (nelisp-gui-pango--window-row-cache
                         renderer 'window 34)))
      (should-not (aref first-paint 1))
      (should (eq old-cache (aref first-paint 0)))
      (should (aref second-paint 1))
      (should (= 36 (length grown-cache)))
      (should-not (eq old-cache grown-cache))
      (should (eq old-row (aref grown-cache 0)))
      (should (null (aref grown-cache 35)))
      (should (eq grown-cache (cdr (assq 'window (aref renderer 8)))))
      (should-not (aref third-paint 1))
      (should (eq grown-cache (aref third-paint 0)))
      (should
       (nelisp-gui-pango--skip-unchanged-rows-p
        nil (aref third-paint 1) (assq 'window (aref renderer 8))
        fingerprint fingerprint [nil nil] nil 36 34)))))

(ert-deftest gui-incremental/pango-short-paint-skips-clean-matrices-with-stationary-cursor ()
  (let ((fingerprint (vector :same)))
    (should (nelisp-gui-pango--dirty-set-empty-p [nil nil]))
    (should-not (nelisp-gui-pango--dirty-set-empty-p [nil t]))
    (should (nelisp-gui-pango--skip-unchanged-rows-p
             nil nil '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 t nil '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint (vector :changed) [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint fingerprint [nil t] nil 3 3))
    (let ((dirty (make-bool-vector 3 nil)))
      (should (nelisp-gui-pango--dirty-set-empty-p dirty))
      (aset dirty 1 t)
      (should-not (nelisp-gui-pango--dirty-set-empty-p dirty))
      (should-not
       (nelisp-gui-pango--skip-unchanged-rows-p
        nil nil '(window . rows) fingerprint fingerprint dirty nil 3 3)))
    (should (nelisp-gui-pango--skip-unchanged-rows-p
             nil t '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint fingerprint [nil nil] t 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil nil fingerprint fingerprint [nil nil] nil 3 3))))

(ert-deftest gui-incremental/pango-cursor-only-paint-scans-damaged-rows ()
  (let ((old (make-vector 24 :same))
        (new (make-vector 24 :same))
        (dirty (make-bool-vector 3 nil)))
    (aset old 2 10)
    (aset old 7 10)
    (aset old 23 10)
    (aset new 2 11)
    (aset new 7 11)
    (aset new 23 11)
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new dirty t [(:row) (:row) (:row)] 3))
    (should (nelisp-gui-pango--dirty-set-empty-p dirty))
    (aset dirty 1 t)
    (should-not (nelisp-gui-pango--dirty-set-empty-p dirty))
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new dirty t [(:row) (:row) (:row)] 3))
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) (:row) (:row)] 3))
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] nil [(:row) (:row) (:row)] 3))
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) nil (:row)] 3))
    (aset new 4 :changed)
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) (:row) (:row)] 3))))

(ert-deftest gui-incremental/point-only-number-update-does-not-require-cursor-cell-change ()
  (let ((old (make-vector 24 :same))
        (new (make-vector 24 :same))
        (dirty (make-bool-vector 3 nil)))
    (aset old 2 10) (aset old 7 10) (aset old 23 10)
    (aset new 2 11) (aset new 7 11) (aset new 23 11)
    (should (nelisp-gui-pango--point-only-matrix-change-p
             nil old new dirty 3))
    ;; Negative controls: body/input changes and full paints still use the
    ;; general row path.
    (aset new 4 :changed)
    (should-not (nelisp-gui-pango--point-only-matrix-change-p
                 nil old new dirty 3))
    (aset new 4 :same)
    (should-not (nelisp-gui-pango--point-only-matrix-change-p
                 t old new dirty 3))))

(ert-deftest gui-incremental/cursor-number-only-path-allows-independent-redraws ()
  (let* ((row (emacs-redisplay--make-glyph-row
               :glyphs (vector (emacs-redisplay--make-glyph
                                :char ?1 :face 'line-number))
               :used 1))
         (rows (vector row))
         (cache [cache])
         (dirty [t]))
    (emacs-redisplay--record-line-number-row-state row 1 1 1)
    (cl-letf (((symbol-function 'nelisp-gui-pango--point-only-matrix-change-p)
               (lambda (&rest _args) t))
              ((symbol-function 'nelisp-gui-pango--cursor-number-only-rows-p)
               (lambda (&rest _args)
                 (error "cursor fast path rechecked row hashes"))))
      ;; Echo-area and scrollbar damage is handled outside the row loop.
      (should (nelisp-gui-pango--cursor-number-only-fast-path-p
               nil :saved :current dirty 1 t 'relative '(0 . 2)
               rows cache nil nil nil (vector :source)))
      ;; Overlapping popup content must still use the general painter.
      (should-not (nelisp-gui-pango--cursor-number-only-fast-path-p
                   nil :saved :current dirty 1 t 'relative '(0 . 2)
                   rows cache t nil nil (vector :source))))
    ;; Negative control: a body/input change must still reject the gutter path.
    (cl-letf (((symbol-function 'nelisp-gui-pango--point-only-matrix-change-p)
               (lambda (&rest _args) nil)))
      (should-not (nelisp-gui-pango--cursor-number-only-fast-path-p
                   nil :saved :changed dirty 1 t 'relative '(0 . 2)
                   rows cache nil nil nil (vector :source))))))

(ert-deftest gui-incremental/cursor-number-fast-path-repaints-mode-line-damage ()
  "Keep number gutters fast while routing changed status rows through row paint."
  (let* ((number-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph
                            :char ?1 :face 'line-number))
           :used 1))
         (mode-row
          (emacs-redisplay--make-glyph-row
           :glyphs (vector (emacs-redisplay--make-glyph
                            :char ?x :face 'mode-line))
           :used 1))
         (plain-row (emacs-redisplay--make-glyph-row))
         (rows (vector number-row mode-row))
         (cache [nil nil])
         (dirty [t t])
         (line-cache (vector :source '(:mode))))
    (emacs-redisplay--record-line-number-row-state number-row 1 1 1)
    (cl-letf (((symbol-function 'nelisp-gui-pango--point-only-matrix-change-p)
               (lambda (&rest _) t)))
      (should (nelisp-gui-pango--cursor-number-only-fast-path-p
               nil :saved :current dirty 2 t 'relative '(0 . 0)
               rows cache nil nil nil line-cache))
      ;; This keeps the normal row loop alive for the dirty mode line.
      (should-not (nelisp-gui-pango--numbered-damage-only-p rows dirty 2))
      ;; Negative control: an unrelated non-numbered text row must reject the
      ;; fast path so the general painter can handle its body pixels.
      (should-not (nelisp-gui-pango--cursor-number-compatible-damage-only-p
                   (vector number-row mode-row plain-row)
                   (vector :source '(:mode) :source) [t t t] 3)))))

(ert-deftest gui-incremental/cursor-number-block-batches-contiguous-rows-by-face ()
  (let* ((rows '((4 " 1" line-number 2 10 nil)
                 (5 " 2" line-number 2 10 0)
                 (6 " 3" line-number-current-line 2 10 nil)))
         (plan (nelisp-gui-pango--cursor-number-block-plan rows))
         (runs nil) (rectangles 0) (fills 0))
    (should (equal
             '(4 3 2 10
               ((line-number . " 1\n 2\n  ")
                (line-number-current-line . "  \n  \n 3")))
             plan))
    (cl-letf (((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text _face _x _row)
                 (vector text :layout 0 0 0 0 30)))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _args) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (&rest _args) (setq rectangles (1+ rectangles))))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _args)
                 (when (equal name "cairo_fill")
                   (setq fills (1+ fills)))))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (_renderer text face &rest _args)
                 (push (cons face text) runs))))
      (nelisp-gui-pango--paint-cursor-number-block
       [:renderer :context] plan '(0 0) 10 20 10))
    (should (equal (nreverse runs)
                   '((line-number . " 1\n 2\n  ")
                     (line-number-current-line . "  \n  \n 3"))))
    (should (= rectangles 1))
    (should (= fills 1))
    ;; A paragraph layout whose height misses the row pitch is unsafe.
    (cl-letf (((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text _face _x _row)
                 (vector text :layout 0 0 0 0 29)))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest _args) (ert-fail "misaligned block was painted"))))
      (should-not
       (nelisp-gui-pango--paint-cursor-number-block
        [:renderer :context] plan '(0 0) 10 20 10)))
    ;; Gapped rows cannot use one multiline layout without shifting baselines.
    (should-not
     (nelisp-gui-pango--cursor-number-block-plan
      '((4 " 1" line-number 2 10 nil)
        (6 " 3" line-number 2 10 nil))))))

(ert-deftest gui-incremental/multiline-layout-disables-single-paragraph-mode ()
  (let* ((renderer (make-vector 15 nil))
         (state (vector (make-hash-table :test #'equal) 0
                        (make-hash-table :test #'equal) 0))
         (single-paragraph nil)
         (mode-switches 0)
         (text-count 0)
         (nelisp-gui-pango-maximum-layouts 4))
    (aset renderer 2 :template)
    (aset renderer 14 state)
    (cl-letf (((symbol-function 'emacs-cc-fontset-1--frame-rules)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--font)
               (lambda (&rest _) 'font-description))
              ((symbol-function 'nelisp-gui-pango--text)
               (lambda (_layout text _renderer)
                 (when (string-match-p "\n" text)
                   (unless (eql single-paragraph 0)
                     (ert-fail "newline text reached a single-paragraph layout")))
                 (setq text-count (1+ text-count))))
              ((symbol-function 'nelisp-gui-pango--set-font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--size)
               (lambda (&rest _) '(12 . 20)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest args)
                 (pcase name
                   ("pango_layout_copy"
                    (setq single-paragraph 1)
                    'multiline-layout)
                   ("pango_layout_set_single_paragraph_mode"
                    (setq mode-switches (1+ mode-switches)
                          single-paragraph (cadr args)))
                   ("pango_layout_set_font_description" nil)
                   ("pango_layout_get_unknown_glyphs_count" 0)
                   ("pango_layout_get_baseline" 2048)
                   ("g_object_unref" nil)
                   (_ (ert-fail (format "unexpected Pango call: %s" name)))))))
      (let ((entry (nelisp-gui-pango--layout renderer "1\n2" nil 0 0 nil 2)))
        (should (eq 'multiline-layout (aref entry 1)))
        (should (= 20 (aref entry 6)))
        (should (= 1 mode-switches))
        (should (= 1 text-count))
        (should (= 0 (hash-table-count (aref state 0))))
        (should (= 1 (hash-table-count (aref state 2))))
        (should (eq entry
                    (nelisp-gui-pango--layout renderer "1\n2" nil 0 0 nil 2)))
        (should (= 1 text-count))
        (should (= 1 mode-switches))))))

(ert-deftest gui-incremental/cursor-number-only-rows-use-multiline-block-when-safe ()
  (let* ((nelisp-gui-pango-cell-width 12)
         (nelisp-gui-pango-line-height 10)
         (nelisp-gui-pango-baseline 8)
         (rows (vector
                (emacs-redisplay--make-glyph-row
                 :glyphs (vector
                          (emacs-redisplay--make-glyph
                           :char ?\s :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph
                           :char ?2 :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph
                           :char ?\s :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph :char ?a :face 'default))
                 :used 4 :start-pos 1 :end-pos 2)
                (emacs-redisplay--make-glyph-row
                 :glyphs (vector
                          (emacs-redisplay--make-glyph
                           :char ?\s :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph
                           :char ?3 :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph
                           :char ?\s :face 'line-number :realized-face 'line-number)
                          (emacs-redisplay--make-glyph :char ?b :face 'default))
                 :used 4 :start-pos 2 :end-pos 3)))
         (cache (make-vector 2 nil))
         (dirty [t t])
         (nelisp-gui-pango--trace-fields
          (vconcat (make-vector 26 0.0) [0 nil]))
         (rectangles 0) (fills 0) (runs nil) (batch-calls 0))
    (dotimes (i 2)
      (let* ((row (aref rows i))
             (old-text (if (= i 0) " 1 " " 2 "))
             (old (vector 'key nil 0 nil 1 0
                          (emacs-redisplay-glyph-row-number-body-hash row)
                          3 old-text 'line-number)))
        (emacs-redisplay--record-line-number-row-state row 3 (1+ i) (1+ i))
        (emacs-redisplay--set-line-number-row-dirty row t)
        (aset cache i old)))
    (cl-letf (((symbol-function 'nelisp-gui-pango--layout)
               (lambda (_renderer text _face _x _row)
                 (vector text :layout 0 0 0 0
                         (* 10 (1+ (cl-count ?\n text))))))
              ((symbol-function 'nelisp-gui-pango--source)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name signature &rest _args)
                 (when (> (cl-count :double signature) 2)
                   (error "unsupported FFI signature: %s %S" name signature))
                 (when (equal name "cairo_close_path")
                   (setq rectangles (1+ rectangles)))
                 (when (equal name "cairo_fill")
                   (setq fills (1+ fills)))))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (_renderer text face &rest _args)
                 (push (cons face text) runs)))
              ((symbol-function 'nelisp-gui-pango--paint-number-only-damage-batch)
               (lambda (&rest _)
                 (setq batch-calls (1+ batch-calls))
                 (error "safe contiguous rows should use the multiline painter"))))
      (should (equal '(2 . nil)
                     (nelisp-gui-pango--paint-cursor-number-only-rows
                      [:renderer :context] rows cache dirty 2 nil '(0 0)
                      0 36 0 10 nil 0 nil 0)))
      (should (= 1 rectangles))
      (should (= 1 fills))
      (should (= 0 batch-calls))
      (should (= 0 (aref nelisp-gui-pango--trace-fields 26)))
      (should (equal '((line-number . " 2 \n 3 ")) (nreverse runs)))
      ;; Negative control: nonuniform row offsets reject the block plan and
      ;; preserve the existing batched cell painter fallback.
      (setq rectangles 0 fills 0 runs nil)
      (cl-letf (((symbol-function 'nelisp-gui-pango--paint-number-only-damage-batch)
                 (lambda (&rest _)
                   (setq batch-calls (1+ batch-calls))
                   t)))
        (should (equal '(2 . nil)
                       (nelisp-gui-pango--paint-cursor-number-only-rows
                        [:renderer :context] rows cache dirty 2 nil '(0 0)
                        0 36 0 10 [0 1] 0 20 0))))
      (should (= 1 batch-calls))
      (should (= 1 (aref nelisp-gui-pango--trace-fields 26)))
      (should (equal '((block-plan-unavailable . 1))
                     (aref nelisp-gui-pango--trace-fields 27)))
      ;; An actual missing-glyph signal must be counted and use the safe cell batch.
      (aset nelisp-gui-pango--trace-fields 26 0)
      (aset nelisp-gui-pango--trace-fields 27 nil)
      (cl-letf (((symbol-function 'nelisp-gui-pango--paint-cursor-number-block)
                 (lambda (&rest _) (error "Pango: missing glyphs")))
                ((symbol-function 'nelisp-gui-pango--paint-number-only-damage-batch)
                 (lambda (&rest _) t)))
        (should (equal '(2 . nil)
                       (nelisp-gui-pango--paint-cursor-number-only-rows
                        [:renderer :context] rows cache dirty 2 nil '(0 0)
                        0 36 0 10 nil 0 nil 0))))
      (should (= 1 (aref nelisp-gui-pango--trace-fields 26)))
      (should (equal '((missing-glyphs . 1))
                     (aref nelisp-gui-pango--trace-fields 27))))))

(ert-deftest gui-incremental/pango-reuses-scene-only-with-no-pending-redraw ()
  (let ((previous (list (list (list (list 'window nil nil)) nil nil nil)
                        nil nil nil)))
    (should (nelisp-gui-pango--reuse-scene-p
             previous '(window) nil nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(window) t nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(window) nil t))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(other-window) nil nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 nil '(window) nil nil))))

(ert-deftest gui-incremental/pango-reuses-saved-clean-matrix-fingerprint ()
  (let ((nelisp-gui-pango--matrix-fingerprints nil)
        (renderer (vector :renderer))
        (matrix-fingerprint (vector :same)))
    (nelisp-gui-pango--save-matrix-fingerprints
     renderer (list (cons 'window matrix-fingerprint)))
    (let ((saved (nelisp-gui-pango--cached-matrix-fingerprint renderer 'window)))
      (nelisp-gui-pango--save-matrix-fingerprints
       renderer (list (cons 'window saved)))
      (should (eq saved
                  (nelisp-gui-pango--cached-matrix-fingerprint renderer 'window))))))

(ert-deftest gui-incremental/pango-metric-row-coalesces-equal-runs ()
  (let* ((nelisp-gui-pango-cell-width 8)
         (nelisp-gui-pango-font "Default")
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--region nil)
         (glyphs (vector
                  (emacs-redisplay--make-glyph
                   :char ?a :width 1 :pixel-advance 7 :pixel-family "Fallback")
                  (emacs-redisplay--make-glyph
                   :char ?b :width 1 :pixel-advance 6 :pixel-family "Fallback")
                  (emacs-redisplay--make-glyph
                   :char ?c :width 1 :pixel-advance 8 :pixel-family "Fallback")))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used 3 :direction 'left-to-right))
         calls)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls))))
      (nelisp-gui-pango-row nil row 0 0 3))
    (should (= 1 (length calls)))
    (should (equal "abc" (nth 1 (car calls))))
    (should (= 3 (nth 5 (car calls))))
    (should (= 21 (nth 7 (car calls))))
    (should (equal "Fallback" (nth 8 (car calls))))))

(ert-deftest gui-incremental/visible-eob-insert-rebuilds-only-final-row ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *visible-eob*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          sizes)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "hidden\nend")
             (setq-local buffer-invisibility-spec '((outline . t))
                         mode-line-format nil)
             (let ((overlay (make-overlay 1 7 buffer)))
               (overlay-put overlay 'invisible 'outline))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 8)
           (with-current-buffer buffer (goto-char 8))
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer (goto-char 8) (insert "x"))
           (emacs-window-set-window-point window 9)
           (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                      (let ((original (symbol-function 'emacs-redisplay--display-tokens)))
                        (lambda (text &rest args)
                          (push (length text) sizes)
                          (apply original text args))))
                     ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                      (lambda (&rest _) (ert-fail "full window rebuild used"))))
             (emacs-redisplay-redisplay-window handle window))
           (should sizes)
           (should (<= (apply #'max sizes) 4))
           (let* ((matrix (emacs-redisplay-glyph-matrix handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (should (equal "xend" (emacs-redisplay-glyph-row-text row)))
             (should (aref (emacs-redisplay-glyph-matrix-dirty-set matrix)
                           (car cursor)))))
       (kill-buffer buffer)))))

(ert-deftest gui-incremental/word-wrapped-visible-continuation-insert-rebuilds-only-one-row ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *word-wrapped-visible-continuation*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (insert-point 90)
          old-fingerprint sizes)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert (make-string 100 ?a))
             (setq-local word-wrap t mode-line-format nil
                         font-lock-mode t jit-lock-mode t)
             (goto-char insert-point))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           ;; Model the command-loop boundary where buffer point has moved
           ;; but the selected window still stores an older position.
           (emacs-window-set-window-point window (+ insert-point 5))
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (setq old-fingerprint
                   (copy-sequence (emacs-redisplay-glyph-matrix-fingerprint matrix)))
             (should (emacs-redisplay-glyph-row-continuation-p row)))
           ;; The command loop has advanced buffer point, but has not yet
           ;; synchronized the selected window's stored point.
           (with-current-buffer buffer (goto-char insert-point) (insert "x"))
           (cl-letf (((symbol-function 'emacs-redisplay--snapshot-fingerprint)
                      (let ((original (symbol-function 'emacs-redisplay--snapshot-fingerprint)))
                        (lambda (&rest args)
                          (let ((fingerprint (apply original args)))
                            ;; Model the extra character-tick advance observed
                            ;; when font lock decorates the inserted glyph.
                            (when (= (aref fingerprint 1)
                                     (1+ (aref old-fingerprint 1)))
                              (aset fingerprint 5 (+ (aref old-fingerprint 5) 2))
                              (aset fingerprint 39 (+ (aref old-fingerprint 39) 3)))
                            fingerprint))))
                     ((symbol-function 'emacs-redisplay--display-tokens)
                      (let ((original (symbol-function 'emacs-redisplay--display-tokens)))
                        (lambda (text &rest args)
                          (push (length text) sizes)
                          (apply original text args))))
                     ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                      (lambda (&rest _) (ert-fail "wrapped continuation insert rebuilt the window"))))
             (emacs-redisplay-redisplay-window handle window))
           (should sizes)
           (should (<= (apply #'max sizes) 32))
           (should (= (1+ insert-point) (emacs-window-window-point window)))
           (let* ((matrix (emacs-redisplay-glyph-matrix handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (should (string-match-p "x" (emacs-redisplay-glyph-row-text row)))
             (should (aref (emacs-redisplay-glyph-matrix-dirty-set matrix)
                           (car cursor)))))
       (kill-buffer buffer)))))


(ert-deftest gui-incremental/hidden-insert-shifts-rows-without-layout ()
  (let* ((buffer (generate-new-buffer " *hidden-insert*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "hidden\nend")
            (setq-local buffer-invisibility-spec '((outline . t))
                        mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
            (put-text-property 1 8 'invisible 'outline)
            ;; Model font-lock/JIT decorating the inserted character in the
            ;; command loop.  The property update can advance the character
            ;; tick by one more than the insertion itself.
            (add-hook 'after-change-functions
                      (lambda (begin end _old-length)
                        (when (= (- end begin) 1)
                          (put-text-property begin end 'invisible 'outline)))
                      nil t)
            (goto-char 4))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window 4)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (row (cl-loop for i below (length rows)
                               for candidate = (aref rows i)
                               when (string-suffix-p
                                     "end" (emacs-redisplay-glyph-row-text candidate))
                               return candidate))
                 (start (and row (emacs-redisplay-glyph-row-start-pos row)))
                 (end (and row (emacs-redisplay-glyph-row-end-pos row)))
                 (glyphs (and row (emacs-redisplay-glyph-row-glyphs row)))
                 (used (and row (emacs-redisplay-glyph-row-used row)))
                 (last-position
                  (and row (> used 0)
                       (emacs-redisplay--effective-buf-pos row
                                                          (aref glyphs (1- used))))))
            (should row)
            (should (equal "...end" (emacs-redisplay-glyph-row-text row)))
            (with-current-buffer buffer (goto-char 4) (insert "x") (put-text-property 4 5 'invisible 'outline))
            ;; Leave the selected window point stale as it can be at the
            ;; command-loop boundary; the hidden fast path must sync it.
            (set-buffer buffer)
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "hidden insert rebuilt the window"))))
              (emacs-redisplay-redisplay-window handle window))
            (should (equal "...end" (emacs-redisplay-glyph-row-text row)))
            (should (= 5 (emacs-window-window-point window)))
            (should (= start (emacs-redisplay-glyph-row-start-pos row)))
            (should (= (1+ end) (emacs-redisplay-glyph-row-end-pos row)))
            (should (= (1+ last-position)
                       (emacs-redisplay--effective-buf-pos
                        row (aref glyphs (1- used)))))))
      (kill-buffer buffer))))

(ert-deftest gui-incremental/cursor-only-line-spans-compare-rendered-values ()
  (let* ((mode-spans (list (cons "mode" 'mode-line)))
         (header-spans nil)
         (old (list mode-spans header-spans "mode" "" nil nil))
         (same (list mode-spans header-spans "mode" "" 'new-key 'new-key))
         (equal-but-distinct
          (list (list (cons "mode" 'mode-line)) header-spans "mode" "" nil nil)))
    (should (emacs-redisplay--cursor-only-line-spans-unchanged-p old same))
    (should
     (emacs-redisplay--cursor-only-line-spans-unchanged-p
      old equal-but-distinct))))

(ert-deftest gui-incremental/hidden-insert-command-loop-path-shifts-rows ()
  (let* ((buffer (generate-new-buffer " *hidden-insert-command-loop*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (emacs-command-loop--unread-events nil)
         (emacs-command-loop-input-poll-function nil)
         (unread-command-events nil)
         (pre-command-hook nil)
         (post-command-hook nil)
         (local-map (emacs-keymap-make-sparse-keymap))
         (old-fingerprint nil)
         (guard-called nil)
         (guard-result nil)
         (guard (symbol-function 'emacs-redisplay--hidden-insert-only-p)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "hidden\nend")
            (setq-local buffer-invisibility-spec '((outline . t))
                        mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
            (put-text-property 1 8 'invisible 'outline)
            (goto-char 4))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window 4)
          (setq old-fingerprint
                (copy-sequence
                 (emacs-redisplay-glyph-matrix-fingerprint
                  (emacs-redisplay-redisplay-window handle window))))
          (emacs-keymap-define-key local-map "x" 'self-insert-command)
          (with-current-buffer buffer
            (setq emacs-keymap-local-map local-map)
            (goto-char 4))
          (emacs-command-loop-reset)
          (with-current-buffer buffer
            (should (eq 'self-insert-command
                        (emacs-command-loop--lookup-command [?x])))
            (emacs-command-loop-feed-events ?x)
            (emacs-command-loop-step))
          (should (= 5 (with-current-buffer buffer (point))))
          (should (emacs-redisplay--point-hidden-p buffer 4))
          (should (emacs-redisplay--point-hidden-p buffer 5))
          (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                     (lambda (&rest args)
                       (setq guard-called t
                            guard-result (apply guard args))
                      (let ((old (nth 3 args)) (new (nth 4 args)))
                        guard-result)))
                    ((symbol-function 'emacs-redisplay--snapshot-fingerprint)
                     (let ((original (symbol-function 'emacs-redisplay--snapshot-fingerprint)))
                       (lambda (&rest args)
                         (let ((fingerprint (apply original args)))
                           ;; Reproduce the real-config guard-20 trace: the
                           ;; buffer tick advances twice while the character
                           ;; tick advances once for a command-loop insertion.
                           (when (and (= (aref fingerprint 1)
                                         (1+ (aref old-fingerprint 1)))
                                      (> (length fingerprint) 39))
                             (aset fingerprint 5 (+ (aref old-fingerprint 5) 2))
                             (aset fingerprint 39 (+ (aref old-fingerprint 39) 1)))
                           fingerprint))))
                    ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                     (lambda (&rest _) (ert-fail "command-loop hidden insert rebuilt"))))
            (emacs-redisplay-redisplay-window handle window))
          (should guard-called)
          (should guard-result)
          (should (= 5 (emacs-window-window-point window))))
      (emacs-command-loop-reset)
      (kill-buffer buffer))))

(ert-deftest gui-incremental/org-visible-heading-at-fold-boundary-reuses-rows ()
  (require 'org)
  (let* ((buffer (generate-new-buffer " *org-visible-fold-boundary*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (visible-point nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "* Visible parent heading\n")
            (insert "** Folded child heading\n")
            (dotimes (_ 8) (insert "Public hidden body text.\n"))
            (insert "* Visible next heading\n")
            (org-mode)
            (org-show-all)
            (goto-char (point-min))
            (org-cycle)
            (goto-char (point-min))
            (search-forward "* Visible parent heading")
            (setq visible-point (1- (point))))
          (emacs-window-set-window-buffer window buffer)
          (set-buffer buffer)
          (goto-char visible-point)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window visible-point)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (unchanged-index
                  (cl-loop for index below (length rows)
                           when (string-match-p
                                 "Visible next heading"
                                 (emacs-redisplay-glyph-row-text (aref rows index)))
                           return index))
                 (unchanged-row (and unchanged-index (aref rows unchanged-index)))
                 (unchanged-text (and unchanged-row
                                      (emacs-redisplay-glyph-row-text unchanged-row))))
            (should-not (emacs-redisplay--point-hidden-p buffer visible-point))
            (should (string-match-p "Visible parent heading"
                                    (emacs-redisplay-glyph-row-text (aref rows 0))))
            (should unchanged-index)
            (should (> unchanged-index 0))
            (with-current-buffer buffer
              (goto-char visible-point)
              (insert "x")
              (goto-char (1+ visible-point)))
            (emacs-window-set-window-point window (1+ visible-point))
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "Visible folded-boundary insert rebuilt rows"))))
              (should (eq matrix (emacs-redisplay-redisplay-window handle window))))
            (should (string-match-p "Visible parent headinxg"
                                    (emacs-redisplay-glyph-row-text (aref rows 0))))
            (should (eq unchanged-row (aref rows unchanged-index)))
            (should (equal unchanged-text
                           (emacs-redisplay-glyph-row-text unchanged-row)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/org-folded-boundary-insert-reuses-visible-rows ()
  (require 'org)
  (let* ((buffer (generate-new-buffer " *org-folded-boundary*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (hidden-point nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "* Visible parent heading\n")
            (insert "** Folded child heading\n")
            (dotimes (_ 8) (insert "Public hidden body text.\n"))
            (insert "* Visible next heading\n")
            (org-mode)
            (org-show-all)
            (goto-char (point-min))
            (org-cycle)
            (goto-char (point-min))
            (search-forward "** Folded child heading")
            (backward-char (length "** Folded child heading"))
            (setq hidden-point (point)))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window hidden-point)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (visible-row (aref rows 0))
                 (visible-text (emacs-redisplay-glyph-row-text visible-row)))
            (should (emacs-redisplay--point-hidden-p buffer hidden-point))
            (should (string-match-p "Visible parent heading" visible-text))
            (with-current-buffer buffer
              (goto-char hidden-point)
              (insert "x"))
            (emacs-window-set-window-point window (1+ hidden-point))
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "Org folded-boundary insert rebuilt rows"))))
              (should (eq matrix (emacs-redisplay-redisplay-window handle window))))
            (should (equal visible-text (emacs-redisplay-glyph-row-text visible-row)))
            (should (emacs-redisplay--point-hidden-p buffer (1+ hidden-point)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/pango-row-coalesces-wide-equal-face-glyphs ()
  (let* ((nelisp-gui-pango-cell-width 8)
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--region nil)
         (glyphs (vector
                  (emacs-redisplay--make-glyph :char ?日 :width 2)
                  nil
                  (emacs-redisplay--make-glyph :char ?本 :width 2)
                  nil
                  (emacs-redisplay--make-glyph :char ?a :width 1)))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used 5 :direction 'left-to-right))
         calls)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls))))
      (nelisp-gui-pango-row nil row 0 0 5))
    (should (= 1 (length calls)))
    (should (equal "日本a" (nth 1 (car calls))))
    (should (= 5 (nth 5 (car calls))))
    (should (= 40 (nth 7 (car calls))))))

(ert-deftest gui-incremental/paint-recovers-a-nil-redisplay-matrix ()
  (let* ((handle (emacs-redisplay--make-handle :id "r21-test"))
         (window (emacs-window-selected-window))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows [] :width 80 :height 1 :window window
                  :dirty-set [] :cursor '(0 . 0)))
         (redisplays 0) (allocations 0))
    (cl-letf (((symbol-function 'emacs-redisplay-redisplay-window)
               (lambda (&rest _) (setq redisplays (1+ redisplays)) nil))
              ((symbol-function 'emacs-redisplay--ensure-matrix)
               (lambda (&rest _) (setq allocations (1+ allocations)) matrix)))
      (should (eq matrix
                  (nelisp-gui-pango--redisplay-window-matrix handle window)))
      (should (= redisplays 1))
      (should (= allocations 1))
      (should (equal '(0 . 0)
                     (emacs-redisplay-glyph-matrix-cursor
                      (nelisp-gui-pango--redisplay-window-matrix handle window)))))))

(ert-deftest gui-incremental/viewport-keeps-contained-display-properties-bounded ()
  (with-temp-buffer
    (dotimes (i 20) (insert "visible line\n"))
    (let* ((maximum (point-max))
           (range (emacs-redisplay--viewport-range-around-point
                   (current-buffer) (point-min) maximum 4 3))
           (position (and range (+ (car range) 1))))
      (should range)
      (should (< position (cdr range)))
      (put-text-property position (1+ position) 'display '(height 1.0))
      (should (emacs-redisplay--viewport-range-around-point
               (current-buffer) (point-min) maximum 4 3)))))

(ert-deftest gui-incremental/truncated-viewport-bounds-visible-source-lines ()
  (with-temp-buffer
    (dotimes (i 20) (insert (format "visible line %02d\n" i)))
    (let* ((buffer (current-buffer))
           (maximum (point-max))
           (height 4)
           (emacs-redisplay-truncate-lines t)
           (emacs-redisplay-word-wrap nil)
           hidden-start hidden-end range expected)
      (setq-local buffer-invisibility-spec '((r81-hidden . t)))
      (save-excursion
        (goto-char (point-min))
        (forward-line 2)
        (setq hidden-start (point))
        (forward-line 5)
        (setq hidden-end (point)))
      (let ((overlay (make-overlay hidden-start hidden-end)))
        (overlay-put overlay 'invisible 'r81-hidden))
      (save-excursion
        (goto-char (point-min))
        (forward-line 9)
        (setq expected (point)))
      (setq range (emacs-redisplay--viewport-range-around-point
                   buffer (point-min) (point-min) 80 height nil t))
      (should range)
      ;; Four visible rows are line 1, line 2, line 8 and line 9.  The
      ;; hidden overlay must not consume the range budget.
      (should (= expected (cdr range)))
      (should (< (cdr range) maximum))
      ;; A display replacement may add visual rows, so keep the conservative
      ;; full-source path for that viewport.
      (put-text-property (point-min) (1+ (point-min)) 'display "a\nb")
      (should-not (emacs-redisplay--viewport-range-around-point
                   buffer (point-min) (point-min) 80 height nil t)))))

(ert-deftest gui-incremental/truncated-viewport-reuses-visible-end-motion ()
  (with-temp-buffer
    (dotimes (i 12) (insert (format "visible line %02d\n" i)))
    (let ((emacs-redisplay-truncate-lines t)
          (emacs-redisplay-word-wrap nil)
          (calls 0)
          (visible-end (+ (point-min) 24)))
      (cl-letf (((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (setq calls (1+ calls))
                   (should (= position (point-min)))
                   (should (= count 4))
                   visible-end))
                ((symbol-function 'emacs-redisplay--viewport-range-row-expansion-p)
                 (lambda (&rest _) nil))
                ((symbol-function 'emacs-redisplay--display-crosses-range-start-p)
                 (lambda (&rest _) nil)))
        (should (equal (cons (point-min) visible-end)
                       (emacs-redisplay--viewport-range-around-point
                        (current-buffer) (point-min) (point-min) 80 4 nil t))))
      ;; Negative control: a second visible-line walk would repeat this call.
      (should (= calls 1)))))

(ert-deftest gui-incremental/truncated-viewport-does-not-bound-first-paint ()
  (with-temp-buffer
    (dotimes (i 20) (insert (format "visible line %02d\n" i)))
    (let ((emacs-redisplay-truncate-lines t)
          (emacs-redisplay-word-wrap nil))
      (should-not
       (emacs-redisplay--viewport-range-around-point
        (current-buffer) (point-min) (point-min) 80 4))
      (should
       (emacs-redisplay--viewport-range-around-point
        (current-buffer) (point-min) (point-min) 80 4 nil t)))))

(ert-deftest gui-incremental/rendered-rows-recognize-visible-point ()
  (let ((entries '((row 10 20) (row 20 30) (row 30 40))))
    (should (emacs-redisplay--source-entries-contain-point-p entries 20 2))
    (should-not (emacs-redisplay--source-entries-contain-point-p entries 31 2))
    (should-not (emacs-redisplay--source-entries-contain-point-p entries 10 0))))

(ert-deftest gui-incremental/recenter-aligns-hidden-eob-and-partial-lines ()
  (with-temp-buffer
    (insert "heading\nbody\n\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 9 (point-max) 'invisible 'outline)
    (should (emacs-redisplay--point-hidden-p (current-buffer) (point-max)))
    (should (= 3 (emacs-redisplay--hidden-eob-tail-rows
                  (current-buffer) (point-max))))
    (should-not (emacs-redisplay--position-at-line-start-p (current-buffer) 2))
    (should (emacs-redisplay--position-at-line-start-p (current-buffer) 9))))

(ert-deftest gui-incremental/eob-viewport-skips-partial-leading-line ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive\n")
    (let ((maximum (point-max)) range)
      (cl-letf (((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (cond ((= position 1) 4)
                         ((< count 0) 10)
                         ((= count 1) 15)
                         (t maximum)))))
        (setq range (emacs-redisplay--viewport-range-around-point
                     (current-buffer) 1 maximum 4 2)))
      ;; Position 10 is inside "three"; the recentered viewport begins after
      ;; that partial source line, at the start of "four" (position 15).
      (should (equal range (cons 15 maximum))))))

(ert-deftest gui-incremental/eob-recenter-skips-wrapped-line-tail-at-source-boundary ()
  (with-temp-buffer
    (insert "0123456789abcdefghij\nnext\nlast\n")
    (let ((maximum (point-max)) range)
      (cl-letf (((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (cond ((= position 1) 6)
                         ((< count 0) 12)
                         (t maximum)))))
        (setq range (emacs-redisplay--viewport-range-around-point
                     (current-buffer) 1 maximum 2 2)))
      (should (= 22 (car range)))
      (should (= maximum (cdr range))))))

(ert-deftest gui-incremental/eob-leading-wrapped-row-advances-to-source-boundary ()
  (with-temp-buffer
    (insert "0123456789abcdefghij\nnext\nlast")
    (let* ((maximum (point-max))
           (entries '((row 12 22) (row 22 27) (row 27 31))))
      (should (= 22 (emacs-redisplay--eob-leading-wrapped-row-start
                     (current-buffer) maximum entries)))
      (should-not (emacs-redisplay--eob-leading-wrapped-row-start
                   (current-buffer) (1- maximum) entries))
      (should-not (emacs-redisplay--eob-leading-wrapped-row-start
                   (current-buffer) maximum (cdr entries))))))

(ert-deftest gui-incremental/invisibility-boundary-uses-property-seekers ()
  (with-temp-buffer
    (insert "abcdefghij")
    (let (calls)
      (cl-letf (((symbol-function 'next-single-property-change)
                 (lambda (position property object limit)
                   (push (list 'next position property object limit) calls) 8))
                ((symbol-function 'previous-single-property-change)
                 (lambda (position property object limit)
                   (push (list 'previous position property object limit) calls) 3))
                ((symbol-function 'next-overlay-change)
                 (lambda (_position) 5))
                ((symbol-function 'previous-overlay-change)
                 (lambda (_position) 6))
                ((symbol-function 'next-char-property-change)
                 (lambda (&rest _) (ert-fail "broad next-property scan used")))
                ((symbol-function 'previous-char-property-change)
                 (lambda (&rest _) (ert-fail "broad previous-property scan used"))))
        (should (= 5 (emacs-redisplay--invisibility-boundary
                      2 (current-buffer) nil 10)))
        (should (= 6 (emacs-redisplay--invisibility-boundary
                      8 (current-buffer) t 1)))
        (should (= 2 (length calls)))))))

(ert-deftest gui-incremental/cursor-only-formats-mode-line-once ()
  (let ((old '((old-mode) (old-header)))
        (new '((new-mode) (new-header)))
        (calls 0))
    (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-values-equal-p)
               (lambda (&rest _) nil))
              ((symbol-function 'emacs-redisplay--snapshot-line-spans)
               (lambda (&rest _)
                 (setq calls (1+ calls))
                 new)))
      (should (eq new
                  (emacs-redisplay--cursor-only-line-spans
                   nil nil old 80 2 3)))
      (should (= calls 1)))))

(ert-deftest gui-incremental/defers-cold-mode-line-line-count-until-after-paint ()
  "The first paint can use a cheap line estimate before exact `%l' work."
  (let ((emacs-redisplay--ml-deferred-line-queries nil))
    (with-temp-buffer
      (dotimes (_ 100) (insert "line\n"))
      (goto-char (point-max))
      (let ((emacs-redisplay--ml-defer-cold-count t)
            (emacs-redisplay--ml-count-is-gutter nil))
        (should (= 1 (emacs-redisplay--ml-line (current-buffer)))))
      (should (= 1 (length emacs-redisplay--ml-deferred-line-queries)))
      (should (emacs-redisplay--ml-complete-deferred-line-counts))
      (should (= 101 (emacs-redisplay--ml-line (current-buffer))))
      (should-not emacs-redisplay--ml-deferred-line-queries))))

(ert-deftest gui-incremental/cursor-only-skips-mode-eval-for-unchanged-line-number ()
  "A same-line cursor move reuses `%l' spans; a line change formats them."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (setq-local mode-line-format "L%l" header-line-format nil)
    (let* ((old-spans
            (emacs-redisplay--snapshot-line-spans nil (current-buffer) 80 nil 2))
           (original (symbol-function 'emacs-redisplay--snapshot-line-spans))
           (snapshots 0))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq snapshots (1+ snapshots))
                   (apply original args))))
        (should (eq old-spans
                    (emacs-redisplay--cursor-only-line-spans
                     nil (current-buffer) old-spans 80 2 4)))
        (should (= snapshots 0))
        (let ((changed
               (emacs-redisplay--cursor-only-line-spans
                nil (current-buffer) old-spans 80 2 13)))
          (should (= snapshots 0))
          (should-not (eq old-spans changed))
          (should (equal "L2" (emacs-redisplay--line-spans-mode-text changed)))
          (should (vectorp (nth 7 changed)))
          ;; A redisplay short-circuit can leave point metadata current while
          ;; the previous rendered mode line still contains the old line.
          (let ((stale
                 (emacs-redisplay--cursor-only-line-spans
                  nil (current-buffer) old-spans 80 13 13)))
            (should (= snapshots 1))
            (should (equal "L2" (emacs-redisplay--line-spans-mode-text stale)))))))))

(ert-deftest gui-incremental/cursor-only-reuses-point-independent-lines ()
  (with-temp-buffer
    (insert (make-string 1000 ?x))
    (let ((mode-line-format '((:eval (mode-line--minor-modes)) "%p"))
          (old '((saved-mode) (saved-header))))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest _)
                   (ert-fail "point-independent spans should be reused"))))
        (should (eq old
                    (emacs-redisplay--cursor-only-line-spans
                     nil (current-buffer) old 80 2 3)))))))

(ert-deftest gui-incremental/mode-line-percent-l-fast-path-allows-known-point-independent-eval ()
  "Known minor-mode :eval forms do not disable the `%l' fast path."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (setq-local mode-line-format
                '((:eval (emacs-redisplay--minor-modes)) "L%l")
                header-line-format nil)
    (let* ((buffer (current-buffer))
           (format (emacs-redisplay--mode-line-format buffer))
           (old-point 2)
           (new-point 6)
           (old-spans (emacs-redisplay--snapshot-line-spans
                       nil buffer 80 nil old-point))
           (original (symbol-function 'emacs-redisplay--snapshot-line-spans))
           (snapshots 0)
           new-spans)
      (should (equal '(?l)
                     (emacs-redisplay--mode-line-point-codes format buffer)))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq snapshots (1+ snapshots))
                   (apply original args))))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point new-point)))
      (should (= 0 snapshots))
      (should (equal "L1" (emacs-redisplay--line-spans-mode-text old-spans)))
      (should (equal "L2" (emacs-redisplay--line-spans-mode-text new-spans)))
      (should (vectorp (nth 7 new-spans))))))

(ert-deftest gui-incremental/default-mode-line-percent-l-fast-path-skips-full-eval ()
  "The standard mode line's point-independent evals keep `%l' eligible."
  (load (locate-library "bindings") nil t)
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (setq-local mode-line-format (default-value 'mode-line-format)
                header-line-format nil line-number-mode t)
    (let* ((buffer (current-buffer))
           (format (emacs-redisplay--mode-line-format buffer))
           (old-point 2) (new-point 6)
           (old-spans (emacs-redisplay--snapshot-line-spans
                       nil buffer 80 nil old-point))
           (original (symbol-function 'emacs-redisplay--snapshot-line-spans))
           (snapshots 0)
           new-spans)
      (should (listp (emacs-redisplay--mode-line-point-codes format buffer)))
      (should (= 1 (length (nth 6 old-spans))))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq snapshots (1+ snapshots))
                   (apply original args))))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point new-point)))
      (should (= 0 snapshots))
      (should-not (equal (emacs-redisplay--line-spans-mode-text old-spans) (emacs-redisplay--line-spans-mode-text new-spans)))
      (should (vectorp (nth 7 new-spans))))))

(ert-deftest gui-incremental/cursor-only-refreshes-dynamic-lines ()
  (with-temp-buffer
    (insert "a\nb\nc")
    (let ((mode-line-format '(:eval (point)))
          (old '((saved-mode) (saved-header)))
          (fresh '((fresh-mode) (fresh-header)))
          (snapshots 0))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest _)
                   (setq snapshots (1+ snapshots))
                   fresh)))
        (should (eq fresh
                    (emacs-redisplay--cursor-only-line-spans
                     nil (current-buffer) old 80 2 5)))
        (should (= snapshots 1))))))

(ert-deftest gui-incremental/mode-line-point-fields-compare-rendered-values ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((emacs-redisplay--mode-line-window nil)
          (emacs-redisplay--mode-line-end (point-max))
          (mode-line-format "%p"))
      ;; The rounded percent position is unchanged across these cursor positions.
      (should (emacs-redisplay--mode-line-point-values-equal-p
               nil (current-buffer) 2 6 80))
      ;; The line number changes, so the mode line needs a fresh span walk.
      (let ((mode-line-format "%l"))
        (should-not (emacs-redisplay--mode-line-point-values-equal-p
                     nil (current-buffer) 2 6 80)))
      ;; Arbitrary :eval forms may inspect point and must take the full path.
      (let ((mode-line-format '(:eval (point))))
        (should-not (emacs-redisplay--mode-line-point-values-equal-p
                     nil (current-buffer) 2 6 80)))
      ;; The default front-space and mode delimiters are static evals.  The
      ;; inactive column-number branch must not make the whole mode line dynamic.
      (let ((mode-line-format
             '((:eval (if (display-graphic-p) " " "-"))
               (column-number-mode (:eval (point)))
               "%p"))
            (column-number-mode nil))
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes
                        mode-line-format (current-buffer))))
        (should (emacs-redisplay--mode-line-point-values-equal-p
                 nil (current-buffer) 2 6 80))
        (let ((column-number-mode t))
          (should-not (emacs-redisplay--mode-line-point-values-equal-p
                       nil (current-buffer) 2 6 80))))
      ;; The GUI's default minor-mode field is an :eval form that does not
      ;; read point; it must not force a full line-span walk.
      (let ((mode-line-format '((:eval (mode-line--minor-modes)) "%p")))
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes
                        mode-line-format (current-buffer))))
        (should (emacs-redisplay--mode-line-point-values-equal-p
                 nil (current-buffer) 2 6 80))))))

(ert-deftest gui-incremental/mode-line-line-number-renders-pending-cursor-point ()
  "The live mode-line span uses the requested point before WINDOW catches up."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-pending-line-number*"))
          (window (emacs-window-selected-window)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\n")
             (setq-local mode-line-format "L%l" header-line-format nil
                         line-number-mode t))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 2)
           (let* ((old-spans
                   (emacs-redisplay--snapshot-line-spans
                    window buffer 80 nil 2))
                  (new-spans
                   (emacs-redisplay--cursor-only-line-spans
                    window buffer old-spans 80 2 6))
                  (snapshot
                   (symbol-function 'emacs-redisplay--snapshot-line-spans)))
             (should (equal "L1" (emacs-redisplay--line-spans-mode-text old-spans)))
             (should (equal "L2" (emacs-redisplay--line-spans-mode-text new-spans)))
             ;; Negative control: the pre-fix snapshot ignored LINE-POINT and
             ;; reused the stale line label while WINDOW still held point 2.
             (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                        (lambda (window buffer width &optional old-spans _line-point)
                          (funcall snapshot window buffer width old-spans))))
               (cl-letf (((symbol-function
                           'emacs-redisplay--cursor-only-mode-line-number-spans)
                          (lambda (&rest _) nil)))
                 (should
                  (equal "L1"
                         (nth 2 (emacs-redisplay--cursor-only-line-spans
                                 window buffer old-spans 80 2 6))))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/default-mode-line-position-else-branch-refreshes-line-number ()
  "Find and render %l in the inactive arm of mode-line-position's condition."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-position-else-branch*"))
          (window (emacs-window-selected-window)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\n")
             (setq-local
              line-number-mode t column-number-mode nil header-line-format nil
              mode-line-format '("All" mode-line-position)
              mode-line-position
              '((line-number-mode
                 (column-number-mode "column" (6 (:propertize mode-line-position-line-format)))
                 nil))
              mode-line-position-line-format '(" L%l")))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 2)
           (let* ((format (emacs-redisplay--mode-line-format buffer))
                  (old-spans
                   (emacs-redisplay--snapshot-line-spans
                    window buffer 80 nil 2))
                  (new-spans
                   (emacs-redisplay--cursor-only-line-spans
                    window buffer old-spans 80 2 6)))
             (should (memq ?l
                           (emacs-redisplay--mode-line-point-codes-cached
                            format buffer)))
             (should (string-prefix-p "All L1" (emacs-redisplay--line-spans-mode-text old-spans)))
             (should (string-prefix-p "All L2" (emacs-redisplay--line-spans-mode-text new-spans)))
             ;; Negative control: the old analysis saw only %p, which stays
             ;; "All" at both points and incorrectly kept the old spans.
             (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-codes-cached)
                        (lambda (&rest _) '(?p))))
               (should
                (eq old-spans
                    (emacs-redisplay--cursor-only-line-spans
                     window buffer old-spans 80 2 6))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/cursor-only-line-spans-check-line-number-directly ()
  "A stale mode-line point-code result cannot hide a changed %l value."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((mode-line-format "L%l")
          (header-line-format nil)
          (line-number-mode t)
          (old-spans nil)
          (new-spans nil)
          (comparator-called nil))
      (setq old-spans
            (emacs-redisplay--snapshot-line-spans nil (current-buffer) 80 nil 2))
      (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-values-equal-p)
                 (lambda (&rest _) (setq comparator-called t) t)))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil (current-buffer) old-spans 80 2 6)))
      ;; Detect a changed line before the full point-field comparison.
      (should-not comparator-called)
      (should-not (eq old-spans new-spans))
      (should (equal "L2" (emacs-redisplay--line-spans-mode-text new-spans)))
      ;; Negative control: the old comparator-only decision reuses L1.
      (let ((legacy-spans
             (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-values-equal-p)
                        (lambda (&rest _) t)))
               (if (and (emacs-redisplay--standard-buffer-p (current-buffer))
                        (emacs-redisplay--mode-line-point-values-equal-p
                         nil (current-buffer) 2 6 80))
                   old-spans
                 (emacs-redisplay--snapshot-line-spans
                  nil (current-buffer) 80 old-spans 6)))))
        (should (eq old-spans legacy-spans))
        (should (equal "L1" (nth 2 legacy-spans)))))))

(ert-deftest gui-incremental/standard-buffer-mode-line-uses-pending-point ()
  "Standard-buffer text-based position formats use redisplay's pending point."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((emacs-redisplay--mode-line-window nil)
          (emacs-redisplay--ml-point-override 8))
      (goto-char 2)
      (should
       (equal "one\ntwo"
              (emacs-redisplay--ml-text-before-point (current-buffer))))
      ;; Negative control: without the pending-point override, the old
      ;; implementation follows the buffer's stale point at position 2.
      (let ((emacs-redisplay--ml-point-override nil))
        (should
         (equal "o"
                (emacs-redisplay--ml-text-before-point (current-buffer))))))))

(ert-deftest gui-incremental/custom-buffer-mode-line-uses-pending-point ()
  "Custom-buffer %l and %c formatting must honor redisplay's pending point."
  (let* ((text "one\ntwo\nthree\n")
         (buffer (vector :custom-buffer))
         (nelisp-ec--current-buffer nil)
         (emacs-redisplay--ml-point-override nil))
    (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
               (lambda (_) nil))
              ((symbol-function 'nelisp-ec-buffer-p) (lambda (_) t))
              ((symbol-function 'nelisp-ec-point-min) (lambda () 1))
              ((symbol-function 'nelisp-ec-point-max)
               (lambda () (1+ (length text))))
              ((symbol-function 'nelisp-ec-point) (lambda () 2))
              ((symbol-function 'nelisp-ec-buffer-substring)
               (lambda (start end)
                 (substring text (1- start) (1- end))))
              ((symbol-function 'nelisp-ec-buffer-name)
               (lambda (_) "custom"))
              ((symbol-function 'nelisp-ec-buffer-point) (lambda (_) 2))
              ((symbol-function 'nelisp-ec-buffer-size)
               (lambda (_) (length text)))
              ((symbol-function 'nelisp-ec-buffer-narrow-start)
               (lambda (_) 1))
              ((symbol-function 'nelisp-ec-buffer-narrow-end)
               (lambda (_) (1+ (length text))))
              ((symbol-function 'nelisp-ec-buffer-text-tick)
               (lambda (_) 0))
              ((symbol-function 'emacs-buffer-buffer-chars-modified-tick)
               (lambda (_) 0))
              ((symbol-function 'emacs-buffer-local-variable-p)
               (lambda (&rest _) nil))
              ((symbol-function 'emacs-redisplay--mode-line-format)
               (lambda (_ &optional _window) "L%l C%c"))
              ((symbol-function 'emacs-redisplay--header-line-format)
               (lambda (_ &optional _window) nil))
              ((symbol-function 'emacs-redisplay--ml-local)
               (lambda (symbol _buffer default)
                 (pcase symbol
                   (_ default)))))
      (let ((pending (emacs-redisplay--snapshot-line-spans
                      nil buffer 80 nil 7))
            (legacy (emacs-redisplay--snapshot-line-spans
                     nil buffer 80 nil)))
        (should (equal "L2 C2" (nth 2 pending)))
        ;; Negative control: the old fallback reads current point (2), so it
        ;; paints the stale first-line label and column.
        (should (equal "L1 C1" (nth 2 legacy)))))))

(ert-deftest gui-incremental/fingerprint-mode-line-uses-pending-selected-point ()
  "The selected buffer point wins while the window record is still stale."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *fingerprint-pending-line-number*"))
          (window (emacs-window-selected-window))
          (snapshot (symbol-function 'emacs-redisplay--snapshot-line-spans))
          (line-point nil)
          (fingerprint nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\n")
             (goto-char 6)
             (setq-local mode-line-format "L%l" header-line-format nil
                         line-number-mode t))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 2)
           (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                      (lambda (window buffer width &optional old-spans point)
                        (setq line-point point)
                        (funcall snapshot window buffer width old-spans point))))
             (setq fingerprint
                   (emacs-redisplay--snapshot-fingerprint window buffer 80 18)))
           (should (= 6 line-point))
           (should (= 6 (aref fingerprint 2)))
           (should (= 2 (aref fingerprint 7)))
           (should (equal "L2" (nth 2 (aref fingerprint 23))))
           ;; Negative control: the old call shape follows stale WINDOW-POINT.
           (let ((legacy-spans (funcall snapshot window buffer 80)))
             (should (equal "L1" (nth 2 legacy-spans)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/mode-line-point-values-use-pending-window-point ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-pending-point*"))
          (window (emacs-window-selected-window))
          (emacs-redisplay--mode-line-window window))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\n")
             (setq-local mode-line-format "%l" header-line-format nil))
           (emacs-window-set-window-buffer window buffer)
           ;; During redisplay the window still owns the old point while the
           ;; mode-line comparator evaluates the requested old/new points.
           (emacs-window-set-window-point window 2)
           (should-not
            (emacs-redisplay--mode-line-point-values-equal-p
             window buffer 2 6 80)))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/dynamic-mode-line-point-analysis-is-cached ()
  (with-temp-buffer
    (let ((format '(:eval (point)))
          (calls 0)
          (original (symbol-function 'emacs-redisplay--mode-line-point-codes)))
      (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-codes)
                 (lambda (&rest args)
                   (setq calls (1+ calls))
                   (apply original args))))
        (should (eq :dynamic
                    (emacs-redisplay--mode-line-point-codes-cached
                     format (current-buffer))))
        (should (eq :dynamic
                    (emacs-redisplay--mode-line-point-codes-cached
                     format (current-buffer))))
        (should (= calls 1))
        ;; A changed format still requires fresh structural analysis.
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes-cached
                        "%p" (current-buffer))))
        (should (= calls 2))))))

(ert-deftest gui-incremental/plain-mode-line-literal-fast-path-skips-span-walker ()
  (with-temp-buffer
    (insert "literal buffer")
    (let ((window 'test-window) (noninteractive nil)) 
      (cl-letf (((symbol-function 'emacs-window-selected-window)
                 (lambda () window))
                ((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'emacs-redisplay--ml-spans)
                 (lambda (&rest _) (ert-fail "plain literal used the span walker"))))
        (should (equal "Org"
                       (emacs-redisplay-format-mode-line
                        (copy-sequence "Org") nil window (current-buffer))))))))

(ert-deftest gui-incremental/plain-line-number-format-keeps-mode-line-properties ()
  (with-temp-buffer
    (insert "first\nsecond\nthird")
    (goto-char (point-min))
    (forward-line 1)
    (let ((window 'test-window) (noninteractive nil))
      (cl-letf (((symbol-function 'emacs-window-selected-window)
                 (lambda () window))
                ((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'emacs-redisplay--ml-line)
                 (lambda (_buffer) 2)))
        (let ((text (emacs-redisplay-format-mode-line
                     "%l" nil window (current-buffer))))
          (should (equal "2" text))
          (should (= 1 (get-text-property 0 'mode-line-elt-no text))))
        (let ((plain (emacs-redisplay-format-mode-line
                      "%l" 1 window (current-buffer))))
          (should (equal "2" plain))
          (should-not (text-properties-at 0 plain)))))))

(defvar minor-mode-alist)
(defvar mode-line-collapse-minor-modes)
(defvar mode-line-minor-mode-keymap)

(ert-deftest gui-incremental/mode-line-minor-mode-eval-skips-empty-hidden-format ()
  (load (locate-library "bindings") nil t)
  (let ((minor-mode-alist '((r33-test-mode " R33")))
        (mode-line-collapse-minor-modes nil)
        (format-calls 0) result)
    ;; With no collapsed modes, the built-in's nested formatter call only
    ;; proves that its hidden-mode list is empty.
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (&rest _)
                 (setq format-calls (1+ format-calls)) "")))
      (setq result (emacs-redisplay--ml-eval-known-form
                    '(mode-line--minor-modes))))
    (should (= format-calls 0))
    (should (equal (car result) ""))
    (should (eq (car (cadr result)) :propertize))
    (should-not (nth 2 result))))

(ert-deftest gui-incremental/fontconfig-family-cache-keys-character-and-copies-values ()
  (let ((features (cons 'emacs-font-ffi features))
        (nelisp-gui-pango--fontconfig-family-cache (make-hash-table :test #'equal))
        (match-calls 0))
    (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
              ((symbol-function 'emacs-font-ffi-fontconfig-match)
               (lambda (&rest _)
                 (setq match-calls (1+ match-calls))
                 (list :family "Monospace"))))
      (let ((first (nelisp-gui-pango--fontconfig-family "mono" ?M))
            (second (nelisp-gui-pango--fontconfig-family "mono" ?M)))
        (should (equal first "Monospace"))
        (should (equal second "Monospace"))
        (should-not (eq first second))
        (should (= match-calls 1)))
      (nelisp-gui-pango--fontconfig-family "mono" ?W)
      (should (= match-calls 2)))))

(ert-deftest gui-incremental/pango-caches-window-font-height-by-face-inputs ()
  (let ((nelisp-gui-pango--window-font-height-cache
         (make-hash-table :test #'eq))
        (window (selected-window))
        (calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--gui-frame-p) (lambda (_frame) t)))
      (let ((original (lambda (&rest _)
                        (setq calls (1+ calls)) 28)))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 1 calls))
        (nelisp-gui-pango--clear-window-font-height-cache)
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 2 calls))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'default)))
        (should (= 3 calls))))))

(ert-deftest gui-incremental/font-info-vector-caches-pango-metrics-defensively ()
  (let ((nelisp-gui-pango--font-info-cache (make-hash-table :test #'equal))
        (metric-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--fontconfig-family)
               (lambda (family &optional _) family))
              ((symbol-function 'nelisp-gui-pango--layout-font-metrics)
               (lambda (&rest _)
                 (setq metric-calls (1+ metric-calls))
                 '(8 16 12 "monospace"))))
      (let* ((first (nelisp-gui-pango--font-info-vector
                     "-*-monospace" "monospace" 13.0 400 0))
             (second (nelisp-gui-pango--font-info-vector
                      "-*-monospace" "monospace" 13.0 400 0)))
        (should (= metric-calls 1))
        (should-not (eq first second))
        (aset first 0 "mutated")
        (aset (aref first 0) 0 ?X)
        (setcar (aref first 13) 'mutated)
        (should (equal (aref second 0) "-*-monospace"))
        (should (equal (car (aref second 13)) 'opentype))
        (nelisp-gui-pango--font-info-vector
         "-*-monospace" "monospace" 14.0 400 0)
        (should (= metric-calls 2))))))

(ert-deftest gui-incremental/mode-line-line-cache-tracks-nearby-positions-and-edits ()
  (with-temp-buffer
    (insert "a\nb\nc")
    (let ((emacs-redisplay--mode-line-window nil))
      (goto-char 5)
      (should (= 3 (emacs-redisplay--ml-line (current-buffer))))
      (goto-char 3)
      (should (= 2 (emacs-redisplay--ml-line (current-buffer))))
      ;; An insertion before the cached point shifts its line index locally.
      (goto-char 5)
      (insert "\n")
      (goto-char 6)
      (should (= 4 (emacs-redisplay--ml-line (current-buffer))))
      ;; Removing that newline must update the cached point and line again.
      (goto-char 5)
      (delete-char 1)
      (goto-char 5)
      (should (= 3 (emacs-redisplay--ml-line (current-buffer)))))))

(ert-deftest gui-incremental/mode-line-line-cache-is-per-window-and-tracks-edits-above-point ()
  "Window `%l' caches move incrementally and follow edits before their anchors."
  (let ((emacs-window--id-counter 0)
        (emacs-window--root nil)
        (emacs-window--selected nil))
    (with-temp-buffer
      (dotimes (_ 1000) (insert "row\n"))
      (setq-local mode-line-format "L%l" header-line-format nil)
      (let* ((buffer (current-buffer))
             (window-a (emacs-window--make-leaf nil 80 2))
             (window-b (emacs-window--make-leaf nil 80 2))
             (original-count
              (symbol-function 'emacs-redisplay--ml-count-newlines))
             (point-a (save-excursion (goto-char (point-min))
                                      (forward-line 900) (point)))
             (point-b (save-excursion (goto-char (point-min))
                                      (forward-line 100) (point))))
        (let ((emacs-redisplay--mode-line-window window-a)
              (emacs-redisplay--ml-point-override point-a))
          (should
           (equal "L901"
                  (mapconcat #'car
                             (emacs-redisplay--ml-spans "L%l" buffer nil 80 0)
                             ""))))
        (let ((emacs-redisplay--mode-line-window window-b)
              (emacs-redisplay--ml-point-override point-b))
          (should
           (equal "L101"
                  (mapconcat #'car
                             (emacs-redisplay--ml-spans "L%l" buffer nil 80 0)
                             ""))))
        ;; A large jump on window A re-anchors only A's cache.
        (setq point-a (save-excursion (goto-char (point-min))
                                      (forward-line 950) (point)))
        (let ((emacs-redisplay--mode-line-window window-a)
              (emacs-redisplay--ml-point-override point-a))
          (should (= (line-number-at-pos point-a)
                     (emacs-redisplay--ml-line buffer))))
        ;; Interleaving another window must not evict A's position/line pair.
        ;; With one buffer-local anchor, switching back to A performs another
        ;; newline scan; the per-window caches return both values directly.
        (let ((newline-scans 0))
          (cl-letf (((symbol-function 'emacs-redisplay--ml-count-newlines)
                     (lambda (&rest args)
                       (setq newline-scans (1+ newline-scans))
                       (apply original-count args))))
            (let ((emacs-redisplay--mode-line-window window-b)
                  (emacs-redisplay--ml-point-override point-b))
              (should (= 101 (emacs-redisplay--ml-line buffer))))
            (let ((emacs-redisplay--mode-line-window window-a)
                  (emacs-redisplay--ml-point-override point-a))
              (should (= 951 (emacs-redisplay--ml-line buffer))))
            (should (= 0 newline-scans))))
        ;; The edit moves both saved positions and advances their line values.
        (goto-char (point-min))
        (insert "prefix\n")
        (setq point-a (+ point-a (length "prefix\n"))
              point-b (+ point-b (length "prefix\n")))
        (dolist (entry (list (cons window-a point-a)
                             (cons window-b point-b)))
          (let ((emacs-redisplay--mode-line-window (car entry))
                (emacs-redisplay--ml-point-override (cdr entry)))
            (should
             (equal (format "L%d" (line-number-at-pos (cdr entry)))
                    (mapconcat #'car
                               (emacs-redisplay--ml-spans
                                "L%l" buffer nil 80 0)
                               "")))))))))

(ert-deftest gui-incremental/mode-line-percent-l-fast-path-patches-cached-spans ()
  "A same-width `%l' change updates cached spans without full mode-line work."
  (with-temp-buffer
    (dotimes (_ 20) (insert "row\n"))
    (setq-local mode-line-format "L%l" header-line-format nil
                line-number-mode t)
    (let* ((buffer (current-buffer))
           (old-point (save-excursion
                        (goto-char (point-min)) (forward-line 9) (point)))
           (same-line-point (1+ old-point))
           (new-point (save-excursion
                        (goto-char (point-min)) (forward-line 10) (point)))
           (old-spans (emacs-redisplay--snapshot-line-spans
                       nil buffer 80 nil old-point))
           (full-evaluations 0)
           (original-snapshot (symbol-function
                               'emacs-redisplay--snapshot-line-spans))
           (new-spans nil)
           (same-line-spans nil))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq full-evaluations (1+ full-evaluations))
                   (apply original-snapshot args))))
        (setq same-line-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point same-line-point))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point new-point)))
      (should (eq old-spans same-line-spans))
      (should (= full-evaluations 0))
      (should (equal "L10" (emacs-redisplay--line-spans-mode-text old-spans)))
      (should (equal "L11" (emacs-redisplay--line-spans-mode-text new-spans)))
      (should (= 1 (length (nth 6 new-spans))))
      (should (vectorp (nth 7 new-spans)))
      (let ((reference (emacs-redisplay--snapshot-line-spans
                        nil buffer 80 nil new-point)))
        (should (equal-including-properties (nth 0 new-spans) (nth 0 reference)))
        (should (equal-including-properties (nth 1 new-spans) (nth 1 reference)))
        (should (equal-including-properties (emacs-redisplay--line-spans-mode-text new-spans) (nth 2 reference))))
      ;; The row matrix and Pango handoff keep only the changed digit cell.
      (let* ((glyphs (emacs-redisplay--format-line-glyphs
                      mode-line-format buffer 80 'mode-line-inactive
                      (car old-spans)))
             (cached-digit-glyph (aref glyphs 2))
             (row (emacs-redisplay--make-glyph-row
                   :glyphs glyphs :used 80
                   :hash (emacs-redisplay--row-hash glyphs 80)))
             (paint-calls nil))
        (should (emacs-redisplay--refresh-mode-line-number-cells row new-spans))
        (should (= ?0 (emacs-redisplay-glyph-char cached-digit-glyph)))
        (should-not (eq cached-digit-glyph
                        (aref (emacs-redisplay-glyph-row-glyphs row) 2)))
        (should (equal "L11"
                       (substring
                        (mapconcat
                         (lambda (glyph)
                           (string (emacs-redisplay-glyph-char glyph)))
                         (append (emacs-redisplay-glyph-row-glyphs row) nil) "")
                        0 3)))
        (should (equal '(2) (emacs-redisplay-glyph-row-mode-line-damage row)))
        (cl-letf (((symbol-function 'nelisp-gui-pango-row)
                   (lambda (_renderer temporary left top width)
                     (let ((glyph (aref
                                   (emacs-redisplay-glyph-row-glyphs temporary) 0)))
                       (push (list left top width
                                   (emacs-redisplay-glyph-char glyph)
                                   (emacs-redisplay-glyph-face glyph)
                                   nelisp-gui-pango--row-cleared)
                             paint-calls)))))
          (should
           (nelisp-gui-pango--paint-mode-line-cells
            nil row (emacs-redisplay-glyph-row-mode-line-damage row)
            4 7 16 0)))
        (should (= 1 (length paint-calls)))
        (should
         (equal (list 6 7 1 ?1
                      (emacs-redisplay-glyph-face (aref glyphs 2)) nil)
                (car paint-calls)))))))

(ert-deftest gui-incremental/mode-line-number-fast-path-falls-back-for-unsafe-inputs ()
  "Width changes and point-dependent eval forms retain the full formatter."
  (with-temp-buffer
    (dotimes (_ 20) (insert "row\n"))
    (setq-local mode-line-format "L%l" header-line-format nil
                line-number-mode t)
    (let* ((buffer (current-buffer))
           (old-point (save-excursion
                        (goto-char (point-min)) (forward-line 8) (point)))
           (new-point (save-excursion
                        (goto-char (point-min)) (forward-line 9) (point)))
           (old-spans (emacs-redisplay--snapshot-line-spans
                       nil buffer 80 nil old-point))
           (full-evaluations 0)
           (original-snapshot (symbol-function
                               'emacs-redisplay--snapshot-line-spans))
           (new-spans nil))
      ;; L9 -> L10 has a different digit width and must use the full path.
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq full-evaluations (1+ full-evaluations))
                   (apply original-snapshot args))))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point new-point)))
      (should (> full-evaluations 0))
      (should (null (nth 7 new-spans)))
      (should (equal "L10" (emacs-redisplay--line-spans-mode-text new-spans)))))
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\n")
    (setq-local mode-line-format '(:eval (number-to-string (point)))
                header-line-format nil)
    (let* ((buffer (current-buffer))
           (old-point 2) (new-point 6)
           (old-spans nil)
           (full-evaluations 0)
           (original-snapshot (symbol-function
                               'emacs-redisplay--snapshot-line-spans))
           (new-spans nil))
      (goto-char old-point)
      (setq old-spans (emacs-redisplay--snapshot-line-spans
                       nil buffer 80 nil old-point))
      (goto-char new-point)
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest args)
                   (setq full-evaluations (1+ full-evaluations))
                   (apply original-snapshot args))))
        (setq new-spans
              (emacs-redisplay--cursor-only-line-spans
               nil buffer old-spans 80 old-point new-point)))
      (should (> full-evaluations 0))
      (should (null (nth 7 new-spans)))
      (should (equal (number-to-string (point)) (emacs-redisplay--line-spans-mode-text new-spans)))
      (should-not (equal (emacs-redisplay--line-spans-mode-text old-spans) (emacs-redisplay--line-spans-mode-text new-spans))))))

(ert-deftest gui-incremental/mode-line-fast-path-checks-column-and-percent-codes ()
  "A changed `%c', `%p', or `%P' value forces the full formatter."
  (with-temp-buffer
    (dotimes (_ 120) (insert "row\n"))
    (let ((buffer (current-buffer)))
      (dolist (code '(?c ?p ?P))
        (setq-local mode-line-format
                    (concat "L%l %" (char-to-string code))
                    header-line-format nil)
        (let* ((old-point
                (save-excursion
                  (goto-char (point-min)) (forward-line 19) (point)))
               (new-point
                (save-excursion
                  (goto-char (point-min))
                  (forward-line (if (eq code ?c) 20 79))
                  (when (eq code ?c) (forward-char 1))
                  (point)))
               (format (emacs-redisplay--mode-line-format buffer))
               (codes (emacs-redisplay--mode-line-point-codes-cached
                       format buffer))
               (end nil)
               (old-spans (emacs-redisplay--snapshot-line-spans
                           nil buffer 80 nil old-point))
               (full-evaluations 0)
               (original-snapshot (symbol-function
                                   'emacs-redisplay--snapshot-line-spans))
               new-spans)
          (should (memq code codes))
          (let ((original-percent (symbol-function 'emacs-redisplay--ml-percent)))
            (cl-letf (((symbol-function 'emacs-redisplay--ml-percent)
                       (if (memq code '(?p ?P))
                           (lambda (_buffer)
                             (number-to-string
                              emacs-redisplay--ml-point-override))
                         original-percent)))
              (should-not
               (emacs-redisplay--mode-line-point-values-equal-except-code-p
                format buffer old-point new-point end 80 codes ?l))
              (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                         (lambda (&rest args)
                           (setq full-evaluations (1+ full-evaluations))
                           (apply original-snapshot args))))
                (setq new-spans
                      (emacs-redisplay--cursor-only-line-spans
                       nil buffer old-spans 80 old-point new-point))))
            (should (> full-evaluations 0))
            (should (null (nth 7 new-spans)))))))))

(ert-deftest gui-incremental/vertical-motion-uses-painted-row-glyphs ()
  (with-temp-buffer
    (insert "abc\ndef")
    (goto-char 4)
    (let* ((current t)
           (window (emacs-window-selected-window))
           (handle (emacs-redisplay--make-handle :id "r22-motion" :alive-p t))
           (row0 (emacs-redisplay--make-glyph-row
                  :glyphs (vector (emacs-redisplay--make-glyph :char ?a :buf-pos 1)
                                  (emacs-redisplay--make-glyph :char ?b :buf-pos 2)
                                  (emacs-redisplay--make-glyph :char ?c :buf-pos 3))
                  :used 3 :start-pos 1 :end-pos 5))
           (row1 (emacs-redisplay--make-glyph-row
                  :glyphs (vector (emacs-redisplay--make-glyph :char ?d :buf-pos 5)
                                  (emacs-redisplay--make-glyph :char ?e :buf-pos 6)
                                  (emacs-redisplay--make-glyph :char ?f :buf-pos 7))
                  :used 3 :start-pos 5 :end-pos 8))
           (matrix (emacs-redisplay--make-glyph-matrix
                    :rows (vector row0 row1) :width 3 :height 2 :window window)))
      (let ((nelisp-gui-frontend--redisplay handle))
        ;; An earlier test may have left a killed buffer in the window.
        (emacs-window-set-window-buffer window (current-buffer))
        (cl-letf (((symbol-function 'emacs-redisplay--get-matrix)
                   (lambda (&rest _args) matrix))
                  ((symbol-function 'emacs-window--redisplay-matrix-current-p)
                   (lambda (&rest _args) current)))
          (should (= 1 (emacs-redisplay-move-point-vertically 1 1)))
          (should (= 6 (point)))
          ;; Rows of an older buffer state must not move point.
          (setq current nil)
          (goto-char 4)
          (should-not (emacs-redisplay-move-point-vertically 1 1))
          (should (= 4 (point))))))))

(ert-deftest gui-incremental/previous-line-uses-display-matrix-motion-for-standard-gui-buffer ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil) motion)
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (column count)
                   (setq motion (cons column count))
                   (goto-char 5)
                   count))
                ((symbol-function 'vertical-motion)
                 (lambda (&rest _args) (ert-fail "full-buffer vertical-motion fallback used")))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        (should (equal motion '(0 . -1)))
        (should (= (point) 5))))))

(ert-deftest gui-incremental/previous-line-keeps-visible-hidden-boundary ()
  (with-temp-buffer
    (insert "visible\nhidden\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 9 (point-max) 'invisible 'outline)
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil))
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (&rest _args) nil))
                ((symbol-function 'vertical-motion)
                 (lambda (_arg) (goto-char 8) -1))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        (should (= (point) 8))
        (should-not (emacs-redisplay--point-hidden-p (current-buffer) (point)))))))

(ert-deftest gui-incremental/previous-line-keeps-newline-at-hidden-eob ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 8 (point-max) 'invisible 'outline)
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil))
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (&rest _args) nil))
                ((symbol-function 'vertical-motion)
                 (lambda (_arg) (goto-char 4) -1))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        ;; GNU's hidden-EOB vertical motion leaves point before the newline
        ;; which terminates the final visible line.
        (should (= (point) 4))
        (should-not (emacs-redisplay--point-hidden-p (current-buffer) (point)))))))

(ert-deftest gui-incremental/frame-pixels-resize-keeps-logical-grid-and-minibuffer ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let* ((frame (emacs-frame-make-frame '((width . 80) (height . 36))))
          (layout-args nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (emacs-frame-pixels-install frame 10 18 #'ignore)
    (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
    (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
    (cl-letf (((symbol-function 'emacs-window-layout-frame)
               (lambda (&rest args) (setq layout-args args))))
      (should (equal '(80 . 36)
                     (emacs-frame-pixels-resize frame 800 675 30)))
      (should (equal '(80 30 2 1 800 10) layout-args))
      (should (= 80 (emacs-frame-frame-width frame)))
      (should (= 36 (emacs-frame-frame-height frame)))
      (should (= 800 (emacs-frame-frame-pixel-width frame)))
      (should (= 648 (emacs-frame-frame-pixel-height frame)))
      (should (equal '(100 25 2 1 1000 10)
                     (progn
                       (emacs-frame-pixels-resize frame 1000 567 25)
                       layout-args)))
      (should (equal '(120 34 2 1 1200 10)
                     (progn
                       (emacs-frame-pixels-resize frame 1200 747 34)
                       layout-args)))))))

(ert-deftest gui-incremental/public-frame-size-queries-follow-native-twin ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--native-twins (copy-tree emacs-frame--native-twins))
        (emacs-frame--backend-dispatch nil)
        (emacs-frame-builtins--native-frame-parameters nil)
        (emacs-frame-builtins--native-frame-parameter nil))
    (let* ((shared (emacs-frame-make-frame '((width . 80) (height . 36))))
           (native (list 'r21-native-frame)))
      (emacs-frame-register-native-twin shared native)
      (emacs-frame-pixels-install shared 10 18 #'ignore)
      (setf (emacs-frame-backend shared) 'xcb)
      (emacs-frame-set-frame-parameter shared 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter shared 'tool-bar-lines 1)
      (emacs-frame-set-frame-size shared 100 30)
      (emacs-frame-set-frame-position shared 40 30)
      (setf (emacs-frame-pixel-width shared) 1000
            (emacs-frame-pixel-height shared) 540)
      (should (= 100 (emacs-frame-builtins--public-frame-width native)))
      (should (= 30 (emacs-frame-builtins--public-frame-height native)))
      (should (= 1000 (emacs-frame-builtins--public-frame-pixel-width native)))
      (should (= 540 (emacs-frame-builtins--public-frame-pixel-height native)))
      (should (= 100 (emacs-frame-builtins--public-frame-parameter native 'width)))
      (should (= 40 (emacs-frame-builtins--public-frame-parameter native 'left)))
      (should (= 30 (emacs-frame-builtins--public-frame-parameter native 'top)))
      (should (= 1 (emacs-frame-builtins--public-frame-parameter native 'menu-bar-lines)))
      (should (= 1 (emacs-frame-builtins--public-frame-parameter native 'tool-bar-lines)))
      (should-not (emacs-frame-builtins--public-frame-parameter native 'pixel-width))
      (should-not (emacs-frame-builtins--public-frame-parameter native 'pixel-height))
      (let ((parameters (emacs-frame-builtins--public-frame-parameters native)))
        (dolist (entry '((width . 100) (height . 30) (left . 40) (top . 30)
                         (menu-bar-lines . 1) (tool-bar-lines . 1)))
          (should (equal (cdr entry) (cdr (assq (car entry) parameters)))))
        (should-not (cdr (assq 'pixel-width parameters)))
        (should-not (cdr (assq 'pixel-height parameters)))))))

(ert-deftest gui-incremental/frame-size-setters-resize-shared-record ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))) calls
         (noninteractive nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--resize-frame)
               (lambda (target)
                 (push (list (emacs-frame-frame-width target)
                             (emacs-frame-frame-height target)) calls))))
      (nelisp-gui-frontend--set-frame-size frame 100 30)
      (should (equal '(100 . 30)
                     (cons (emacs-frame-frame-width frame)
                           (emacs-frame-frame-height frame))))
      (should (equal '((100 30)) calls))))))

(ert-deftest gui-incremental/initial-tool-bar-mode-matches-gui-default ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil)
        (tool-bar-mode t)
        (initial-frame-alist nil)
        (default-frame-alist nil)
        (nelisp-gui-frontend--suppress-initial-tool-bar-mode nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb)
      (cl-letf (((symbol-function 'emacs-frame-selected-frame)
                 (lambda () frame))
                ((symbol-function 'nelisp-gui-frontend--sync-menu-bar-layout)
                 (lambda (&optional _) nil))
                ((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41)))
        (nelisp-gui-frontend--modify-frame-parameters
         frame '((tool-bar-lines . 1)))
        (should (= 1 (emacs-frame-tool-bar-lines frame)))
        (should-not nelisp-gui-frontend--suppress-initial-tool-bar-mode)
        (nelisp-gui-frontend--modify-frame-parameters
         frame '((tool-bar-lines . 0)))
        (should (= 0 (emacs-frame-tool-bar-lines frame)))))))

(ert-deftest gui-incremental/bulk-frame-parameters-resize-and-move-shared-frame ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil)
        (noninteractive nil)
        calls)
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb)
      (cl-letf (((symbol-function 'nelisp-gui-frontend--resize-frame)
                 (lambda (target)
                   (push (list (emacs-frame-frame-width target)
                               (emacs-frame-frame-height target)
                               (emacs-frame-left target) (emacs-frame-top target))
                         calls))))
        (advice-add 'emacs-frame-modify-frame-parameters :after
                    #'nelisp-gui-frontend--frame-parameters-changed)
        (unwind-protect
            (nelisp-gui-frontend--modify-frame-parameters
             frame '((width . 120) (height . 40) (left . 50) (top . 30)))
          (advice-remove 'emacs-frame-modify-frame-parameters
                         #'nelisp-gui-frontend--frame-parameters-changed))
        (should (equal '(120 40 50 30) (car calls)))
        (should (= 120 (emacs-frame-frame-width frame)))
        (should (= 40 (emacs-frame-frame-height frame)))
        (should (= 50 (emacs-frame-left frame)))
        (should (= 30 (emacs-frame-top frame)))))))

(ert-deftest gui-incremental/xcb-resize-realizes-size-position-and-layout ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let* ((frame (emacs-frame-make-frame '((width . 80) (height . 36))))
         (nelisp-gui-frontend--xcb 'r21-xcb)
         (nelisp-gui-frontend--renderer [r21-surface])
         (nelisp-gui-frontend--paint-needed nil)
         (nelisp-gui-pango-force-paint nil)
         (events nil) (layout nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (emacs-frame-pixels-install frame 10 18 #'ignore)
    (emacs-frame-set-frame-size frame 80 36)
    (emacs-frame-set-frame-position frame 40 30)
    (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
    (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
    (cl-letf (((symbol-function 'emacs-window-layout-frame)
               (lambda (&rest args) (setq layout args)))
              ((symbol-function 'nelisp-gui-xcb-resize-width)
               (lambda (_connection width) (push (cons 'width width) events)))
              ((symbol-function 'nelisp-gui-xcb-resize-height)
               (lambda (_connection height) (push (cons 'height height) events)))
              ((symbol-function 'nelisp-gui-xcb-set-position)
               (lambda (_connection left top)
                 (push (list 'position left top) events)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature _surface width height)
                 (push (list name width height) events) 0)))
      (nelisp-gui-frontend--resize-frame frame)
      (should (equal '(width . 800) (assq 'width events)))
      (should (equal '(height . 675) (assq 'height events)))
      (should (member '(position 40 30) events))
      (should (equal '(80 36 2 1 800 10) layout))
      (should (equal '(80 . 36) (cons (emacs-frame-frame-width frame)
                                       (emacs-frame-frame-height frame))))
      (should nelisp-gui-frontend--paint-needed)
      (should nelisp-gui-pango-force-paint)))))

(ert-deftest gui-incremental/window-tree-lines-keep-the-frame-text-grid ()
  "Menu and tool bar pixels stay outside the logical text-grid allocation."
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 716)))
      (should (= 30 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 608)))
      (setf (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (setf (emacs-frame-menu-bar-lines frame) 0
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (setf (emacs-frame-menu-bar-lines frame) 0
            (emacs-frame-tool-bar-lines frame) 0
            (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (should (= 30 (nelisp-gui-frontend--window-tree-lines 30 frame))))))

(ert-deftest gui-incremental/native-resize-events-ignore-stale-intermediate-sizes ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (nelisp-gui-frontend--pending-native-resize nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (nelisp-gui-frontend--remember-native-resize 800 716)
      (should (eq 'stale
                  (nelisp-gui-frontend--native-resize-event-action frame 800 675)))
      (should (eq 'matched
                  (nelisp-gui-frontend--native-resize-event-action frame 800 716)))
      (should-not nelisp-gui-frontend--pending-native-resize)
      (should (eq 'external
                  (nelisp-gui-frontend--native-resize-event-action frame 800 675))))))

(ert-deftest gui-incremental/xcb-configure-keeps-gtk-window-tree-allocation ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (should (nelisp-gui-frontend--native-size-matches-frame-p frame 800 716))
      (should-not (nelisp-gui-frontend--native-size-matches-frame-p frame 800 675))
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 716)))
      (should (= 33 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 675)))
      (setf (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 675))))))

(ert-deftest gui-incremental/delayed-initial-toolbar-realizes-and-resizes ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (nelisp-gui-frontend--xcb 'r21-xcb)
        (nelisp-gui-frontend--renderer [r21-surface])
        (calls nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 0)
      (cl-letf (((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41))
                ((symbol-function 'nelisp-gui-frontend--resize-frame)
                 (lambda (target) (push target calls))))
        (nelisp-gui-frontend--realize-initial-toolbar frame)
        (should (= 41 (emacs-frame-tool-bar-pixel-height frame)))
        (should (equal (list frame) calls))
        (nelisp-gui-frontend--realize-initial-toolbar frame)
        (should (equal (list frame) calls))))))

(ert-deftest gui-incremental/initial-toolbar-pixels-match-gnu-default-frame ()
  "An unconfigured GNU -Q toolbar has no extra initial X height."
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1)
      (cl-letf (((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41)))
        (let ((nelisp-gui-frontend--suppress-initial-toolbar-layout t))
          (should (= 0 (nelisp-gui-frontend--toolbar-pixel-height frame))))
        (let ((nelisp-gui-frontend--suppress-initial-toolbar-layout nil))
          (should (= 41 (nelisp-gui-frontend--toolbar-pixel-height frame))))))))

(ert-deftest gui-incremental/initial-frame-size-and-position-honor-alist-precedence ()
  (let ((default-frame-alist '((width . 120) (height . 40) (left . 20) (top . 30)))
        (initial-frame-alist '((width . 100) (height . 32) (left . 50))))
    (should (equal '(100 . 32) (nelisp-gui-frontend--initial-text-size)))
    (should (equal '(50 . 30) (nelisp-gui-frontend--initial-frame-position)))))

(ert-deftest gui-incremental/echo-resize-nil-truncates-and-combining-marks-wrap-with-base ()
  (let ((nelisp-gui-pango-cell-width 8))
    (should (equal '("abcd")
                   (nelisp-gui-pango--echo-display-rows
                    "abcdefgh" 4 1 nil)))
    (should (equal '("abcd" "efgh")
                   (nelisp-gui-pango--echo-display-rows
                    "abcdefgh" 4 2 t)))
    (should (equal '("á" "b")
                   (nelisp-gui-pango--echo-display-rows
                    "áb" 1 2 t)))))

(ert-deftest gui-incremental/tall-minibuffer-wrap-disables-pango-truncation ()
  (let ((window (emacs-window--make-leaf nil 80 2))
        (nelisp-gui-frontend--xcb t)
        (resize-mini-windows 'grow-only)
        (emacs-redisplay-truncate-lines t))
    (emacs-window-set-window-parameter window 'minibuffer t)
    (should-not (nelisp-gui-pango--window-truncate-lines-p window nil))
    (let ((resize-mini-windows nil))
      (should (nelisp-gui-pango--window-truncate-lines-p window nil)))))

(ert-deftest gui-incremental/mini-preflight-reserves-hidden-fringe-continuation ()
  (let ((nelisp-gui-pango-right-fringe 0)
        (emacs-redisplay--pixel-cell-width 8)
        (max-mini-window-height 10))
    (cl-letf (((symbol-function 'nelisp-gui-pango--special-glyph-pixel-width)
               (lambda (_) 4)))
      (let ((capacity
             (nelisp-gui-pango--pixel-row-capacity 80 nil nil)))
        ;; The continuation marker's measured 4-pixel advance is the reserve.
        (should (= 76 capacity))
        (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                   (lambda (&rest _) (cons 8 'default))))
          (should (= 2
                     (emacs-redisplay-mini-required-lines
                      (make-string 10 ?a) 10 20 capacity)))
          (should (= 3
                     (emacs-redisplay-mini-required-lines
                      (make-string 19 ?a) 10 20 capacity)))))
      (should (= 80 (nelisp-gui-pango--pixel-row-capacity 80 t nil)))
      (with-temp-buffer
        (insert "a\n")
        (setq-local display-line-numbers t)
        (let ((nelisp-gui-pango-cell-width 9))
          (should (= (- 80 36) (nelisp-gui-pango--pixel-row-capacity
                                80 nil t (current-buffer))))))
      (should (= 80 (nelisp-gui-pango--pixel-row-capacity 80 nil t)))
      (should (= 80
                 (emacs-window-builtins--mini-preflight-pixel-width
                  80 nil t nil))))))

(ert-deftest gui-incremental/mini-preflight-skips-an-unchanged-one-line-mini-window ()
  (should-not (emacs-window-builtins--mini-resize-needed-p nil nil 1))
  (should (emacs-window-builtins--mini-resize-needed-p t nil 1))
  (should (emacs-window-builtins--mini-resize-needed-p nil "prompt" 1))
  (should (emacs-window-builtins--mini-resize-needed-p nil nil 2)))

(ert-deftest gui-incremental/mini-preflight-fast-path-skips-frame-geometry ()
  (cl-letf (((symbol-function 'emacs-frame-selected-frame)
             (lambda () (ert-fail "idle mini preflight queried frame")))
            ((symbol-function 'nelisp-gui-pango--window-geometry)
             (lambda (&rest _) (ert-fail "idle mini preflight queried geometry"))))
    (should-not
     (emacs-window-builtins--preflight-mini-window 'mini nil nil 1))))

(defun nelisp-gui-test--rects-match-bitmap-p (bitmap rects x y width height)
  "Whether RECTS exactly cover the visible bitmap pixels within the clip."
  (let* ((origin-x (+ x (/ (- width 8) 2)))
         (origin-y (+ y (/ (- height 8) 2)))
         expected actual)
    (dotimes (row height)
      (dotimes (column width)
        (let* ((pixel-x (+ x column))
               (pixel-y (+ y row))
               (bitmap-row (- pixel-y origin-y))
               (bitmap-column (- pixel-x origin-x)))
          (when (cl-some (lambda (rect)
                           (and (<= (nth 0 rect) pixel-x)
                                (< pixel-x (+ (nth 0 rect) (nth 2 rect)))
                                (<= (nth 1 rect) pixel-y)
                                (< pixel-y (+ (nth 1 rect) (nth 3 rect)))))
                         rects)
            (push (cons pixel-x pixel-y) actual))
          (when (and (<= 0 bitmap-row) (< bitmap-row 8)
                     (<= 0 bitmap-column) (< bitmap-column 8)
                     (/= 0 (logand (aref bitmap bitmap-row)
                                   (lsh 1 (- 7 bitmap-column)))))
            (push (cons pixel-x pixel-y) expected)))))
    (equal expected actual)))

(ert-deftest gui-incremental/pango-right-curly-continuation-bitmap-and-boundary ()
  (let ((b (generate-new-buffer " *continuation-bitmap*")) rects fills)
    (unwind-protect
        (progn
          (with-current-buffer b (insert "abc\ndef"))
          (let ((row (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 4))
                (continued (emacs-redisplay--make-glyph-row :start-pos 4 :end-pos 7
                                                            :continuation-p t))
                (after-newline (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 5)))
            (should (nelisp-gui-pango--continuation-row-p b row continued))
            (should-not (nelisp-gui-pango--continuation-row-p 'not-a-buffer row continued))
            (should-not (nelisp-gui-pango--continuation-row-p b after-newline continued)))
          (should (equal nelisp-gui-pango--right-curly-bitmap
                         [#x3c #x3e #x03 #x27 #x3f #x3e #x3c #x3e]))
          (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
                     (lambda (&rest _) '(0 0 0)))
                    ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
                    ((symbol-function 'nelisp-gui-pango--rect)
                     (lambda (_r x y w h) (push (list x y w h) rects)))
                    ((symbol-function 'nelisp-gui-xcb-call)
                     (lambda (name &rest _)
                       (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
            (nelisp-gui-pango--paint-right-curly [0 42] 10 20 8 8 nil)
            (should (= (length rects) 9))
            (should (= fills 1))
            (should (nelisp-gui-test--rects-match-bitmap-p
                     nelisp-gui-pango--right-curly-bitmap rects 10 20 8 8))
            (setq rects nil)
            (nelisp-gui-pango--paint-right-curly [0 42] 10 20 4 5 nil)
            (should rects)
            (dolist (rect rects)
              (should (and (<= 10 (nth 0 rect)) (< (nth 0 rect) 14)
                           (<= 20 (nth 1 rect)) (< (nth 1 rect) 25))))))
      (kill-buffer b))))

(ert-deftest gui-incremental/pango-left-curly-continuation-bitmap ()
  (let (rects fills)
    (should (equal nelisp-gui-pango--left-curly-bitmap
                   [#x3c #x7c #xc0 #xe4 #xfc #x7c #x3c #x7c]))
    (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
               (lambda (&rest _) '(0 0 0)))
              ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (_r x y w h) (push (list x y w h) rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _)
                 (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
      (nelisp-gui-pango--paint-left-curly [0 42] 10 20 8 8 nil)
      (should (= (length rects) 9))
      (should (= fills 1))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--left-curly-bitmap rects 10 20 8 8)))))

(ert-deftest gui-incremental/pango-native-truncation-bitmaps ()
  "The native truncation painters use GNU's centered, clipped 8 by 8 marks."
  (let (rects fills)
    (should (equal nelisp-gui-pango--right-truncation-bitmap
                   [#x18 #x0c #x06 #x3f #x3f #x06 #x0c #x18]))
    (should (equal nelisp-gui-pango--left-truncation-bitmap
                   [#x18 #x30 #x60 #xfc #xfc #x60 #x30 #x18]))
    (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
               (lambda (&rest _) '(0 0 0)))
              ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (_r x y w h) (push (list x y w h) rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _)
                 (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
      (nelisp-gui-pango--paint-right-truncation [0 42] 10 20 8 8 nil)
    (should (= (length rects) 8))
      (should (= fills 1))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--right-truncation-bitmap rects 10 20 8 8))
      (setq rects nil)
      (nelisp-gui-pango--paint-left-truncation [0 42] 10 20 8 8 nil)
      (should (= (length rects) 8))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--left-truncation-bitmap rects 10 20 8 8))
      (setq rects nil)
      (nelisp-gui-pango--paint-left-truncation [0 42] 10 20 5 6 nil)
      (should rects)
      (dolist (rect rects)
        (should (and (<= 10 (nth 0 rect)) (< (nth 0 rect) 15)
                     (<= 20 (nth 1 rect)) (< (nth 1 rect) 26)))))))

(ert-deftest gui-incremental/pango-truncation-side-respects-buffer-map ()
  "Logical flags use the matching fringe side and the buffer's map entry."
  (let ((left-row (emacs-redisplay--make-glyph-row :left-truncated-p t))
        (right-row (emacs-redisplay--make-glyph-row :right-truncated-p t))
        (both-row (emacs-redisplay--make-glyph-row
                   :left-truncated-p t :right-truncated-p t))
        (rtl-end-row (emacs-redisplay--make-glyph-row
                      :direction 'right-to-left :right-truncated-p t))
        (mapping '((truncation left-arrow right-arrow))))
    (should (equal '(left) (nelisp-gui-pango--truncation-indicator-side
                            left-row mapping 8 8)))
    (should (equal '(right) (nelisp-gui-pango--truncation-indicator-side
                             right-row mapping 8 8)))
    (should (equal '(left right)
                   (nelisp-gui-pango--truncation-indicator-side both-row mapping 8 8)))
    (should (equal '(left) (nelisp-gui-pango--truncation-indicator-side
                            rtl-end-row mapping 8 8)))
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 rtl-end-row mapping 0 8))
    ;; A buffer-local nil suppresses only its own logical side.
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 left-row '((truncation nil right-arrow)) 8 0))
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 rtl-end-row '((truncation nil right-arrow)) 8 0))
    (should (equal '(right) (nelisp-gui-pango--truncation-indicator-side
                             right-row '((truncation nil right-arrow)) 0 8)))
    (should (equal '(right)
                   (nelisp-gui-pango--truncation-indicator-side
                    both-row '((truncation nil right-arrow)) 8 8)))
    (should (equal '(left)
                   (nelisp-gui-pango--truncation-indicator-side
                    both-row '((truncation left-arrow nil)) 8 8)))))

(defmacro gui-incremental--world (&rest body)
  `(let ((nelisp-ec--buffers nil) (nelisp-ec--current-buffer nil)
         (emacs-window--id-counter 0) (emacs-window--root nil) (emacs-window--selected nil)
         (emacs-redisplay-paint-mode-line-p nil))
     ,@body))

(ert-deftest gui-incremental/title-refresh-skips-unchanged-frames-and-consumes-dirty-state ()
  (let ((nelisp-gui-frontend--title-dirty nil)
        (emacs-redisplay--frame-title-update-needed nil)
        (calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-frontend--update-title)
               (lambda () (setq calls (1+ calls)))))
      (nelisp-gui-frontend--maybe-update-title)
      (should (= calls 0))
      (setq emacs-redisplay--frame-title-update-needed t)
      (nelisp-gui-frontend--maybe-update-title)
      (should (= calls 1))
      (should-not emacs-redisplay--frame-title-update-needed)
      (nelisp-gui-frontend--maybe-update-title)
      (should (= calls 1)))))

(ert-deftest gui-incremental/title-refresh-skips-safe-buffer-name-formats ()
  (dolist (format '(nil "%b - r72"))
    (let ((window 'r72-title-window)
          (inputs 'same)
          (saved-inputs 'same)
          (frame-title-format format)
          (nelisp-gui-frontend--title-dirty nil)
          (emacs-redisplay--frame-title-update-needed t)
          (calls 0))
      (cl-letf (((symbol-function 'emacs-window-selected-window)
                 (lambda () window))
                ((symbol-function 'nelisp-gui-frontend--default-title-inputs-unchanged-p)
                 (lambda (&optional _window) (eq inputs saved-inputs)))
                ((symbol-function 'nelisp-gui-frontend--remember-default-title-inputs)
                 (lambda (&optional _window) (setq saved-inputs inputs)))
                ((symbol-function 'nelisp-gui-frontend--update-title)
                 (lambda () (setq calls (1+ calls)))))
        (nelisp-gui-frontend--redisplay-window-branch window 'rebuild)
        (should (= calls 0))
        (should-not emacs-redisplay--frame-title-update-needed)
        (setq inputs 'renamed
              emacs-redisplay--frame-title-update-needed t)
        (nelisp-gui-frontend--redisplay-window-branch window 'rebuild)
        (should (= calls 1))
        (should (eq saved-inputs 'renamed))
        (should-not emacs-redisplay--frame-title-update-needed)
        (setq nelisp-gui-frontend--title-dirty t
              emacs-redisplay--frame-title-update-needed t)
        (nelisp-gui-frontend--redisplay-window-branch window 'incremental)
        (should (= calls 2))
        (should-not emacs-redisplay--frame-title-update-needed)))))

(ert-deftest gui-incremental/title-refresh-before-pango-tracks-safe-inputs ()
  (let ((window 'r72-title-window)
        (inputs 'same)
        (saved-inputs 'same)
        (frame-title-format "%b")
        (nelisp-gui-frontend--title-dirty nil)
        (emacs-redisplay--frame-title-update-needed nil)
        (calls 0))
    (cl-letf (((symbol-function 'emacs-window-selected-window)
               (lambda () window))
              ((symbol-function 'nelisp-gui-frontend--default-title-inputs-unchanged-p)
               (lambda (&optional _window) (eq inputs saved-inputs)))
              ((symbol-function 'nelisp-gui-frontend--remember-default-title-inputs)
               (lambda (&optional _window) (setq saved-inputs inputs)))
              ((symbol-function 'nelisp-gui-frontend--update-title)
               (lambda () (setq calls (1+ calls)))))
      (nelisp-gui-frontend--maybe-update-simple-title-before-pango window)
      (should (= calls 0))
      (setq inputs 'renamed)
      (nelisp-gui-frontend--maybe-update-simple-title-before-pango window)
      (should (= calls 1))
      (should (eq saved-inputs 'renamed))
      (should-not emacs-redisplay--frame-title-update-needed)
      (setq frame-title-format nelisp-gui-frontend--default-frame-title-format
            nelisp-gui-frontend--title-dirty t)
      (nelisp-gui-frontend--maybe-update-simple-title-before-pango window)
      (should (= calls 2))
      (should-not nelisp-gui-frontend--title-dirty)
      (setq frame-title-format "%m"
            nelisp-gui-frontend--title-dirty t
            emacs-redisplay--frame-title-update-needed t)
      (nelisp-gui-frontend--maybe-update-simple-title-before-pango window)
      (should (= calls 2))
      (should nelisp-gui-frontend--title-dirty)
      (nelisp-gui-frontend--redisplay-window-branch window 'rebuild)
      (should (= calls 3))
      (should-not nelisp-gui-frontend--title-dirty)
      (should-not emacs-redisplay--frame-title-update-needed))))

(ert-deftest gui-incremental/title-refresh-skips-point-only-cursor-updates ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *title-point-only*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t)
          (emacs-redisplay--frame-title-update-needed nil)
          (branches nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\n")
             (setq-local mode-line-format '("%l"))
             (goto-char 1))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point window 1)
           (emacs-redisplay-redisplay-window handle window)
           (emacs-redisplay--clear-frame-line-span-cache)
           (setq emacs-redisplay--frame-title-update-needed nil)
           (with-current-buffer buffer (goto-char 5))
           (emacs-window-set-window-point window 5)
           (let ((emacs-redisplay-window-branch-hook
                  (list (lambda (_window branch) (push branch branches)))))
             (emacs-redisplay-redisplay-window handle window))
           (should (equal '(cursor) branches))
           (should-not emacs-redisplay--frame-title-update-needed))
       (kill-buffer buffer)))))

(ert-deftest gui-incremental/title-refresh-follows-buffer-switch-name-and-modified-state ()
  (gui-incremental--world
   (let* ((first (generate-new-buffer " *title-first*"))
          (second (generate-new-buffer " *title-second*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t)
          (emacs-redisplay--frame-title-update-needed nil))
     (unwind-protect
         (progn
           (with-current-buffer first (insert "title buffer\n"))
           (with-current-buffer second (insert "title buffer\n"))
           (emacs-window-set-window-buffer window first)
           (emacs-redisplay-redisplay-window handle window)
           (emacs-redisplay--clear-frame-line-span-cache)
           (setq emacs-redisplay--frame-title-update-needed nil)
           (emacs-window-set-window-buffer window second)
           (emacs-redisplay-redisplay-window handle window)
           (emacs-redisplay--clear-frame-line-span-cache)
           (should emacs-redisplay--frame-title-update-needed)
           (setq emacs-redisplay--frame-title-update-needed nil)
           (with-current-buffer second (rename-buffer " *title-renamed*" t))
           (emacs-redisplay-redisplay-window handle window)
           (emacs-redisplay--clear-frame-line-span-cache)
           (should emacs-redisplay--frame-title-update-needed)
           (setq emacs-redisplay--frame-title-update-needed nil)
           (with-current-buffer second (set-buffer-modified-p nil))
           (emacs-redisplay-redisplay-window handle window)
           (emacs-redisplay--clear-frame-line-span-cache)
           (should emacs-redisplay--frame-title-update-needed))
       (kill-buffer first)
       (kill-buffer second)))))

(ert-deftest gui-incremental/title-refresh-invalidates-on-format-and-frame-parameters ()
  (let ((nelisp-gui-frontend--title-dirty nil)
        (emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setq nelisp-gui-frontend--title-dirty nil)
      (emacs-frame-set-frame-parameter frame 'title "Explicit title")
      (should nelisp-gui-frontend--title-dirty)
      (setq nelisp-gui-frontend--title-dirty nil)
      (emacs-frame-set-frame-parameter frame 'name "Explicit name")
      (should nelisp-gui-frontend--title-dirty)
      (setq nelisp-gui-frontend--title-dirty nil)
      (emacs-frame-make-frame '((width . 80) (height . 36)))
      (should nelisp-gui-frontend--title-dirty))
    (let ((nelisp-gui-frontend--title-dirty nil)
          (frame-title-format "%b"))
      (setq frame-title-format "%b -- updated")
      (should nelisp-gui-frontend--title-dirty))))

(ert-deftest gui-incremental/source-lines-reuse-and-lazy-positions ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "incremental"))
          (nelisp-ec--current-buffer b)
          (_ (nelisp-ec-insert "alpha\nbeta\ngamma\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (let* ((m (emacs-redisplay-redisplay-window h w))
            (rows (emacs-redisplay-glyph-matrix-rows m))
            (beta (emacs-redisplay-glyph-row-glyphs (aref rows 1)))
            (tokens (symbol-function 'emacs-redisplay--display-tokens)) (calls 0))
       (nelisp-ec-goto-char 1) (nelisp-ec-insert "X")
       (emacs-window-set-window-point w 2)
       (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                  (lambda (&rest args) (setq calls (1+ calls)) (apply tokens args))))
         (emacs-redisplay-redisplay-window h w))
       (should (= calls 0))
       (should (equal "Xalpha" (emacs-redisplay-glyph-row-text (aref rows 0))))
       (should (eq beta (emacs-redisplay-glyph-row-glyphs (aref rows 1))))
       (should (= 8 (emacs-redisplay--effective-buf-pos (aref rows 1) (aref beta 0))))
       (should-not (aref (emacs-redisplay-glyph-matrix-dirty-set m) 1))
       (should (equal '(0 . 1) (emacs-redisplay-glyph-matrix-cursor m)))))))

(ert-deftest gui-incremental/large-viewport-does-not-read-full-buffer ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-native*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-truncate-lines nil))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert (make-string 100000 ?a))
             (setq truncate-lines nil word-wrap nil mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
             (goto-char 2))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 2)
           (cl-letf (((symbol-function 'emacs-redisplay--buffer-string)
                      (lambda (&rest _) (ert-fail "full-buffer read"))))
             (let ((m (emacs-redisplay-redisplay-window h w)))
               (should (equal '(0 . 1) (emacs-redisplay-glyph-matrix-cursor m)))
               (should (= (emacs-window-window-height w) (length (emacs-redisplay-glyph-matrix-rows m)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/paint-restores-cursor-and-reuses-cell-rows ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "damage"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "alpha\nbeta\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0)
                     nil nil nil (make-vector 4 nil)))
          (nelisp-gui-pango-force-paint t) (mark-active nil) (draws nil))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
               ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
               ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango-row)
                (lambda (_r _row _left top _width) (push top draws))))
       (nelisp-gui-pango-paint r h)
       (should (= (length draws) (emacs-window-window-height w)))
       (nelisp-gui-pango--ensure-cells r)
       (let ((cells (aref (aref (cdr (assq (emacs-window-id w) (aref r 8))) 1) 1)))
         (should cells)
         (setq draws nil)
         (nelisp-gui-pango-paint r h)
         (should-not draws)
         (should (equal '(0 . 0) (emacs-redisplay-glyph-matrix-cursor
                                   (emacs-redisplay-glyph-matrix h w))))
         (should (eq cells (aref (aref (cdr (assq (emacs-window-id w) (aref r 8))) 1) 1))))
       (setq draws nil)
       (emacs-window-set-window-point w 7)
       (nelisp-gui-pango-paint r h)
       ;; Only the row the cursor left is drawn again, clipped to its cell.
       ;; The new cursor goes over the retained text of its row, as GNU's
       ;; `erase_phys_cursor' and `draw_phys_cursor_glyph' (xdisp.c) do.
       (should (equal draws '(0)))
       (should (equal '(1 . 0) (emacs-redisplay-glyph-matrix-cursor
                                 (emacs-redisplay-glyph-matrix h w))))
       (setq draws nil nelisp-gui-pango-force-paint t)
       (nelisp-gui-pango-paint r h)
       (should (= (length draws) (emacs-window-window-height w)))))))

(ert-deftest gui-incremental/forced-redisplay-paints-each-typed-character ()
  "The retained edit paint must draw the text the edit left in the buffer.
It once repainted the row of a matrix nobody had rebuilt: each key was
cheap, and the typed character never reached the screen."
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-typing*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0)
                     nil nil nil (make-vector 4 nil)))
          (retained (symbol-function 'nelisp-gui-pango--paint-retained-edit))
          (nelisp-gui-pango-force-paint nil) (mark-active nil)
          (painted nil) (retained-count 0))
     (unwind-protect
         (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
                   ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
                   ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-pango--paint-retained-edit)
                    (lambda (&rest args)
                      (let ((done (apply retained args)))
                        (when done (setq retained-count (1+ retained-count)))
                        done)))
                   ((symbol-function 'nelisp-gui-pango-row)
                    (lambda (_r row &rest _)
                      (push (emacs-redisplay-glyph-row-text row) painted))))
           (set-buffer b)
           (insert "alpha\nbeta\ngamma\n")
           (setq mode-line-format nil)
           (goto-char 11)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 11)
           (nelisp-gui-pango-paint r h)
           (dolist (text '("betax" "betaxy" "betaxyz"))
             (setq painted nil)
             (insert (substring text -1))
             (emacs-window-set-window-point w (point))
             (nelisp-gui-pango-paint r h)
             (should (member text painted)))
           ;; Without this the test would also pass through full repaints.
           (should (= 3 retained-count)))
       (kill-buffer b)))))

(defvar nelisp-gui-frontend--paint-needed)

(defun gui-incremental--count-edit-rebuilds (setup edits &optional paint-needed)
  "Return the matrix rebuilds of each of EDITS, painted after SETUP.
PAINT-NEEDED is the frontend's flag: nil under a forced redisplay, t for a key
the command loop has read.
SETUP fills the current buffer and leaves point there.  After every edit the
rows of the matrix must be those of a matrix built from nothing."
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-rebuilds*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0)
                     nil nil nil (make-vector 4 nil)))
          (redisplay (symbol-function 'emacs-redisplay-redisplay-window))
          (nelisp-gui-pango-force-paint nil) (mark-active nil)
          (nelisp-gui-frontend--paint-needed paint-needed)
          (count 0) (counts nil)
          (texts (lambda (handle)
                   (mapcar (lambda (row) (and row (emacs-redisplay-glyph-row-text row)))
                           (append (emacs-redisplay-glyph-matrix-rows
                                    (emacs-redisplay--get-matrix handle w))
                                   nil)))))
     (unwind-protect
         (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
                   ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
                   ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
                   ((symbol-function 'nelisp-gui-pango-row) (lambda (&rest _) nil))
                   ((symbol-function 'emacs-redisplay-redisplay-window)
                    (lambda (&rest args)
                      (setq count (1+ count))
                      (apply redisplay args))))
           (set-buffer b)
           (setq mode-line-format nil)
           (funcall setup)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (nelisp-gui-pango-paint r h)
           (dolist (edit edits)
             (funcall edit)
             (emacs-window-set-window-point w (point))
             (setq count 0)
             (nelisp-gui-pango-paint r h)
             (push count counts)
             (let ((fresh (emacs-redisplay-init)))
               (funcall redisplay fresh w)
               (should (equal (funcall texts h) (funcall texts fresh))))))
       (kill-buffer b))
     (nreverse counts))))

(ert-deftest gui-incremental/hidden-insert-rebuilds-the-matrix-once ()
  "A retained edit that declines hands its matrix to the full painter."
  (dolist (paint-needed '(nil t))
    (let ((type (lambda () (insert "x"))))
      (should
       (equal '(1 1 1)
              (gui-incremental--count-edit-rebuilds
               (lambda ()
                 (insert "* one\nhidden body\nmore body\n* two\n")
                 (overlay-put (make-overlay 6 28) 'invisible t)
                 (setq buffer-invisibility-spec t)
                 (goto-char 12))
               (list type type type) paint-needed))))))

(ert-deftest gui-incremental/numbered-insert-rebuilds-the-matrix-once ()
  "With line numbers the retained edit declines before it rebuilds."
  (let ((type (lambda () (insert "x"))))
    (should
     (equal '(1 1)
            (gui-incremental--count-edit-rebuilds
             (lambda ()
               (insert "alpha\nbeta\ngamma\n")
               (setq-local display-line-numbers t)
               (goto-char 11))
             (list type type))))))

(ert-deftest gui-incremental/changed-inputs-do-not-reuse-an-edit-rebuild ()
  "A rebuild is reused only while the window's inputs are those it was built from."
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-reuse*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (set-buffer b)
           (insert "alpha\nbeta\n")
           (setq mode-line-format nil)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (let* ((matrix (emacs-redisplay-redisplay-window h w))
                  (fp (emacs-redisplay-glyph-matrix-fingerprint matrix))
                  (rebuild (list matrix w (emacs-redisplay--rebuild-inputs w)))
                  (get (lambda (&optional capacity left)
                         (emacs-redisplay--rebuilt-matrix
                          rebuild w (or capacity (aref fp 28)) (aref fp 29)
                          (aref fp 30) (or left (if (aref fp 31) 0 8))
                          (if (aref fp 32) 0 8)))))
             (should (eq matrix (funcall get)))
             (should-not (emacs-redisplay--rebuilt-matrix
                          nil w (aref fp 28) (aref fp 29) (aref fp 30) 8 8))
             (should-not (funcall get 12345))
             (should-not (funcall get nil (if (aref fp 31) 8 0)))
             (goto-char 2)
             (should-not (funcall get))
             (goto-char (point-max))
             (should (eq matrix (funcall get)))
             (put-text-property 1 3 'face 'bold)
             (should-not (funcall get))))
       (kill-buffer b)))))

(defun gui-incremental--typed-rows (splice column &optional table)
  "Type three characters at COLUMN of a line and return the matrix contents.
With SPLICE nil the edited line is always built from its text.  TABLE is the
buffer's display table.  The result is
\(SPLICED . ROWS), SPLICED counting the rows made from the old row's glyphs."
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-splice*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (original (symbol-function 'emacs-redisplay--splice-inserted-glyph))
          (emacs-redisplay--pixel-cell-width 10)
          (emacs-redisplay--pixel-row-capacity 800)
          (nelisp-gui-pango--default-monospace-p t)
          (mark-active nil) (spliced 0) matrix)
     (unwind-protect
         (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                    (lambda (&rest _) '(10 . "Mono")))
                   ((symbol-function 'emacs-redisplay--splice-inserted-glyph)
                    (lambda (&rest args)
                      (let ((row (and splice (apply original args))))
                        (when row (setq spliced (1+ spliced)))
                        row))))
           (set-buffer b)
           (insert "first line\nplain (bold) tail end\nlast line\n")
           (setq buffer-display-table table)
           (put-text-property 18 24 'face 'bold)
           (put-text-property 18 24 'mouse-face 'highlight)
           (setq mode-line-format nil)
           (goto-char (+ 12 column))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (setq matrix (emacs-redisplay-redisplay-window h w))
           (dotimes (i 3)
             (insert-and-inherit (string (+ ?a i)))
             (emacs-window-set-window-point w (point))
             (setq matrix (emacs-redisplay-redisplay-window h w)))
           (cons spliced
                 (list (mapcar
                        (lambda (row)
                          (list (emacs-redisplay-glyph-row-used row)
                                (emacs-redisplay-glyph-row-hash row)
                                (emacs-redisplay-glyph-row-start-pos row)
                                (emacs-redisplay-glyph-row-end-pos row)
                                (mapcar
                                 (lambda (glyph)
                                   (and glyph
                                        (list (emacs-redisplay--effective-buf-pos
                                               row glyph)
                                              glyph)))
                                 (append (emacs-redisplay-glyph-row-glyphs row)
                                         nil))))
                        (append (emacs-redisplay-glyph-matrix-rows matrix) nil))
                       (append (emacs-redisplay-glyph-matrix-line-cache matrix) nil)
                       (emacs-redisplay-glyph-matrix-cursor matrix))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/typed-row-from-old-glyphs-equals-a-built-row ()
  "Glyphs kept from the old row must equal those built from the line's text."
  (dolist (column '(0 1 5 8 12 21))
    (let ((reused (gui-incremental--typed-rows t column))
          (built (gui-incremental--typed-rows nil column)))
      (ert-info ((format "column %d" column))
        ;; The first edit after the initial display takes another path.
        (should (= 2 (car reused)))
        (should (= 0 (car built)))
        (should (equal (cdr built) (cdr reused)))))))

(defun gui-incremental--check-typed-row-cursor (hide)
  "Type into a row and compare its cursor columns with a scan.
With HIDE, the end of the row is hidden, so its text is longer than its glyphs."
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-cursor*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)) matrix)
     (unwind-protect
         (progn
           (set-buffer b)
           (insert "first line\nab\tcd 日本 end\nhidden one\nhidden two\nlast line\n")
           (when hide
             (setq buffer-invisibility-spec '((fold . t)))
             (overlay-put (make-overlay 24 46) 'invisible 'fold))
           (setq mode-line-format nil)
           (goto-char 17)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (emacs-redisplay-redisplay-window h w)
           (dotimes (_ 3)
             (insert "x")
             (emacs-window-set-window-point w (point))
             (setq matrix (emacs-redisplay-redisplay-window h w)))
           (let* ((inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix) 1))
                  (vec (emacs-redisplay-glyph-row-glyphs row))
                  (used (emacs-redisplay-glyph-row-used row))
                  (start (emacs-redisplay-glyph-row-start-pos row))
                  (end (emacs-redisplay-glyph-row-end-pos row)))
             ;; Typing left a glyph key here; otherwise this tests nothing new.
             (should (consp (aref inputs 1)))
             (should-not (keywordp (car (aref inputs 1))))
             (should (eq (and hide t) (> (- end start 1) used)))
             ;; GNU shows a point inside the hidden text on the first dot
             ;; of its ellipsis, whose position is where the text starts.
             (cl-loop
              with fold = (and hide (car (overlays-in start end)))
              for point from start below end do
              (ert-info ((format "point %d" point))
                        (should
                         (equal (cons 1 (or (cl-position-if
                                             (lambda (glyph)
                                               (let ((position
                                                      (and glyph
                                                           (emacs-redisplay--effective-buf-pos
                                                            row glyph))))
                                                 (and position
                                                      (>= position
                                                          (if (and fold
                                                                   (< point (overlay-end fold)))
                                                              (min point (overlay-start fold))
                                                            point)))))
                                             vec)
                                            used))
                                (emacs-redisplay--cursor-for-point matrix point)))))))
       (kill-buffer b)))))

(defun gui-incremental--font-lock-rows (edits fresh)
  "Apply EDITS to an Emacs Lisp buffer and return the faces in its matrix.
Each edit is (TEXT . STRING): insert STRING before TEXT.  Redisplay follows
every edit; with FRESH non-nil the last one builds a new matrix."
  (gui-incremental--world
   (let* ((noninteractive nil)
          (b (generate-new-buffer "incremental-font-lock"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (mark-active nil) matrix)
     (unwind-protect
         (progn
           (set-buffer b)
           (dotimes (i 4)
             (insert (format "(defun f-%d (x)\n  (list x 'sym (car x)))\n;; end %d\n" i i)))
           (emacs-lisp-mode)
           (font-lock-mode 1)
           (setq mode-line-format nil)
           (goto-char (point-min))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (setq matrix (emacs-redisplay-redisplay-window h w))
           (dolist (edit edits)
             (goto-char (point-min))
             (search-forward (car edit))
             (goto-char (match-beginning 0))
             (dolist (char (append (cdr edit) nil))
               (insert-and-inherit char)
               (emacs-window-set-window-point w (point))
               (setq matrix (emacs-redisplay-redisplay-window h w))))
           (when fresh
             (setq matrix (emacs-redisplay-redisplay-window
                           (emacs-redisplay-init) w)))
           (mapcar (lambda (row)
                     (mapcar (lambda (glyph)
                               (and glyph
                                    (cons (emacs-redisplay-glyph-char glyph)
                                          (emacs-redisplay-glyph-face glyph))))
                             (append (emacs-redisplay-glyph-row-glyphs row) nil)))
                   (append (emacs-redisplay-glyph-matrix-rows matrix) nil)))
       (kill-buffer b)))))

(ert-deftest gui-incremental/typed-text-is-fontified-like-a-new-matrix ()
  "Faces after typing must equal those of a matrix built from nothing."
  (let ((plain (gui-incremental--font-lock-rows nil nil)))
    ;; The first redisplay shows faces at all.
    (should (cl-some (lambda (row)
                       (cl-some (lambda (cell) (and (eql (car cell) ?d) (cdr cell))) row))
                     plain))
    (dolist (edits '((("'sym" . "ab")) (("'sym" . "\"")) (("'sym" . ";"))
                     (("'sym" . "\"a\" ")) (("end 1" . "xy"))
                     (("defun f-2" . ";")) (("f-1" . "g"))))
      (ert-info ((format "edits %S" edits))
        (let ((typed (gui-incremental--font-lock-rows edits nil)))
          (should-not (equal plain typed))
          (should (equal (gui-incremental--font-lock-rows edits t) typed)))))))

;; A goal column past a short row is the end of its line; a float column,
;; as `line-move-visual' passes it, counts as a whole one.
;; A point query after a paint must reuse the painted matrix.
(ert-deftest emacs-redisplay-test-point-query-keeps-a-current-matrix ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (let* ((window (emacs-window-selected-window))
           (nelisp-gui-pango-cell-width 9)
           (emacs-redisplay--pixel-cell-width nil)
           (fingerprint (make-vector 40 nil))
           (matrix (emacs-redisplay--make-glyph-matrix)))
      (cl-letf (((symbol-function 'face-attribute) (lambda (&rest _) 'painted))
                ((symbol-function 'selected-frame) (lambda () 'frame)))
        (aset fingerprint 0 (current-buffer))
        (aset fingerprint 1 (buffer-size))
        (aset fingerprint 3 (point-min))
        (aset fingerprint 4 (point-max))
        (aset fingerprint 5 (buffer-modified-tick))
        (aset fingerprint 6 (emacs-window-window-start window))
        (aset fingerprint 8 (emacs-window-window-width window))
        (aset fingerprint 9 (emacs-window-window-height window))
        (aset fingerprint 24 emacs-redisplay--face-generation)
        (aset fingerprint 27 '(painted painted painted painted))
        (setf (emacs-redisplay-glyph-matrix-fingerprint matrix) fingerprint)
        (should-not (nelisp-gui-pango--matrix-stale-for-point-query-p
                     matrix window (current-buffer)))
        (aset fingerprint 27 '(other painted painted painted))
        (should (nelisp-gui-pango--matrix-stale-for-point-query-p
                 matrix window (current-buffer)))))))

;; The numbers of a wrapped line must not land in its position offset.
(ert-deftest emacs-redisplay-test-numbered-wrapped-row-slots ()
  (with-temp-buffer
    (insert "one\n" (make-string 30 ?a) "\n")
    (setq-local display-line-numbers t)
    (let ((rows (emacs-redisplay--numbered-rows
                 (list (list (make-vector 10 nil) 5 15 nil)
                       (list (make-vector 10 nil) 15 25 t nil nil nil nil nil))
                 (current-buffer) 14 4 1)))
      (dolist (row rows)
        (should-not (nth 5 row))
        (should (= (nth 9 row) 4))
        (should (= (nth 10 row) 2))))))

;; Line prefixes, which `org-indent-mode' uses, are drawn in a terminal too.
(ert-deftest emacs-redisplay-test-terminal-line-prefix ()
  (with-temp-buffer
    (insert "one\n")
    (put-text-property 1 5 'line-prefix "  ")
    (put-text-property 1 5 'wrap-prefix ">")
    (let ((emacs-redisplay--xcb-window-p nil)
          (emacs-redisplay--pixel-cell-width nil))
      (dolist (case '((nil (?\s ?\s)) (t (?>))))
        (let ((glyphs (emacs-redisplay--prefix-glyphs
                       1 (current-buffer) (car case) 20)))
          (should (equal (mapcar #'emacs-redisplay-glyph-char glyphs)
                         (cadr case)))
          (dolist (glyph glyphs)
            (should-not (emacs-redisplay-glyph-buf-pos glyph))))))))

;; The text read for a window must not depend on where point is in it.
(ert-deftest emacs-redisplay-test-slice-does-not-follow-point ()
  (with-temp-buffer
    (dotimes (i 100) (insert (format "line %d\n" i)))
    (let ((ends nil) (buffer (current-buffer)))
      (cl-letf (((symbol-function 'emacs-redisplay--rebuild-source-slice)
                 (lambda (_window _buffer _text start end _width _height
                                  _point &optional _limit)
                   (list start end nil nil nil
                         (save-excursion
                           (goto-char start)
                           (let ((rows nil))
                             (while (< (point) end)
                               (push (list [] (point) (line-beginning-position 2))
                                     rows)
                               (forward-line 1))
                             (nreverse rows)))))))
        (dolist (line '(0 1 5 9 10 50))
          (goto-char (point-min))
          (forward-line line)
          (push (line-number-at-pos
                 (nth 1 (emacs-redisplay--bounded-rebuild-slice
                         nil buffer 1 (point) (point-max) 80 10)))
                ends)))
      ;; Ten rows: lines 0 to 9 share a slice, lower ones read past point.
      (should (equal (nreverse ends) '(13 13 13 13 23 63))))))

;; Tab stops count the line prefix, and a tab may come from a display table.
(ert-deftest emacs-redisplay-test-tab-stops-with-prefix-and-display-table ()
  (with-temp-buffer
    (insert "\tx\nab\tc\n")
    (let ((emacs-redisplay--xcb-window-p nil)
          (emacs-redisplay--pixel-cell-width nil)
          (emacs-redisplay-default-tab-width 8))
      (cl-flet ((cells (from to)
                  (cl-count-if
                   (lambda (token)
                     (and (emacs-redisplay-glyph-p token)
                          (<= from (emacs-redisplay-glyph-buf-pos token))
                          (< (emacs-redisplay-glyph-buf-pos token) to)))
                   (emacs-redisplay--display-tokens
                    (buffer-string) 1 (current-buffer) nil))))
        (should (equal (list (cells 1 2) (cells 6 7)) '(8 6)))
        (put-text-property 1 (point-max) 'line-prefix "   ")
        (should (equal (list (cells 1 2) (cells 6 7)) '(5 3)))
        (remove-text-properties 1 (point-max) '(line-prefix nil))
        (setq buffer-display-table (make-display-table))
        (aset buffer-display-table ?\t (vector ?> ?\t))
        (should (equal (list (cells 1 2) (cells 6 7)) '(8 6)))))))

;; GNU Emacs shows point after the overlay strings at its position.
(ert-deftest emacs-redisplay-test-point-follows-overlay-strings ()
  (with-temp-buffer
    (insert "abcd\n")
    (let ((emacs-redisplay--xcb-window-p nil)
          (emacs-redisplay--pixel-cell-width nil))
      (dolist (case '((2 before-string "XYZ" 1 4 4)
                      (2 after-string "XYZ" 1 4 4)
                      (5 after-string "XYZ" 4 7 7)
                      (5 after-string #("XYZ" 0 1 (cursor t)) 4 4 7)
                      (2 before-string #("XYZ" 1 2 (cursor t)) 1 4 4)
                      (2 after-string "漢" 1 3 3)))
        (let* ((overlay (make-overlay (car case) (car case)))
               (cells nil) (row nil))
          (overlay-put overlay (nth 1 case) (nth 2 case))
          (dolist (token (emacs-redisplay--display-tokens
                          (buffer-string) 1 (current-buffer) (list overlay)))
            (when (emacs-redisplay-glyph-p token)
              (push token cells)
              (when (> (emacs-redisplay-glyph-width token) 1) (push nil cells))))
          (setq cells (vconcat (nreverse cells))
                row (emacs-redisplay--make-glyph-row
                     :glyphs cells :used (length cells)))
          (should (= (nth 4 case)
                     (emacs-redisplay--skip-overlay-strings
                      row (nth 3 case) (car case))))
          (should (= (nth 5 case)
                     (let ((emacs-redisplay--ignore-cursor-property t))
                       (emacs-redisplay--skip-overlay-strings
                        row (nth 3 case) (car case)))))
          (delete-overlay overlay))))))

;; Only visible text decides whether rows differ in height.
(ert-deftest emacs-redisplay-test-row-height-ignores-hidden-text ()
  (with-temp-buffer
    (insert "title\n" (make-string 20000 ?x) "\nend\n")
    (put-text-property 100 200 'face '(:height 2.0))
    (let ((emacs-redisplay--pixel-cell-width 9))
      (cl-flet ((tall () (and (emacs-redisplay--buffer-variable-row-height-p
                               (current-buffer) 1 (point-max) nil)
                              t)))
        (should (tall))
        (let ((overlay (make-overlay 7 20007)))
          (overlay-put overlay 'invisible t)
          (should-not (tall))
          (delete-overlay overlay))
        (put-text-property 7 20007 'invisible t)
        (should-not (tall))
        ;; Tall text after the hidden part still counts.
        (put-text-property 20009 20010 'face '(:height 2.0))
        (should (tall))))))

;; Hiding text with an overlay changes no buffer tick.
(ert-deftest emacs-redisplay-test-terminal-snapshot-sees-overlays ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let* ((emacs-redisplay--xcb-window-p nil)
           (emacs-redisplay--xcb-paint-overlay-layer nil)
           (overlay (make-overlay 4 8))
           (before (emacs-redisplay--visible-overlay-fingerprint
                    (current-buffer) 1 10)))
      (overlay-put overlay 'invisible t)
      (should-not (equal before (emacs-redisplay--visible-overlay-fingerprint
                                 (current-buffer) 1 10))))))

;; A tab in buffer text fills the cells up to the next tab stop.
(ert-deftest emacs-redisplay-test-buffer-text-tab-stops ()
  (with-temp-buffer
    (insert "\tone\tx\nab\tcd\n")
    (let* ((emacs-redisplay--token-pixel-x nil)
           (emacs-redisplay-default-tab-width 8)
           (tokens (emacs-redisplay--display-tokens
                    (buffer-string) 1 (current-buffer) nil))
           (column 0) (seen nil))
      (dolist (token tokens)
        (if (emacs-redisplay--token-newline-p token) (setq column 0)
          (should-not (eq (emacs-redisplay-glyph-char token) ?\t))
          (unless (assq (emacs-redisplay-glyph-buf-pos token) seen)
            (push (cons (emacs-redisplay-glyph-buf-pos token) column) seen))
          (setq column (+ column (emacs-redisplay-glyph-width token)))))
      (should (equal (nreverse seen)
                     '((1 . 0) (2 . 8) (3 . 9) (4 . 10) (5 . 11) (6 . 16)
                       (8 . 0) (9 . 1) (10 . 2) (11 . 8) (12 . 9)))))))

(ert-deftest emacs-redisplay-test-vertical-motion-goal-column ()
  (require 'emacs-cc-indent-1)
  (with-temp-buffer
    (insert "long line\nend\nlast")
    (let* ((glyphs (lambda (from to)
                     (vconcat (mapcar (lambda (p) (emacs-redisplay--make-glyph
                                                   :char (char-after p) :width 1
                                                   :buf-pos p))
                                      (number-sequence from to)))))
           (rows (vector (emacs-redisplay--make-glyph-row
                          :glyphs (funcall glyphs 1 9) :used 9 :start-pos 1)
                         (emacs-redisplay--make-glyph-row
                          :glyphs (funcall glyphs 11 13) :used 3 :start-pos 11)
                         (emacs-redisplay--make-glyph-row
                          :glyphs (funcall glyphs 15 18) :used 4 :start-pos 15)))
           (matrix (emacs-redisplay--make-glyph-matrix :rows rows))
           (noninteractive nil) (line-move-visual t)
           (line-move-ignore-invisible nil)
           (move (lambda (column count)
                   (goto-char 3)
                   (emacs-cc-indent-1--vertical-motion (cons column count))
                   (point))))
      (cl-letf (((symbol-function 'emacs-redisplay-current-handle) (lambda () 'h))
                ((symbol-function 'emacs-redisplay-handlep) (lambda (_) t))
                ((symbol-function 'emacs-redisplay-handle-alive-p) (lambda (_) t))
                ((symbol-function 'emacs-redisplay--standard-buffer-p) (lambda (_) t))
                ((symbol-function 'emacs-redisplay--get-matrix) (lambda (&rest _) matrix))
                ((symbol-function 'emacs-redisplay--effective-buf-pos)
                 (lambda (_row glyph) (emacs-redisplay-glyph-buf-pos glyph)))
                ((symbol-function 'emacs-redisplay--visual-cursor-for-point)
                 (lambda (&rest _) '(0 . 2))))
        (should (= (funcall move 2 1) 13))
        (should (= (funcall move 2.0 1) 13))
        (should (= (funcall move 3 1) 14))
        (should (= (funcall move 8.0 1) 14))
        (should (= (funcall move 1.5 1) 12))
        (should (= (funcall move 9 2) 19))))))

;; `window-line-height' answers from the painted rows, as GNU Emacs does.
(ert-deftest emacs-redisplay-test-window-line-height-from-painted-rows ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive\n")
    (goto-char 5)
    (let* ((buffer (current-buffer))
           (window (emacs-window-selected-window))
           (rows (vconcat (mapcar (lambda (_) (emacs-redisplay--make-glyph-row))
                                  '(1 2 3 4 5))))
           (fingerprint (make-vector 40 nil))
           (matrix (emacs-redisplay--make-glyph-matrix :rows rows))
           (current t) (bottom 90))
      (aset fingerprint 0 buffer)
      (aset fingerprint 7 5)
      (setf (emacs-redisplay-glyph-matrix-fingerprint matrix) fingerprint)
      (cl-letf (((symbol-function 'emacs-redisplay-current-handle) (lambda () 'h))
                ((symbol-function 'emacs-redisplay-glyph-matrix)
                 (lambda (&rest _) matrix))
                ((symbol-function 'emacs-window--redisplay-matrix-current-p)
                 (lambda (&rest _) current))
                ((symbol-function 'emacs-redisplay--cursor-for-point)
                 (lambda (_matrix point) (and (= point 5) '(1 . 0))))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 18))
                ((symbol-function 'window-vscroll) (lambda (&rest _) 0))
                ((symbol-function 'window-body-height) (lambda (&rest _) bottom)))
        (should (equal (emacs-window-line-height nil window) '(18 1 18 0)))
        (should (equal (emacs-window-line-height 2 window) '(18 2 36 0)))
        (should (equal (emacs-window-line-height -1 window) '(18 4 72 0)))
        (should (equal (emacs-window-line-height 40 window) '(18 4 72 0)))
        (should-not (emacs-window-line-height -6 window))
        ;; Values of GNU Emacs 31.1 for a partly visible last line.
        (setq bottom 77)
        (should (equal (emacs-window-line-height -1 window) '(5 4 72 13)))
        (should (equal (emacs-window-line-height -2 window) '(18 3 54 0)))
        ;; A taller second row moves the rows after it.
        (setf (emacs-redisplay-glyph-row-pixel-height (aref rows 1)) 36
              (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix)
              (vector 0 0 18 18 18))
        (should (equal (emacs-window-line-height nil window) '(36 1 18 0)))
        (should (equal (emacs-window-line-height 2 window) '(18 2 54 0)))
        (should (equal (emacs-window-line-height -1 window) '(5 3 72 13)))
        (setq current nil)
        (should-not (emacs-window-line-height nil window))))))

;; The text kept around a typed row leaves out folded text.
(ert-deftest emacs-redisplay-test-visible-text-pieces-skip-folds ()
  (with-temp-buffer
    (insert "* One\nhidden body\n* Two\n* Three\n")
    (let* ((window (emacs-window-selected-window)) (buffer (current-buffer))
           (saved (emacs-window-window-parameter
                   window 'emacs-redisplay-fold-line-spans))
           (overlay (make-overlay 6 18)) (end (point-max)))
      (setq buffer-invisibility-spec t)
      (overlay-put overlay 'invisible t)
      (unwind-protect
          (let (runs pieces)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-fold-line-spans
             (cons :fold (cons 7 (emacs-redisplay--fold-line-spans
                                  buffer 1 end (list overlay)))))
            (setq runs (emacs-redisplay--visible-text-runs window 7 1 end))
            (should (equal runs (list (cons 1 6) (cons 18 end))))
            ;; A snapshot of another tick says nothing about the folds.
            (should (equal (emacs-redisplay--visible-text-runs window 8 1 end)
                           (list (cons 1 end))))
            (setq pieces (emacs-redisplay--text-pieces runs 1))
            (put-text-property 8 12 'face 'bold)
            (should (emacs-redisplay--text-pieces-equal-p pieces 1))
            (put-text-property 20 21 'face 'bold)
            (should-not (emacs-redisplay--text-pieces-equal-p pieces 1))
            (should (equal (emacs-redisplay--hidden-overlay-ranges buffer 1 end)
                           '((6 . 18))))
            (overlay-put (make-overlay 10 20) 'invisible t)
            (should-not (emacs-redisplay--hidden-overlay-ranges buffer 1 end)))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-fold-line-spans saved)))))

(ert-deftest gui-incremental/line-snapshot-after-an-insert-equals-a-new-one ()
  "Moving the snapshot past an inserted character must equal recording it again."
  (with-temp-buffer
    (insert "ab\n\ncd (e)\nlast")
    (put-text-property 5 7 'face 'bold)
    (let ((b (current-buffer)))
      (dotimes (i (point-max))
        (let* ((point (1+ i))
               (entries (emacs-redisplay--fold-line-spans b 1 (point-max) nil)))
          (goto-char point)
          (insert-and-inherit "x")
          (should (equal (emacs-redisplay--fold-line-spans b 1 (point-max) nil)
                         (emacs-redisplay--fold-line-spans-after-insert
                          entries b point nil)))
          (delete-region point (1+ point)))))))

(ert-deftest gui-incremental/typing-in-a-fontified-row-rebuilds-only-that-row ()
  "Typing on one line, then on another, must not lay the window out again."
  (let ((full 0)
        (original (symbol-function 'emacs-redisplay--redisplay-window-rebuild)))
    (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
               (lambda (&rest args) (setq full (1+ full)) (apply original args))))
      (gui-incremental--font-lock-rows '(("'sym" . "abc") ("end 1" . "xyz")) nil))
    ;; The first display, and the cursor's jump to each place.
    (should (<= full 3))))

(ert-deftest gui-incremental/another-window-keeps-its-own-line-number ()
  "Moving point in one window leaves `%l' of another on the same buffer alone."
  (dolist (gui '(nil t))
    (gui-incremental--world
     (let* ((b (generate-new-buffer "incremental-two-windows"))
            (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
            (emacs-redisplay-paint-mode-line-p t) (mark-active nil)
            (other nil)
            (lines (lambda (handle window)
                     (seq-filter
                      (lambda (text) (string-match-p "\\`LINE" text))
                      (mapcar (lambda (row) (or (and row (emacs-redisplay-glyph-row-text row)) ""))
                              (append (emacs-redisplay-glyph-matrix-rows
                                       (emacs-redisplay--get-matrix handle window))
                                      nil))))))
       (unwind-protect
           (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                      (lambda (&rest _) gui)))
             (set-buffer b)
             (dotimes (i 30) (insert (format "row %d\n" i)))
             (goto-char (point-min))
             (setq mode-line-format "LINE%l")
             (emacs-window-set-window-buffer w b)
             (emacs-window-set-window-point w (point))
             (setq other (emacs-window-split-window w))
             (emacs-window-set-window-buffer other b)
             (emacs-window-set-window-point other 1)
             (emacs-window-select-window w)
             (emacs-redisplay-redisplay-window h w)
             (emacs-redisplay-redisplay-window h other)
             (dolist (line '(3 5 4))
               (goto-char (point-min)) (forward-line (1- line))
               (emacs-window-set-window-point w (point))
               (emacs-redisplay-redisplay-window h w)
               (emacs-redisplay-redisplay-window h other)
               (should (string-match-p (format "\\`LINE%d *\\'" line)
                                       (or (car (funcall lines h w)) "none")))
               (should (string-match-p "\\`LINE1 *\\'"
                                       (or (car (funcall lines h other)) "none")))))
         (kill-buffer b))))))

;; Keys at the end of a folded heading, with Font Lock's timer between them.
(defun gui-incremental--folded-heading-rebuilds (body between)
  "Type at the end of a heading whose BODY is hidden behind an ellipsis.
Call BETWEEN before each repaint without a key.  Return the matrix builds of
each of three keys and repaints; every matrix must equal a fresh one."
  (gui-incremental--world
   (let* ((b (generate-new-buffer "incremental-folded-heading"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (original (symbol-function 'emacs-redisplay--redisplay-window-rebuild))
          (builds 0) (counts nil) (mark-active nil)
          (rows (lambda (handle)
                  (mapcar (lambda (row)
                            (mapcar (lambda (glyph)
                                      (and glyph
                                           (cons (emacs-redisplay-glyph-char glyph)
                                                 (emacs-redisplay-glyph-face glyph))))
                                    (append (emacs-redisplay-glyph-row-glyphs row) nil)))
                          (append (emacs-redisplay-glyph-matrix-rows
                                   (emacs-redisplay--get-matrix handle w))
                                  nil))))
          (paint (lambda ()
                   (setq builds 0)
                   (emacs-window-set-window-point w (point))
                   (emacs-redisplay-redisplay-window h w)
                   (push builds counts)
                   (let ((fresh (emacs-redisplay-init)))
                     (emacs-redisplay-redisplay-window fresh w)
                     (should (equal (funcall rows h) (funcall rows fresh))))
                   ;; One ellipsis, however many lines are hidden.
                   (should (= 3 (cl-count ?. (apply #'append (funcall rows h))
                                          :key #'car-safe))))))
     (unwind-protect
         (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                    (lambda (&rest args)
                      (setq builds (1+ builds)) (apply original args))))
           (set-buffer b)
           (insert "* one\n* two")
           (let ((from (point)))
             (insert "\n" body)
             ;; Org folds through an alias of `invisible'.
             (setq-local char-property-alias-alist '((invisible test-fold)))
             (put-text-property from (point) 'test-fold 'outline)
             (insert "\n* three\n* four\n")
             (setq buffer-invisibility-spec '((outline . t)) mode-line-format nil)
             (put-text-property (point-min) (point-max) 'fontified t)
             (goto-char from))
           (add-hook 'after-change-functions
                     (lambda (from to _length)
                       (with-silent-modifications
                         (put-text-property from to 'fontified nil)
                         (put-text-property from to 'fontified t)))
                     nil t)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (emacs-redisplay-redisplay-window h w)
           (dotimes (_ 3)
             (insert "x") (funcall paint)
             (with-silent-modifications (funcall between))
             (funcall paint)))
       (kill-buffer b))
     (nreverse counts))))

(ert-deftest gui-incremental/keys-before-an-ellipsis-do-not-rebuild-the-matrix ()
  "Clearing and setting `fontified' after a key leaves the matrix alone."
  (dolist (body (list "hidden body" (make-string 30000 ?b)))
    (should (equal '(0 0 0 0)
                   (nthcdr 2 (gui-incremental--folded-heading-rebuilds
                              body
                              (lambda ()
                                (put-text-property 1 8 'fontified nil)
                                (put-text-property 1 8 'fontified t))))))))

(ert-deftest gui-incremental/a-property-change-after-a-folded-key-is-shown ()
  "A display string set without a key, on any row, is painted."
  (dolist (body (list "hidden body" (make-string 30000 ?b)))
    (dolist (place '(3 9 end))
      (let ((shown "Y"))
        (should (equal '(1 1 1)
                       (let ((counts (gui-incremental--folded-heading-rebuilds
                                      body
                                      (lambda ()
                                        (setq shown (if (equal shown "Y") "Z" "Y"))
                                        (let ((at (if (eq place 'end) (- (point-max) 4)
                                                    place)))
                                          (put-text-property at (1+ at) 'display shown))))))
                         (list (nth 1 counts) (nth 3 counts) (nth 5 counts)))))))))

(defun gui-incremental--stub-fontified-rows (string fresh)
  "Type STRING on the middle line of a buffer with its own fontifier.
Typing `c' also changes a face on the first line, `e' one on the last.  Return
\(CHECKS . FACES): how often every other line was read, and the matrix faces."
  (gui-incremental--world
   (let* ((b (generate-new-buffer "incremental-stub-font-lock"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (original (symbol-function 'emacs-redisplay--edit-properties-confined-p))
          (checks 0) (mark-active nil) matrix)
     (unwind-protect
         (cl-letf (((symbol-function 'emacs-redisplay--edit-properties-confined-p)
                    (lambda (&rest args)
                      (setq checks (1+ checks)) (apply original args))))
           (set-buffer b)
           (insert "first line\nsecond\nmiddle line\nfourth\nlast line\n")
           (setq mode-line-format nil)
           (add-hook 'after-change-functions
                     (lambda (from to _length)
                       (with-silent-modifications
                         (put-text-property from to 'fontified nil)))
                     nil t)
           (setq-local fontification-functions
                       (list (lambda (start)
                               (with-silent-modifications
                                 (put-text-property
                                  start (or (text-property-any
                                             start (point-max) 'fontified t)
                                            (point-max))
                                  'fontified t)
                                 (put-text-property start (1+ start) 'face 'bold)
                                 (pcase (char-after start)
                                   (?c (put-text-property 2 4 'face 'italic))
                                   (?e (put-text-property
                                        (- (point-max) 5) (- (point-max) 3)
                                        'face 'underline)))))))
           (goto-char 21)
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w (point))
           (setq matrix (emacs-redisplay-redisplay-window h w))
           (dolist (char (append string nil))
             (insert char)
             (emacs-window-set-window-point w (point))
             (setq matrix (emacs-redisplay-redisplay-window h w)))
           (when fresh
             (setq matrix (emacs-redisplay-redisplay-window
                           (emacs-redisplay-init) w)))
           (cons checks
                 (mapcar (lambda (row)
                           (mapcar (lambda (glyph)
                                     (and glyph
                                          (cons (emacs-redisplay-glyph-char glyph)
                                                (emacs-redisplay-glyph-face glyph))))
                                   (append (emacs-redisplay-glyph-row-glyphs row) nil)))
                         (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/a-face-changed-on-another-line-while-typing-is-shown ()
  "The text kept around a typed row must not hide a change made elsewhere."
  (dolist (string '("abd" "abdc" "abde" "abdcab" "abdeabcab"))
    (ert-info ((format "typed %S" string))
      (should (equal (cdr (gui-incremental--stub-fontified-rows string t))
                     (cdr (gui-incremental--stub-fontified-rows string nil))))))
  (should-not (equal (cdr (gui-incremental--stub-fontified-rows "abdc" nil))
                     (cdr (gui-incremental--stub-fontified-rows "abda" nil))))
  ;; Further keys in the same row do not read the other lines one by one.
  (should (= (car (gui-incremental--stub-fontified-rows "abd" nil))
             (car (gui-incremental--stub-fontified-rows "abdabdabd" nil)))))

(ert-deftest gui-incremental/ellipsis-looks-like-the-text-before-it ()
  "The face comes from the character before the hidden text, as in GNU."
  (gui-incremental--world
   (with-temp-buffer
     (setq buffer-invisibility-spec '((f . t)))
     (insert (propertize "ab" 'face 'bold)
             (propertize "cd" 'face 'italic 'invisible 'f) "\nef"
             (propertize "gh" 'face 'italic 'invisible 'f) "\n")
     (let ((overlay (make-overlay 1 3)) faces)
       (overlay-put overlay 'face 'underline)
       (dolist (overlays (list nil (list overlay)))
         (push (mapcar #'emacs-redisplay-glyph-face
                       (cl-remove-if-not
                        (lambda (token)
                          (and (emacs-redisplay-glyph-p token)
                               (eql (emacs-redisplay-glyph-char token) ?.)))
                        (emacs-redisplay--display-tokens
                         (buffer-substring-no-properties 1 (point-max))
                         1 (current-buffer) overlays)))
               faces))
       (dolist (dots faces) (should (= 6 (length dots))))
       (let ((b-face (lambda (overlays)
                       (emacs-redisplay-glyph-face
                        (cl-find-if (lambda (token)
                                      (and (emacs-redisplay-glyph-p token)
                                           (eql (emacs-redisplay-glyph-char token) ?b)))
                                    (emacs-redisplay--display-tokens
                                     "ab" 1 (current-buffer) overlays))))))
         (should (equal (car (nth 1 faces)) (funcall b-face nil)))
         (should (equal (car (nth 0 faces)) (funcall b-face (list overlay))))
         (should-not (equal (car (nth 0 faces)) (car (nth 1 faces)))))
       (should-not (nth 3 (nth 1 faces)))))))

(ert-deftest gui-incremental/newline-count-of-short-ranges ()
  "Ranges of zero or one character are counted without a search."
  (with-temp-buffer
    (insert "a\n\nbc\n")
    (goto-char 3)
    (dolist (start (number-sequence 1 (point-max)))
      (dolist (end (number-sequence start (point-max)))
        (should (= (emacs-redisplay--ml-count-newlines start end)
                   (cl-count ?\n (buffer-substring start end))))))
    (should (= (point) 3))))

(ert-deftest gui-incremental/mode-line-cache-values-notice-every-change ()
  "The in-place comparison must agree with comparing freshly built keys."
  (with-temp-buffer
    (let ((symbols '(gui-incremental--ml-a gui-incremental--ml-b)))
      (dolist (case '(("x" "x") ("x" "y") (nil nil) (nil "x") (sym sym)
                      ((a "b") (a "b")) ((a "b") (a "c")) ((a) nil)))
        (defvar gui-incremental--ml-a) (defvar gui-incremental--ml-b)
        (let* ((gui-incremental--ml-a "same") (gui-incremental--ml-b (car case))
               (build (lambda ()
                        (mapcar (lambda (symbol)
                                  (cons symbol (emacs-redisplay--ml-cache-value-key
                                                (symbol-value symbol))))
                                symbols)))
               (entries (funcall build)))
          (setq gui-incremental--ml-b (cadr case))
          (ert-info ((format "%S" case))
            (should (eq (equal entries (funcall build))
                        (and (emacs-redisplay--ml-cache-values-current-p
                              entries symbols (current-buffer))
                             t)))))))))

(ert-deftest gui-incremental/typed-row-reuses-glyphs-under-an-empty-display-table ()
  "Only a display table that remaps ASCII may stop the reuse of old glyphs."
  (require 'disp-table)
  (let ((empty (make-display-table)) (remapping (make-display-table)))
    (aset remapping ?b (vector ?B))
    (let ((reused (gui-incremental--typed-rows t 8 empty)))
      (should (= 2 (car reused)))
      (should (equal (cdr (gui-incremental--typed-rows nil 8 empty)) (cdr reused))))
    (should (= 0 (car (gui-incremental--typed-rows t 8 remapping))))))

(ert-deftest gui-incremental/cursor-in-a-typed-row-matches-a-full-scan ()
  "Every point of a row updated by typing must map to the scanned column."
  (gui-incremental--check-typed-row-cursor nil))

(ert-deftest gui-incremental/cursor-in-a-typed-folded-row-matches-a-full-scan ()
  "A point in the hidden end of a row must not map past the row's glyphs."
  (gui-incremental--check-typed-row-cursor t))

(ert-deftest gui-incremental/line-number-field-differs-only-across-a-newline ()
  "The %l field need not be computed for two points on one line."
  (gui-incremental--world
   (let ((b (generate-new-buffer " *incremental-line-field*"))
         (w (emacs-window-selected-window)))
     (unwind-protect
         (progn
           (set-buffer b)
           (insert "alpha\nbeta\ngamma\n")
           (emacs-window-set-window-buffer w b)
           (dolist (case '(("L%l" 2 4 t) ("L%l" 7 11 t) ("L%l" 4 8 nil)
                           ("L%l" 8 4 nil) ("L%l" 6 7 nil) ("L%l" 1 18 nil)
                           ("C%c" 2 4 nil) ("L%l C%c" 2 4 nil) ("%p" 4 8 t)))
             (setq mode-line-format (car case))
             (ert-info ((format "%S" case))
               (should (eq (nth 3 case)
                           (and (emacs-redisplay--mode-line-point-values-equal-p
                                 w b (nth 1 case) (nth 2 case) 80)
                                t))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/face-spans-reuse-with-shift-and-invalidate-on-change ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-faces*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert "alpha\nbeta\ngamma\n")
             (put-text-property 7 11 'face '(:underline t))
             (setq mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
             (goto-char 1))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 1)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (rows (emacs-redisplay-glyph-matrix-rows m))
                  (beta (emacs-redisplay-glyph-row-glyphs (aref rows 1)))
                  (glyph (aref beta 0)))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face glyph))))
             (with-current-buffer b (insert "X"))
             (emacs-window-set-window-point w 2)
             (emacs-redisplay-redisplay-window h w)
             (should (eq beta (emacs-redisplay-glyph-row-glyphs (aref rows 1))))
             (should (eq glyph (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))
             (should (= 8 (emacs-redisplay--effective-buf-pos (aref rows 1) (aref beta 0))))
             (with-current-buffer b (remove-text-properties 8 12 '(face nil)))
             (emacs-redisplay-redisplay-window h w)
             (should-not (eq glyph (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))
             (should-not (cdr (assq :underline
                                   (emacs-redisplay-glyph-realized-face
                                    (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/region-movement-invalidates-shared-glyphs ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-region*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (emacs-redisplay-defface 'region '(:underline t))
           (with-current-buffer b
             (insert "alpha\nbeta\n")
             (setq mode-line-format nil transient-mark-mode t)
             (set-mark 1) (goto-char 4) (setq mark-active t))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 4)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (row (aref (emacs-redisplay-glyph-matrix-rows m) 0)))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face
                                           (aref (emacs-redisplay-glyph-row-glyphs row) 2)))))
             (with-current-buffer b (goto-char 2) (setq mark-active t))
             (emacs-window-set-window-point w 2)
             (emacs-redisplay-redisplay-window h w)
             (should-not (cdr (assq :underline (emacs-redisplay-glyph-realized-face
                                               (aref (emacs-redisplay-glyph-row-glyphs row) 2)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/cached-propertized-mode-line-keeps-base-face ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-mode*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t))
     (unwind-protect
         (progn
           (emacs-redisplay-defface 'mode-line '(:inverse-video t))
           (emacs-redisplay-defface 'header-line '(:underline t))
           (emacs-redisplay-defface 'bold '(:weight bold))
           (with-current-buffer b
             (setq mode-line-format '((:propertize "mode" face bold))
                   header-line-format '((:propertize "head" face bold))))
           (emacs-window-set-window-buffer w b)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (rows (emacs-redisplay-glyph-matrix-rows m))
                  (mode (aref (emacs-redisplay-glyph-row-glyphs
                               (aref rows (1- (length rows)))) 0))
                  (header (aref (emacs-redisplay-glyph-row-glyphs (aref rows 0)) 0)))
             (should (eq (plist-get (emacs-redisplay-glyph-face mode) :weight) 'bold))
             (should (eq (plist-get (emacs-redisplay-glyph-face header) :weight) 'bold))
             (should (cdr (assq :reverse (emacs-redisplay-glyph-realized-face mode))))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face header))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/tty-mode-line-custom-format-has-no-unbound-cache ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "tty-mode"))
          (w (emacs-window-selected-window)))
     (emacs-window-set-window-buffer w b)
     (emacs-buffer-set-buffer-local-value 'mode-line-format b '(" " "%b" " custom"))
     (should (equal " tty-mode custom"
                    (mapconcat #'car (emacs-redisplay-mode-line-spans w 80 1) ""))))))

(ert-deftest gui-incremental/dynamic-mode-line-evaluates-on-input-changes ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-eval*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t) (calls 0))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert "first\n")
             (setq mode-line-format '((:eval (gui-incremental--eval-mode-line)))))
           (emacs-window-set-window-buffer w b)
           (cl-letf (((symbol-function 'gui-incremental--eval-mode-line)
                      (lambda () (setq calls (1+ calls))
                        (format "end=%d" emacs-redisplay--mode-line-end))))
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 1))
             (with-current-buffer b (goto-char (point-max)) (insert "x"))
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 2))
             ;; Unchanged inputs reuse the prior dynamic format; explicit
             ;; invalidation or another input change evaluates it again.
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 2))
             (let* ((m (emacs-redisplay-glyph-matrix h w))
                    (row (aref (emacs-redisplay-glyph-matrix-rows m)
                               (1- (emacs-redisplay-glyph-matrix-height m)))))
               (should (string-prefix-p "end=8" (emacs-redisplay-glyph-row-text row))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/mode-line-literal-runs-preserve-faces-and-escapes ()
  (let* ((buffer (nelisp-ec-generate-new-buffer "literal-mode-line"))
         (text (concat (propertize "abc" 'face 'bold) "def%%!%"))
         (spans (emacs-redisplay--ml-string text buffer 'mode-line 80 nil)))
    (should (equal "abcdef%!%" (mapconcat #'car spans "")))
    (should (equal '(bold mode-line) (cdar spans)))
    (should (equal "abc" (caar spans)))
    (should (equal "def%%!%"
                   (mapconcat #'car (emacs-redisplay--ml-string
                                    "def%%!%" buffer 'mode-line 80 t) "")))))

(ert-deftest gui-incremental/lazy-hit-map-follows-an-edit-before-query ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "lazy-hits"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "alpha\nbeta\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0) nil nil nil (make-vector 4 nil)))
          (nelisp-gui-frontend--renderer r)
          (nelisp-gui-pango--cells nil) (nelisp-gui-pango--cells-dirty t)
          (nelisp-gui-pango-force-paint t) (mark-active nil))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
               ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
               ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango-row) (lambda (&rest _) nil)))
       (nelisp-gui-pango-paint r h)
       (should (= 7 (nth 1 (cl-find "b" (nelisp-gui-pango-provider :cells)
                                   :key (lambda (cell) (nth 8 cell)) :test #'equal))))
       (nelisp-ec-goto-char 1) (nelisp-ec-insert "X")
       (emacs-window-set-window-point w 2)
       (nelisp-gui-pango-paint r h)
       (should nelisp-gui-pango--cells-dirty)
       (should (= 8 (nth 1 (cl-find "b" (nelisp-gui-pango-provider :cells)
                                   :key (lambda (cell) (nth 8 cell)) :test #'equal))))
       (should-not nelisp-gui-pango--cells-dirty)))))

(ert-deftest gui-incremental/mode-line-parse-cache-keeps-dynamic-values-and-mutations ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "parse-cache"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "abc"))
          (emacs-redisplay--ml-plain-cache nil) (text (copy-sequence "%b %c%")))
     (should (equal "parse-cache 3%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (nelisp-ec-goto-char 1)
     (should (equal "parse-cache 0%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (aset text 1 ?l)
     (should (equal "1 0%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (put-text-property 0 2 'face 'bold text)
     (should (equal '(bold mode-line)
                    (cdar (emacs-redisplay--ml-string text b 'mode-line 80 nil)))))))

(require 'nelisp-gui-frontend)

(ert-deftest g4-adapters/nested-insertion-retains-outer-event ()
  (let ((nelisp-gui-frontend--self-insert-event ?z) seen)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--pure-buffer-p) (lambda () t))
              ((symbol-function 'nelisp-gui-frontend--point) (lambda () 1))
              ((symbol-function 'emacs-edit-self-insert-direct)
               (lambda (event)
                 (when (= event ?a) (nelisp-gui-frontend--run-self-insert ?b nil))
                 (push event seen))))
      (nelisp-gui-frontend--run-self-insert ?a nil)
      (should (equal seen '(97 98)))
      (should (= nelisp-gui-frontend--self-insert-event ?z)))))

(defun gui-incremental--reference-row-hash (row-vec)
  "Return a stable hash for ROW-VEC (vector of glyphs).
The hash mixes char + the *realized* face alist (Phase 3.B.1) so a
text-property face change that resolves to a different SGR triggers
diff redraw even if the raw spec stayed identical (= e.g. registry
mutation under the same face name)."
  (let ((h 0)
        (i 0)
        (len (length row-vec)))
    (while (< i len)
      (let* ((g (aref row-vec i))
             (c (if g (emacs-redisplay-glyph-char g) 0))
             (f (if g (or (emacs-redisplay-glyph-realized-face g)
                          (emacs-redisplay-glyph-face g))
                  nil)))
        ;; Mix char + sxhash of face into a 32-bit mask.
        (setq h (logand #x3FFFFFFF
                        (+ (* h 31)
                           (logxor c (sxhash-equal f))))))
      (setq i (1+ i)))
    h))


(ert-deftest gui-incremental/empty-padding-keeps-the-original-row-hash ()
  (let ((emacs-redisplay--nil-padding-cache nil))
    (dolist (width '(1 12 80 132))
      (dotimes (used (1+ width))
        (let ((vec (make-vector width nil)))
          (dotimes (i used)
            (aset vec i (emacs-redisplay--make-glyph
                         :char (+ 32 (% i 90)) :width 1
                         :face (and (= (% i 3) 0) 'mode-line)
                         :realized-face (and (= (% i 5) 0) '((:bold . t))))))
          (should (= (gui-incremental--reference-row-hash vec)
                     (emacs-redisplay--row-hash vec used))))))))

(ert-deftest gui-incremental/service-retains-real-timers-and-skips-empty-lists ()
  (let ((timer-list nil) (timer-idle-list nil)
        (nelisp-gui-frontend--paint-needed nil) calls)
    (cl-letf (((symbol-function 'emacs-process-dispatch-pending) (lambda () nil))
              ((symbol-function 'emacs-timer-run-pending)
               (lambda () (push 'regular calls) 1))
              ((symbol-function 'emacs-timer-idle-seconds) (lambda () 0))
              ((symbol-function 'emacs-timer-run-idle)
               (lambda (_) (push 'idle calls) 1)))
      (nelisp-gui-frontend--service)
      (should-not calls)
      (setq timer-list '(timer) timer-idle-list '(idle-timer))
      (nelisp-gui-frontend--service)
      (should (equal calls '(idle regular)))
      (should nelisp-gui-frontend--paint-needed))))

(ert-deftest gui-incremental/pango-scratch-owners-reuse-grow-and-close ()
  (let ((r (vector 0 0 0 0 nil 80 25 nil nil nil nil (make-vector 4 nil) nil nil))
        (next 100) allocated released text-addresses
        (bytes (make-hash-table :test 'equal)))
    (cl-letf (((symbol-function 'nl-ffi-memory-allocate)
               (lambda (size)
                 (setq next (+ next 100)) (push next allocated)
                 (vector 'nl-ffi-memory-owner next size size)))
              ((symbol-function 'nl-ffi-memory-address) (lambda (owner) (aref owner 1)))
              ((symbol-function 'nl-ffi-memory-release)
               (lambda (owner) (push (aref owner 1) released)))
              ((symbol-function 'ptr-write-bytes)
               (lambda (p raw)
                 (dotimes (i (length raw))
                   (puthash (cons p i) (aref raw i) bytes))
                 (length raw)))
              ((symbol-function 'ptr-write-u8)
               (lambda (p offset value) (puthash (cons p offset) value bytes)))
              ((symbol-function 'nl-ffi-libffi-u32)
               (lambda (_p offset) (if (= offset 0) 7 11)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest args)
                 (when (equal name "pango_layout_set_text")
                   (push (nth 1 args) text-addresses)) 0)))
      (nelisp-gui-pango--text 42 "a" r)
      (nelisp-gui-pango--text 42 "日本" r)
      (should (equal text-addresses '(200 200)))
      (should (= 0 (gethash '(200 . 6) bytes)))
      (nelisp-gui-pango--text 42 (make-string 300 ?x) r)
      (should (equal released '(200)))
      (should (= 300 (car text-addresses)))
      (should (= 0 (gethash '(300 . 300) bytes)))
      (should (equal (nelisp-gui-pango--size 42 r) '(7 . 11)))
      (should (equal (nelisp-gui-pango--size 42 r) '(7 . 11)))
      (should (= 3 (length allocated)))
      (nelisp-gui-pango-close r)
      (should (equal (sort released #'<) '(200 300 400)))
      (should-not (aref r 12)) (should-not (aref r 13)))))

(ert-deftest gui-incremental/pango-fontset-runs-use-utf8-byte-ranges ()
  ;; The rules are cached per frame; an earlier paint may have cached none.
  (cl-letf (((symbol-function 'emacs-cc-fontset-1--frame-rules)
             (lambda (&optional _) '(((#x3000 . #x9fff) . "IPAMincho")))))
    (clrhash nelisp-gui-pango--frame-fontset-rules-cache)
    (should (equal (nelisp-gui-pango--font-family-runs "A日あ漢x")
                   (list (vector "IPAMincho" 1 10)))))
  (cl-letf (((symbol-function 'emacs-cc-fontset-1--frame-rules)
             (lambda (&optional _) '((?日 . "IPAMincho")))))
    (clrhash nelisp-gui-pango--frame-fontset-rules-cache)
    (should (equal (nelisp-gui-pango--font-family-runs "日A日")
                   (list (vector "IPAMincho" 0 3)
                         (vector "IPAMincho" 4 7))))))

(ert-deftest gui-incremental/pango-fontset-attributes-own-their-ranges ()
  (let ((calls nil) (writes nil) (owner-released nil))
    (cl-letf (((symbol-function 'nl-ffi-memory-cstring)
               (lambda (family) (list 'owner family)))
              ((symbol-function 'nl-ffi-memory-address)
               (lambda (owner) (if (eq (car owner) 'owner) 50 0)))
              ((symbol-function 'nl-ffi-memory-release)
               (lambda (owner) (setq owner-released (eq (car owner) 'owner))))
              ((symbol-function 'ptr-write-u32)
               (lambda (pointer offset value)
                 (push (list pointer offset value) writes)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest args)
                 (push (cons name args) calls)
                 (cond ((equal name "pango_attr_list_new") 100)
                       ((equal name "pango_attr_family_new") 200)
                       (t 0)))))
      (nelisp-gui-pango--set-font-family-runs 300
                                              (list (vector "IPAMincho" 1 4)))
      (should owner-released)
      (should (equal (nreverse writes)
                     (let ((offset (if (> most-positive-fixnum 4294967295) 8 4)))
                       (list (list 200 offset 1)
                             (list 200 (+ offset 4) 4)))))
      (should (assoc "pango_layout_set_attributes" calls))
      (should (assoc "pango_attr_list_unref" calls)))))

(ert-deftest gui-incremental/os-wait-honors-outgoing-selection-deadline ()
  (let ((nelisp-gui-selection--sends nil))
    (cl-letf (((symbol-function 'emacs-process-wait-source-p) (lambda () nil))
              ((symbol-function 'emacs-timer-next-delay) (lambda (maximum) maximum)))
      (should (= (nelisp-gui-frontend--wait-ms) 1000.0))
      (let ((now (float-time)))
        (setq nelisp-gui-selection--sends
              (list (vector nil nil nil nil nil nil (+ now 2.0) (+ now 15.0))
                    (vector nil nil nil nil nil nil (+ now 0.5) (+ now 15.0)))))
      (let ((delay (nelisp-gui-frontend--wait-ms)))
        (should (<= delay 500.0))
        (should (> delay 400.0)))
      (should (= (nelisp-gui-selection-next-delay 0.05) 0.05))
      (aset (car nelisp-gui-selection--sends) 6 (- (float-time) 1.0))
      (should (= (nelisp-gui-frontend--wait-ms) 0.0)))))

(ert-deftest g4-scalar-cache/unsupported-signatures-remain-with-provider ()
  (dolist (signature '([:uint32 :pointer :pointer :pointer :pointer :pointer :pointer :pointer]
                       [:uint32 :pointer :pointer :pointer :pointer :double]
                       [:double :pointer] [:float :pointer] [:uint32 :float]
                       [(:struct :uint32) :pointer] [:uint32 :void]))
    (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
          (provider 0) (prepared 0) (direct 0)
          (args (make-list (1- (length signature)) 1)))
      (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
                 (lambda (&rest _) (setq provider (1+ provider)) 7))
                ((symbol-function 'nl-ffi-libffi-prepare)
                 (lambda (&rest _) (setq prepared (1+ prepared)) [0 42]))
                ((symbol-function 'ptr-call)
                 (lambda (&rest _) (setq direct (1+ direct)) 7))
                ((symbol-function 'ptr-call-typed)
                 (lambda (&rest _) (setq direct (1+ direct)) 7)))
        (should (= 7 (apply #'nelisp-gui-xcb-call "cache_test" signature args)))
        (should (= 7 (apply #'nelisp-gui-xcb-call "cache_test" signature args)))
        (should (= provider 2))
        (should (= prepared 0))
        (should (= direct 0))
        (should (= (hash-table-count nelisp-gui-xcb--calls) 0))))))

(ert-deftest g4-scalar-cache/supported-signature-caches-and-validates ()
  (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        (provider 0) (prepared 0) (direct 0))
    (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) (setq provider (1+ provider)) 7))
              ((symbol-function 'nl-ffi-libffi-prepare)
               (lambda (&rest _) (setq prepared (1+ prepared)) [0 42]))
              ((symbol-function 'ptr-call-typed)
               (lambda (address mask &rest args)
                 (should (= address 42)) (should (= mask 2))
                 (should (equal args '(1 2.0 3 4 5 6)))
                 (setq direct (1+ direct)) 7)))
      (dotimes (_ 2)
        (should (= 7 (nelisp-gui-xcb-call "cache_test"
                                        [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                        1 2 3 4 5 6))))
      (should (= provider 1)) (should (= prepared 1)) (should (= direct 1))
      (should-error (nelisp-gui-xcb-call "cache_test"
                                       [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                       1 2 3) :type 'nl-ffi-wrong-arity)
      (should-error (nelisp-gui-xcb-call "cache_test"
                                       [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                       "bad" 2 3 4 5 6) :type 'wrong-type-argument))))

(ert-deftest g4-scalar-cache/reuses-interned-symbol-per-name-object ()
  (let* ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
         (nelisp-gui-xcb--call-name-cache
          (make-hash-table :test 'eq :weakness 'key))
         (name (copy-sequence "cache_test"))
         (signature [:uint32 :pointer])
         (original-intern (symbol-function 'intern))
         (interns 0) (provider 0) (direct 0))
    (cl-letf (((symbol-function 'intern)
               (lambda (string &optional obarray)
                 (setq interns (1+ interns))
                 (if obarray
                     (funcall original-intern string obarray)
                   (funcall original-intern string))))
              ((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) (setq provider (1+ provider)) 7))
              ((symbol-function 'nl-ffi-libffi-prepare)
               (lambda (&rest _) [0 42]))
              ((symbol-function 'ptr-call)
               (lambda (&rest _) (setq direct (1+ direct)) 7)))
      (should (= 7 (nelisp-gui-xcb-call name signature 1)))
      (should (= 7 (nelisp-gui-xcb-call name signature 1)))
      (should (= 1 interns))
      ;; A mutable name must stop using the old symbol when its contents change.
      (aset name 0 ?C)
      (should (= 7 (nelisp-gui-xcb-call name signature 1)))
      (should (= 2 interns))
      (should (= 2 provider))
      (should (= 1 direct)))))

(ert-deftest g4-scalar-cache/integer-only-fast-path-still-validates ()
  (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        (nelisp-gui-xcb--call-name-cache
         (make-hash-table :test 'eq :weakness 'key))
        (direct-args nil))
    (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) 7))
              ((symbol-function 'nl-ffi-libffi-prepare)
               (lambda (&rest _) [0 42]))
              ((symbol-function 'ptr-call)
               (lambda (&rest args) (setq direct-args args) 7)))
      (should (= 7 (nelisp-gui-xcb-call "integer_only" [:uint32 :pointer] 5)))
      (should (= 7 (nelisp-gui-xcb-call "integer_only" [:uint32 :pointer] 5)))
      (should (equal direct-args '(42 5 0 0 0 0 0)))
      (should-error (nelisp-gui-xcb-call "integer_only" [:uint32 :pointer] "bad")
                    :type 'wrong-type-argument)
      (should-error (nelisp-gui-xcb-call "integer_only" [:uint32 :pointer])
                    :type 'nl-ffi-wrong-arity))))

(ert-deftest g4-scalar-cache/mutated-signature-rechecks-provider ()
  (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        (signature (vector :uint32 :pointer)) (provider 0) (direct 0))
    (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) (setq provider (1+ provider)) 7))
              ((symbol-function 'nl-ffi-libffi-prepare) (lambda (&rest _) [0 42]))
              ((symbol-function 'ptr-call) (lambda (&rest _) (setq direct (1+ direct)) 7)))
      (should (= 7 (nelisp-gui-xcb-call "cache_test" signature 1)))
      (aset signature 0 :double)
      (should (= 7 (nelisp-gui-xcb-call "cache_test" signature 1)))
      (should (= provider 2)) (should (= direct 0)))))

(ert-deftest gui-incremental/ltr-paragraph-direction-skips-gnu-scan ()
  (with-temp-buffer
    (insert "ASCII 日本語の文章\n次の行も左から右")
    (let ((emacs-redisplay--visible-rtl-strong-p nil))
      (cl-letf (((symbol-function 'current-bidi-paragraph-direction)
                 (lambda (&rest _) (ert-fail "LTR redisplay scanned bidi paragraphs"))))
        (should (eq 'left-to-right
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) (point-min) (buffer-string))))))))

(ert-deftest gui-incremental/rtl-direction-caches-by-paragraph-and-tick ()
  (with-temp-buffer
    (insert "paragraph line one\nparagraph line two\n\nnext paragraph")
    (let ((emacs-redisplay--visible-rtl-strong-p t)
          (calls 0))
      (cl-letf (((symbol-function 'current-bidi-paragraph-direction)
                 (lambda (&rest _) (setq calls (1+ calls)) 'right-to-left)))
        (should (eq 'right-to-left
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) 2 "paragraph line one")))
        (should (eq 'right-to-left
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) 24 "paragraph line two")))
        (should (= calls 1))
        (goto-char (point-max))
        (insert "x")
        (emacs-redisplay--pixel-buffer-paragraph-direction
         (current-buffer) 2 "paragraph line one")
        (should (= calls 2))))))

(ert-deftest gui-incremental/unchanged-rendered-mode-line-reuses-spans ()
  (with-temp-buffer
    (insert "stable")
    (set-buffer-modified-p nil)
    (setq-local mode-line-format (default-value 'mode-line-format))
    (setq-local header-line-format nil)
    (let ((noninteractive nil)
          (format-calls 0)
          first second)
      (cl-letf (((symbol-function 'format-mode-line)
                 (lambda (&rest _)
                   (setq format-calls (1+ format-calls))
                   "stable")))
        (setq first (emacs-redisplay--snapshot-line-spans
                     nil (current-buffer) 80))
        (let ((calls-after-first format-calls))
          (setq second (emacs-redisplay--snapshot-line-spans
                        nil (current-buffer) 80 first))
          (should (= format-calls calls-after-first)))
        (should (eq (car first) (car second)))
        (should (eq (cadr first) (cadr second)))
        (set-buffer-modified-p t)
        (let ((third (emacs-redisplay--snapshot-line-spans
                      nil (current-buffer) 80 second)))
          (should-not (eq (car second) (car third))))))))


(ert-deftest gui-incremental/dynamic-mode-line-eval-uses-span-walker-once ()
  (with-temp-buffer
    (insert "xy")
    (setq-local mode-line-format '("R26 " (:eval (number-to-string (point)))))
    (setq-local header-line-format nil)
    (goto-char (point-min))
    (let ((noninteractive nil)
          (eval-calls 0)
          first second)
      (cl-letf (((symbol-function 'format-mode-line)
                 (lambda (&rest _)
                   (ert-fail "Dynamic mode-line called format-mode-line")))
                ((symbol-function 'emacs-redisplay--ml-eval-form)
                 (lambda (form buffer)
                   (setq eval-calls (1+ eval-calls))
                   (with-current-buffer buffer
                     (eval form t)))))
        (setq first (emacs-redisplay--snapshot-line-spans
                     nil (current-buffer) 80))
        (goto-char (point-max))
        (setq second (emacs-redisplay--snapshot-line-spans
                      nil (current-buffer) 80 first)))
      (should (= eval-calls 2))
      (should (equal "R26 1" (nth 2 first)))
      (should (equal "R26 3" (nth 2 second))))))

(ert-deftest gui-incremental/eob-append-reuses-complete-source-rows ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r26-source-append*"))
          (window (emacs-window-selected-window))
          (emacs-redisplay--pixel-cell-width nil)
          (emacs-redisplay--pixel-truncation-glyph nil)
          (emacs-redisplay--pixel-row-capacity nil)
          (emacs-redisplay--pixel-truncation-width nil)
          (calls 0)
          (original (symbol-function 'emacs-redisplay--source-value)))
     (unwind-protect
         (progn
           (with-current-buffer buffer (insert "first line\nsecond line\n"))
           (emacs-window-set-window-buffer window buffer)
           (let ((text (with-current-buffer buffer (buffer-string)))
                 rows)
             (cl-letf (((symbol-function 'emacs-redisplay--source-value)
                        (lambda (&rest args)
                          (setq calls (1+ calls))
                          (apply original args))))
               (setq rows
                     (emacs-redisplay--source-entries
                      window text 1 (with-current-buffer buffer (point-max))
                      80 buffer nil))
               (should (= 3 (length rows)))
               (setq calls 0)
               (with-current-buffer buffer
                 (goto-char (point-max))
                 (insert "x"))
               (setq text (with-current-buffer buffer (buffer-string)))
               (setq rows
                     (emacs-redisplay--source-entries
                      window text 1 (with-current-buffer buffer (point-max))
                      80 buffer nil))
               (should (= 1 calls))
               (should (= 3 (length rows)))))
           (emacs-window-set-window-parameter
            window 'emacs-redisplay-source-cache nil))
       (kill-buffer buffer)))))


(ert-deftest gui-incremental/frontend-paint-uses-cached-environment-flags ()
  (let ((nelisp-gui-frontend--fixture-mode nil)
        (nelisp-gui-frontend--state-log nil)
        (nelisp-gui-frontend--timing nil)
        (nelisp-gui-frontend--latency-check nil)
        (nelisp-gui-frontend--profile nil)
        (nelisp-gui-frontend--xcb [nil 17])
        (nelisp-gui-frontend--logged-echo nil)
        (nelisp-gui-menu--popup nil)
        (window 'r26-test-window)
        (buffer (generate-new-buffer " *r26-paint*")))
    (unwind-protect
        (cl-letf (((symbol-function 'getenv)
                   (lambda (&rest _)
                     (ert-fail "GUI paint read the process environment")))
                  ((symbol-function 'nelisp-gui-frontend--update-title) #'ignore)
                  ((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&rest _) buffer))
                  ((symbol-function 'nelisp-ec-current-buffer) (lambda () nil))
                  ((symbol-function 'nelisp-gui-pango-paint) (lambda (&rest _) nil))
                  ((symbol-function 'emacs-redisplay-glyph-matrix)
                   (lambda (&rest _) nil))
                  ((symbol-function 'nelisp-gui-pango--redisplay-window-matrix)
                   (lambda (&rest _) nil))
                  ((symbol-function 'nelisp-gui-frontend--point) (lambda () 1))
                  ((symbol-function 'set-window-point) #'ignore)
                  ((symbol-function 'emacs-window-window-start)
                   (lambda (&rest _) 1)))
          (nelisp-gui-frontend--paint))
      (kill-buffer buffer))))


(ert-deftest gui-incremental/toolbar-items-cache-tracks-update-inputs ()
  (let ((selected-window (list 'selected-window))
        (selected-buffer nil)
        (active-maps (list (list 'map-a) (list 'map-b)))
        (tool-bar-map (list 'source-map))
        (tool-bar-mode t)
        (tool-bar-always-show-default nil)
        (tool-bar-max-label-size 14)
        (emacs-keymap-mutation-epoch 10)
        (nelisp-gui-toolbar--items-cache-context nil)
        (nelisp-gui-toolbar--items-cache nil)
        (calls 0)
        other-buffer)
    (with-temp-buffer
      (setq selected-buffer (current-buffer))
      (let ((window selected-window)
            (first nil)
            (second nil))
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (_window) selected-buffer))
                  ((symbol-function 'current-active-maps)
                   (lambda (&rest _) active-maps))
                  ((symbol-function 'nelisp-gui-toolbar--items-uncached)
                   (lambda () (setq calls (1+ calls))
                     (list (list :event 'item :label (format "%d" calls))))))
          (set-buffer-modified-p nil)
          (setq first (nelisp-gui-toolbar--items))
          ;; current-active-maps can return a new list each call; the map
          ;; objects themselves are unchanged, so this remains a cache hit.
          (setq active-maps (copy-sequence active-maps))
          (goto-char (point-max))
          (setq second (nelisp-gui-toolbar--items))
          (should (equal first second))
          (should (= calls 1))
          ;; The clean-to-modified transition updates Save, but later edits
          ;; in the already modified buffer do not rebuild the item list.
          (set-buffer-modified-p t)
          (setq second (nelisp-gui-toolbar--items))
          (should (= calls 2))
          (insert "x")
          (should (equal second (nelisp-gui-toolbar--items)))
          (should (= calls 2))
          ;; Saving flips the state back; Save must be recomputed again.
          (set-buffer-modified-p nil)
          (nelisp-gui-toolbar--items)
          (should (= calls 3))
          (set-buffer-modified-p t)
          (nelisp-gui-toolbar--items)
          (should (= calls 4))
          ;; A different active map and a keymap mutation each invalidate.
          (setq active-maps (list (list 'map-c)))
          (nelisp-gui-toolbar--items)
          (should (= calls 5))
          (setq emacs-keymap-mutation-epoch 11)
          (nelisp-gui-toolbar--items)
          (should (= calls 6))
          ;; Selected window/buffer identity are part of the key as well.
          (setq window (list 'other-window))
          (nelisp-gui-toolbar--items)
          (should (= calls 7))
          (setq other-buffer (generate-new-buffer " *toolbar-cache-other*"))
          (setq selected-buffer other-buffer)
          (nelisp-gui-toolbar--items)
          (should (= calls 8))
          (setq tool-bar-map (list 'other-source-map))
          (nelisp-gui-toolbar--items)
          (should (= calls 9)))))
    (when (buffer-live-p other-buffer) (kill-buffer other-buffer))))

(ert-deftest gui-incremental/toolbar-cached-items-reevaluate-enable ()
  "A cache hit must still re-evaluate :enable and :visible (GNU
parse_tool_bar_item), so Cut/Copy follow the region without a rebuild."
  (let ((nelisp-gui-toolbar--items-cache-context nil)
        (nelisp-gui-toolbar--items-cache nil)
        (calls 0)
        (region nil)
        (shown t))
    (cl-letf (((symbol-function 'nelisp-gui-toolbar--items-context)
               (lambda () (vector 'same)))
              ((symbol-function 'nelisp-gui-toolbar--items-context-equal-p)
               (lambda (a b) (and a b (equal a b))))
              ((symbol-function 'nelisp-gui-toolbar--items-uncached)
               (lambda ()
                 (setq calls (1+ calls))
                 (list (list :event 'cut :label "Cut"
                             :enable-p t
                             :enable-form (list 'funcall (lambda () region)))
                       (list :event 'sep :separator t)
                       (list :event 'paste :label "Paste")
                       (list :event 'extra :label "Extra"
                             :visible-p t
                             :visible-form (list 'funcall (lambda () shown)))))))
      (let ((items (nelisp-gui-toolbar--items)))
        (should (= calls 1))
        (should-not (plist-get (car items) :enabled))
        (should (plist-get (nth 2 items) :enabled))
        (should (= (length items) 4)))
      (setq region t shown nil)
      (let ((items (nelisp-gui-toolbar--items)))
        (should (= calls 1))
        (should (plist-get (car items) :enabled))
        (should (= (length items) 3))))))

(ert-deftest gui-incremental/keymap-mutation-epoch-advances-for-writers ()
  (let ((emacs-keymap-mutation-epoch 0)
        (map (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key map "a" 'command-a)
    (should (= emacs-keymap-mutation-epoch 1))
    (emacs-keymap-define-key-after map "b" 'command-b 'a)
    (should (= emacs-keymap-mutation-epoch 2))
    (emacs-keymap-set-keymap-parent map (emacs-keymap-make-sparse-keymap))
    (should (= emacs-keymap-mutation-epoch 3))
    ;; The public define-key bridge stores through
    ;; emacs-keymap-builtins--store-binding, which must advance it too.
    (require 'emacs-keymap-builtins)
    (emacs-keymap-builtins--define-key map [tool-probe] 'command-c)
    (should (> emacs-keymap-mutation-epoch 3))))

(ert-deftest gui-incremental/toolbar-image-lookup-avoids-redisplay-getenv ()
  (let ((nelisp-gui-toolbar--active-home "/fixture/nelisp-home")
        (reads 0)
        (image (list 'quote (list 'image :type 'xpm :file "missing.xpm"))))
    (cl-letf (((symbol-function 'getenv)
               (lambda (&rest _) (setq reads (1+ reads)) nil))
              ((symbol-function 'locate-file) (lambda (&rest _) nil))
              ((symbol-function 'file-exists-p) (lambda (&rest _) nil)))
      (nelisp-gui-toolbar--image-file image)
      (nelisp-gui-toolbar--image-file image)
      (should (= 0 reads)))))

(ert-deftest gui-incremental/recenter-reuses-row-content-by-input-key ()
  (let* ((glyph (emacs-redisplay--make-glyph :char ?x :buf-pos 10))
         (old-row (emacs-redisplay--make-glyph-row
                   :glyphs (vector glyph) :used 1 :hash 91
                   :start-pos 10 :end-pos 11))
         (key '(:source public-line-key 0))
         (states (emacs-redisplay--glyph-row-state-index
                  (vector old-row) (vector key)))
         (new-row (emacs-redisplay--make-glyph-row)))
    (emacs-redisplay--restore-glyph-row-state (gethash key states) new-row)
    (emacs-redisplay--shift-row-positions new-row 4 14 15)
    (should (eq glyph (aref (emacs-redisplay-glyph-row-glyphs new-row) 0)))
    (should (= 14 (emacs-redisplay-glyph-row-start-pos new-row)))
    (should (= 14 (emacs-redisplay--effective-buf-pos new-row glyph)))
    (should (= 15 (emacs-redisplay-glyph-row-end-pos new-row)))))

(ert-deftest gui-incremental/recenter-reuses-numbered-body-across-gutter-change ()
  (let* ((body (emacs-redisplay--make-glyph :char ?x :buf-pos 10))
         (old-prefix (emacs-redisplay--make-glyph
                      :char ?1 :face 'line-number :realized-face 'line-number
                      :synthetic t))
         (new-prefix (emacs-redisplay--make-glyph
                      :char ?2 :face 'line-number :realized-face 'line-number
                      :synthetic t))
         (old-row (emacs-redisplay--make-glyph-row
                   :glyphs (vector old-prefix body) :used 2 :hash 0
                   :start-pos 10 :end-pos 11 :direction 'left-to-right))
         (key '(:source public-line-key 0))
         (state (gethash key
                         (emacs-redisplay--glyph-row-state-index
                          (vector old-row) (vector key) t)))
         (new-row (emacs-redisplay--make-glyph-row))
         (entry (list (vector new-prefix body) 10 11 nil key 0 nil nil nil
                      1 3 10 nil))
         (body-hash nil))
    (emacs-redisplay--record-line-number-row-state old-row 1 2 10)
    (setq state (emacs-redisplay--glyph-row-state old-row t)
          body-hash (emacs-redisplay-glyph-row-number-body-hash old-row))
    (should (emacs-redisplay--restore-glyph-row-state-for-entry
             state new-row entry t))
    (should (eq body (aref (emacs-redisplay-glyph-row-glyphs new-row) 1)))
    (should (= ?2 (emacs-redisplay-glyph-char
                   (aref (emacs-redisplay-glyph-row-glyphs new-row) 0))))
    (should (= body-hash
               (emacs-redisplay-glyph-row-number-body-hash new-row)))
    (should (emacs-redisplay-glyph-row-number-only-dirty-p new-row))
    ;; Negative control: a different gutter width cannot preserve body columns.
    (should-not
     (emacs-redisplay--restore-glyph-row-state-for-entry
      state (emacs-redisplay--make-glyph-row)
      (append (list (vector new-prefix body) 10 11 nil key 0 nil nil nil
                    2 3 10 nil)) t))))

(ert-deftest gui-incremental/visible-eob-insert-keeps-window-start ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *visible-eob-insert*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (dotimes (_ 50) (insert "visible source row\n"))
             (setq-local mode-line-format '(:eval (number-to-string (point))))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window
                                          (with-current-buffer buffer
                                            (save-excursion
                                              (goto-char (point-max))
                                              (forward-line -20)
                                              (point))))
           (emacs-window-set-window-point window
                                          (with-current-buffer buffer (point-max)))
           (emacs-redisplay-redisplay-window handle window)
           (let ((start (emacs-window-start window)))
             (with-current-buffer buffer (goto-char (point-max)) (insert "x"))
             (emacs-window-set-window-point window
                                            (with-current-buffer buffer (point-max)))
             (emacs-redisplay-redisplay-window handle window)
             (should (= start (emacs-window-start window)))))
       (kill-buffer buffer)))))

(ert-deftest gui-incremental/default-line-height-uses-remapped-row-height ()
  (with-temp-buffer
    (setq-local face-remapping-alist '((default (:height 1.5))))
    (let ((metrics 0)
          (line-spacing 0))
      (cl-letf (((symbol-function 'emacs-frame-frame-char-height)
                 (lambda (&optional _frame) 18))
                ((symbol-function 'emacs-redisplay--pixel-face-metrics)
                 (lambda (face _buffer)
                   (setq metrics (1+ metrics))
                   (should (eq face 'default))
                   (list nil 22.5 27))))
        (should (= 27 (emacs-frame-pixels-default-line-height)))
        (should (= 1 metrics))))))

(defvar gui-incremental--format-eval-counter 0)

(ert-deftest gui-incremental/format-mode-line-evaluates-every-call ()
  "Public mode-line formatting evaluates every :eval form on each call."
  (let* ((buffer (generate-new-buffer " *gui-mode-line-freshness*"))
         (window (selected-window))
         (gui-incremental--format-eval-counter 0)
         (format '((:eval
                   (number-to-string
                    (cl-incf gui-incremental--format-eval-counter)))))
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&optional _window) buffer))
                  ((symbol-function 'emacs-window-window-frame)
                   (lambda (&optional _window) nil))
                  ((symbol-function 'emacs-window-window-parameter)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'format-mode-line)
                   (lambda (format &optional face win buf)
                     (emacs-redisplay-format-mode-line
                      format face (or win window) (or buf buffer)))))
          (let ((first (format-mode-line format nil window buffer))
                second)
            (setq second (format-mode-line format nil window buffer))
            (should (equal first "1"))
            (should (equal second "2"))
            (should-not (equal first second))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/trace-includes-numeric-paint-breakdown ()
  (let* ((path (make-temp-name
                (expand-file-name "redisplay-trace-" temporary-file-directory)))
         (record (list 'short nil nil 0 0 120.0 30.0 45.0 2.0 nil
                       0 0 0 0 nil 0 0 0 1.5 2.5 -1 3 nil nil
                       (list (list 0 1 1 '(1 23) 2.0 9))
                       23.0 24.0 25.0 26.0 27.0 28.0 29.0 30.0 24 1 2
                       0.0 0.0 0.0 0.0 0.0 0
                       [31.0 32.0 33.0]))
         (fields [1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0
                  12 13 800 600 15.0 16.0 17.0 18.0 19.0 20.0 21.0 22.0
                  23.0 24.0 0.0 2
                  ((number-batch-rejected . 1) (block-layout-error . 1))
                  28 29 30]))
    (unwind-protect
        (progn
          (while (< (length record) 45)
            (setq record (append record (list nil))))
          (setf (nth 44 record)
                '((cursor-check 0 0.0 0 0.0)
                  (cursor-numbers 0 0.0 0 0.0 11.5)
                  (cursor-empty 0 0.0 0 0.0 0.0)))
          (emacs-redisplay--trace-write path record 160.0 0 fields)
          (with-temp-buffer
            (insert-file-contents path)
            (should
             (search-forward
              "number_paint_ms=0.000 scene_ms=1.000 mode_eval_ms=1.500 mode_paint_ms=2.000 header_eval_ms=2.500 header_paint_ms=3.000 toolbar_ms=4.000 menu_bar_ms=5.000 fringes_ms=6.000 scrollbar_ms=7.000 echo_ms=8.000 text_rows_ms=9.000 text_rows_count=28 gutter_only_paints=29 fringe_paints=30 cursor_ms=10.000 flush_ms=11.000 upload_bytes=12 upload_rects=13 frame_width=800 frame_height=600 shape_row=-1 shape_code=3"
              nil t))
            (should
             (search-forward
              "mode_constructs=0:1:1:1.23:2.000 ml_fn=1.23/9 clear_ms=15.000 window_setup_ms=16.000 matrix_save_ms=17.000 damage_consume_ms=18.000 menu_ms=19.000 tooltip_ms=20.000 paint_other_ms=21.000 matrix_ms=22.000 fingerprint_ms=23.000 short_check_ms=24.000 cursor_check_ms=25.000 cursor_lines_ms=26.000 cursor_lookup_ms=27.000 cursor_hidden_ms=28.000 cursor_inputs_ms=29.000 cursor_spans_ms=30.000 cursor_guard_ms=0.000 cursor_refresh_ms=0.000 cursor_numbers_ms=0.000 cursor_update_ms=0.000 cursor_other_ms=0.000 gc_ms=0.000 gc_count=0 hi_site=24 hi_btick=1 hi_ctick=2"
              nil t))
            (should
             (search-forward
              "font_lookup_ms=31.000 face_realize_ms=32.000 overlay_string_ms=33.000 fallback_ms=23.000 shaping_ms=24.000"
              nil t))
            (should
             (re-search-forward
              "face_generation=[0-9]+ font_cache_entries=[0-9]+ font_cache_resets=[0-9]+ cursor_number_fast_fallbacks=2 cursor_number_fallback_reasons=block-layout-error:1,number-batch-rejected:1"
              nil t))
            (should (search-forward
                     "cursor_numbers_gc_count_start=0 cursor_numbers_gc_elapsed_start=0.000000 cursor_numbers_gc_count_end=0 cursor_numbers_gc_elapsed_end=0.000000 cursor_numbers_window_ms=11.500"
                     nil t))
            (should (search-forward
                     "cursor_empty_ms=0.000" nil t))
            (should (search-forward "rebuild_other_ms=43.000" nil t))
            (should (search-forward "frame_other_ms=31.000" nil t))
            (should-not (search-forward "cursor_window_samples=" nil t))))
      (when (file-exists-p path) (delete-file path)))))


(ert-deftest gui-incremental/trace-window-samples-are-numeric-fields ()
  (let ((fields
         (emacs-redisplay--trace-cursor-window-fields
          '((cursor-check 0 0.0 0 0.0)
            (cursor-numbers 0 0.0 0 0.0 11.5)
            (cursor-empty 0 0.0 0 0.0 0.0)))))
    (should (string-match-p "cursor_numbers_gc_count_start=0" fields))
    (should (string-match-p "cursor_numbers_gc_elapsed_end=0.000000" fields))
    (should (string-match-p "cursor_numbers_window_ms=11.500" fields))
    (should (string-match-p "cursor_empty_ms=0.000" fields))
    (should-not (string-match-p "[()]" fields))
    (should
     (cl-every
      (lambda (field)
        (string-match-p "\\`[a-z0-9_]+=\\-?[0-9]+\\(?:\\.[0-9]+\\)?\\'" field))
      (split-string fields " ")))
    ;; Negative control: the old aggregate list is rejected by the field rule.
    (should-not
     (string-match-p
      "\\`[a-z0-9_]+=\\-?[0-9]+\\(?:\\.[0-9]+\\)?\\'"
      "cursor_window_samples=((cursor-check 0 0.0))"))))

(ert-deftest gui-incremental/ascii-glyphs-skip-character-width-call ()
  (let ((width-calls 0)
        (emacs-redisplay--pixel-cell-width nil)
        (emacs-redisplay--glyph-run-state
         (vector 'default 'default nil nil nil)))
    (cl-letf (((symbol-function 'emacs-redisplay--char-width)
               (lambda (char)
                 (setq width-calls (1+ width-calls))
                 (if (= char #x4e00) 2 1))))
      (let ((ascii (emacs-redisplay--make-text-glyph ?a 1 'default nil nil nil)))
        (should (= 1 (emacs-redisplay-glyph-width ascii)))
        (should (= 0 width-calls)))
      (let ((wide (emacs-redisplay--make-text-glyph #x4e00 2 'default nil nil nil)))
        (should (= 2 (emacs-redisplay-glyph-width wide)))
        (should (= 1 width-calls))))))

(ert-deftest gui-incremental/ascii-font-metric-is-reused-per-glyph-run ()
  (let* ((calls 0)
         (emacs-redisplay--pixel-cell-width 8)
         (nelisp-gui-pango--default-monospace-p t)
         (emacs-redisplay--glyph-run-state
          (vector 'default 'default nil :unmeasured nil)))
    (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
               (lambda (&rest _args)
                 (setq calls (1+ calls))
                 (cons 8 "mono"))))
      (let ((first (emacs-redisplay--make-text-glyph ?a 1 'default nil nil nil))
            (second (emacs-redisplay--make-text-glyph ?b 2 'default nil nil nil))
            (wide (emacs-redisplay--make-text-glyph #x4e00 3 'default nil nil nil)))
        (should (= 2 calls))
        (should (= 8 (emacs-redisplay-glyph-pixel-advance first)))
        (should (= 8 (emacs-redisplay-glyph-pixel-advance second)))
        (should (equal "mono" (emacs-redisplay-glyph-pixel-family second)))
        (should (= 8 (emacs-redisplay-glyph-pixel-advance wide)))))))

(ert-deftest gui-incremental/pango-row-builds-run-text-without-glyph-strings ()
  (let* ((glyphs
          (vector (emacs-redisplay--make-glyph :char ?a :face 'default
                                               :width 1 :pixel-advance 8)
                  (emacs-redisplay--make-glyph :char ?b :face 'default
                                               :width 1 :pixel-advance 8)
                  (emacs-redisplay--make-glyph :char ?c :face 'default
                                               :width 1 :pixel-advance 8)))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used 3 :direction 'left-to-right))
         (texts nil)
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--region nil)
         (nelisp-gui-pango-cell-width 8))
    (cl-letf (((symbol-function 'nelisp-gui-pango-glyph-text)
               (lambda (_glyph) (error "per-glyph text string used")))
              ((symbol-function 'nelisp-gui-pango-run)
               (lambda (_renderer text &rest _args) (push text texts))))
      (nelisp-gui-pango-row 'renderer row 0 0 3))
    (should (equal '("abc") (nreverse texts)))))

(ert-deftest gui-incremental/pango-display-space-row-always-advances ()
  "Pango consumes cell-integral display glyphs instead of revisiting them."
  (let* ((nelisp-gui-pango-cell-width 9)
         (a (emacs-redisplay--make-glyph :char ?a))
         (b (emacs-redisplay--make-glyph :char ?b))
         (space (emacs-redisplay--make-glyph
                 :char ?\s :width 8 :display-spec '(space :align-to 10)
                 :pixel-advance 72))
         (c (emacs-redisplay--make-glyph :char ?c))
         (d (emacs-redisplay--make-glyph :char ?d))
         (glyphs (vector a b space nil nil nil nil nil nil nil c d))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 12))
         runs)
    (with-timeout (1 (ert-fail "Pango row did not consume an aligned display space"))
      (cl-letf (((symbol-function 'nelisp-gui-pango--pixel-truncation-marker-p)
                 (lambda (_glyph) nil))
                ((symbol-function 'nelisp-gui-pango-run)
                 (lambda (_renderer text _face left _top cells pixel-offset advance _family _size)
                   (push (list text left cells pixel-offset advance) runs))))
        (nelisp-gui-pango-row nil row 0 0 12)))
    (setq runs (nreverse runs))
    (should (equal '("ab" " " "cd") (mapcar #'car runs)))
    (should (equal '(0 8 18 72) (nthcdr 1 (nth 1 runs))))))

(defvar gui-incremental--mode-line-frame-eval-count 0)

(ert-deftest gui-incremental/cursor-up-redisplay-evaluates-mode-line-once-per-frame ()
  "A cursor-up matrix update and its paint reuse one :eval result."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-frame-eval*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (gui-incremental--mode-line-frame-eval-count 0)
          (emacs-redisplay-paint-mode-line-p t)
          branches)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "first\nsecond\nthird\nfourth\n")
             (setq-local mode-line-format
                         '(:eval
                           (number-to-string
                            (cl-incf gui-incremental--mode-line-frame-eval-count))))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point
            window (with-current-buffer buffer (point-max)))
           (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                      (lambda (_window) t)))
             ;; Establish the previous painted matrix, then count only the
             ;; cursor-up redisplay and the matching paint redisplay.
             (emacs-redisplay-redisplay-window handle window)
             (setq gui-incremental--mode-line-frame-eval-count 0)
             (with-current-buffer buffer
               (goto-char (point-max))
               (forward-line -1))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (let ((emacs-redisplay-window-branch-hook
                    (list (lambda (_window branch) (push branch branches)))))
               (emacs-redisplay-redisplay-window handle window)
               (should (= 1 gui-incremental--mode-line-frame-eval-count))
               (should (memq 'cursor branches))
               ;; Paint can refresh the window end between its cursor check
               ;; and matrix request. It still belongs to this same frame.
               (let ((end (emacs-window-window-parameter
                           window 'emacs-redisplay-window-end)))
                 (emacs-window-set-window-parameter
                  window 'emacs-redisplay-window-end (1+ (or end 1))))
               (emacs-redisplay-redisplay-window handle window)
               (should (= 1 gui-incremental--mode-line-frame-eval-count)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/font-lock-spanning-edit-matches-full-rebuild ()
  "Edits that extend a string's font-lock syntax keep following rows equal."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-font-lock-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 40
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (insert "(defun r43-sample ()\n  \"opening\n  middle\n  closing\"\n  (message \"tail\")\n")
             (dotimes (index 15)
               (insert (format "  (message \"row-%02d\")\n" index)))
             (emacs-lisp-mode)
             (font-lock-mode 1)
             (jit-lock-mode -1)
             (setq-local mode-line-format nil header-line-format nil)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "closing\"")
               (backward-char 1)
               (delete-char 1))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/org-folded-and-adjacent-edits-match-full-rebuild ()
  "Edits in a folded body and beside its heading agree with full layout."
  (require 'org)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-org-fold-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 40
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (insert "* Parent heading\n** Folded child heading\n")
             (dotimes (index 10)
               (insert (format "Hidden body row %02d.\n" index)))
             (insert "* Next heading\n")
             (org-mode)
             (org-show-all)
             (goto-char (point-min))
             (org-cycle)
             (goto-char (point-min))
             (setq-local mode-line-format nil header-line-format nil))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "Hidden body row 04")
               (backward-char (length "Hidden body row 04"))
               (insert "X"))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(hidden-insert incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "Parent heading")
               (insert "X"))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/window-start-and-end-edits-match-full-rebuild ()
  "Edits on viewport edges take the safe path and match a full layout."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-window-edge-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (dotimes (index 24)
               (insert (format "edge-%02d alpha beta\n" index)))
             (setq mode-line-format nil header-line-format nil
                   font-lock-mode t jit-lock-mode t)
             (buffer-enable-undo)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (insert "S"))
             (emacs-window-set-window-point window 2)
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(visible-insert rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (let ((edge (emacs-window-window-parameter
                          window 'emacs-redisplay-window-end)))
               (with-current-buffer buffer
                 (goto-char edge)
                 (insert "E"))
               (emacs-window-set-window-point window (1+ edge)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (eq (car branches) 'rebuild))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/frame-line-cache-uses-cursor-point ()
  "A cursor snapshot remains reusable after WINDOW's stored point catches up."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-cursor-point-cache*"))
          (window (emacs-window-selected-window))
          (emacs-redisplay--xcb-window-p t)
          (emacs-redisplay--frame-line-span-cache nil)
          (gui-incremental--mode-line-frame-eval-count 0))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "first line\nsecond line\n")
             (setq-local mode-line-format
                         '(:eval
                           (number-to-string
                            (cl-incf gui-incremental--mode-line-frame-eval-count)))))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((first (emacs-redisplay--snapshot-line-spans
                         window buffer 80 nil 8)))
             (should (= 1 gui-incremental--mode-line-frame-eval-count))
             (emacs-window-set-window-point window 8)
             (should
              (equal first (emacs-redisplay--snapshot-line-spans
                            window buffer 80)))
             (should (= 1 gui-incremental--mode-line-frame-eval-count))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defvar nelisp-gui-pango--mode-line-run nil)

(ert-deftest gui-incremental/pango-reuses-shaped-mode-line-run-across-frames ()
  "Full paints may clear row layouts without reshaping a stable mode run."
  (let* ((renderer (make-vector 15 nil))
         (nelisp-gui-pango--mode-line-run t)
         (nelisp-gui-pango-font "Default")
         (nelisp-gui-pango--default-font "Default")
         (nelisp-gui-pango--realized-font-size 12.0)
         (shape-count 0)
         (layout-count 0))
    (aset renderer 2 'base-layout)
    (aset renderer 3 'font-description)
    (aset renderer 11 (make-vector 4 nil))
    (aset renderer 14 (vector (make-hash-table :test #'equal) 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--font)
               (lambda (&rest _) 'font-description))
              ((symbol-function 'nelisp-gui-pango--text)
               (lambda (&rest _) (setq shape-count (1+ shape-count))))
              ((symbol-function 'nelisp-gui-pango--set-font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--families)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--size)
               (lambda (&rest _) '(12 . 24)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _args)
                 (pcase name
                   ("pango_layout_copy"
                    (setq layout-count (1+ layout-count))
                    (intern (format "r42-layout-%d" layout-count)))
                   ("pango_layout_get_unknown_glyphs_count" 0)
                   ("pango_layout_get_baseline" 12288)
                   ((or "pango_layout_set_font_description" "g_object_unref") nil)
                   (_ (ert-fail (format "unexpected Pango call: %s" name)))))))
      (nelisp-gui-pango--layout renderer "stable mode" nil 0 17)
      (should (= 1 shape-count))
      ;; The normal full-paint clear releases origin layouts. The independent
      ;; mode-line content cache must retain its own layout reference.
      (nelisp-gui-pango--clear-layouts renderer)
      (nelisp-gui-pango--layout renderer "stable mode" nil 24 0)
      (should (= 1 shape-count)))))

(ert-deftest gui-incremental/source-insert-rebuilds-only-the-changed-line ()
  "A safe single-character insert retokenizes its source line only."
  (gui-incremental--world
   (let ((buffer (generate-new-buffer " *redisplay-source-insert-cache*"))
         (window (emacs-window-selected-window))
         (build-lengths nil)
         (original-build (symbol-function 'emacs-redisplay--source-entries-build)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "alpha row\nbeta gamma delta\nthird row\nfourth row\nfifth row\n")
             (goto-char (+ (point-min) 17)))
           (emacs-window-set-window-buffer window buffer)
           (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                      (lambda (_buffer) t))
                     ((symbol-function 'emacs-redisplay--source-entries-build)
                      (lambda (window text start end width buffer overlays)
                        (push (length text) build-lengths)
                        (funcall original-build window text start end width buffer overlays))))
             (let* ((start 1)
                    (old-end (with-current-buffer buffer (point-max)))
                    (old-text (with-current-buffer buffer
                                (buffer-substring-no-properties start old-end)))
                    (old-rows (emacs-redisplay--source-entries
                               window old-text start old-end 8 buffer nil)))
               (setq build-lengths nil)
               (with-current-buffer buffer (insert "X"))
               (let* ((end (with-current-buffer buffer (point-max)))
                      (text (with-current-buffer buffer
                              (buffer-substring-no-properties start end)))
                      (incremental (emacs-redisplay--source-entries
                                    window text start end 8 buffer nil))
                      (incremental-lengths (nreverse build-lengths)))
                 (should old-rows)
                 (should (= (length incremental-lengths) 1))
                 (should (< (car incremental-lengths) (length text)))
                 (emacs-window-set-window-parameter
                  window 'emacs-redisplay-source-cache nil)
                 (let ((full (emacs-redisplay--source-entries
                              window text start end 8 buffer nil)))
                   (should (= (length incremental) (length full)))
                   (cl-loop for actual in incremental
                            for expected in full
                            for actual-delta = (or (nth 5 actual) 0)
                            do
                            (should
                             (equal (list (nth 1 actual) (nth 2 actual)
                                          (nth 3 actual) (nth 4 actual)
                                          (nth 6 actual) (nth 7 actual)
                                          (nth 8 actual))
                                    (list (nth 1 expected) (nth 2 expected)
                                          (nth 3 expected) (nth 4 expected)
                                          (nth 6 expected) (nth 7 expected)
                                          (nth 8 expected))))
                            (should
                             (equal
                              (emacs-redisplay--row-input-key
                               (car actual) (- (nth 1 actual) actual-delta))
                              (emacs-redisplay--row-input-key
                               (car expected) (nth 1 expected))))))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/mode-line-glyph-cache-reuses-spans ()
  "Repeated lines reuse the row, and changed runs reshape only their spans."
  (let ((emacs-redisplay--formatted-line-glyph-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--formatted-line-span-glyph-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--face-generation 10)
        (emacs-redisplay--line-face-generation 10)
        (calls 0))
    (let ((original (symbol-function 'emacs-redisplay--format-line-span-glyphs)))
      (cl-letf (((symbol-function 'emacs-redisplay--format-line-span-glyphs)
                 (lambda (&rest args)
                   (setq calls (1+ calls))
                   (apply original args))))
        (let* ((spans '(("prefix " . mode-line) ("10" . mode-line)
                        (" suffix" . mode-line)))
               (first (emacs-redisplay--cached-format-line-glyphs
                       "ignored" nil 80 'mode-line spans))
               (again (emacs-redisplay--cached-format-line-glyphs
                       "ignored" nil 80 'mode-line spans))
               (reference (emacs-redisplay--format-line-glyphs
                           "ignored" nil 80 'mode-line spans)))
          (should (= calls 3))
          (should (eq first again))
          (should
           (equal
            (mapcar (lambda (glyph)
                      (and glyph
                           (list (emacs-redisplay-glyph-char glyph)
                                 (emacs-redisplay-glyph-width glyph)
                                 (emacs-redisplay-glyph-face glyph)
                                 (emacs-redisplay-glyph-realized-face glyph)
                                 (emacs-redisplay-glyph-mouse-face glyph))))
                    (append first nil))
            (mapcar (lambda (glyph)
                      (and glyph
                           (list (emacs-redisplay-glyph-char glyph)
                                 (emacs-redisplay-glyph-width glyph)
                                 (emacs-redisplay-glyph-face glyph)
                                 (emacs-redisplay-glyph-realized-face glyph)
                                 (emacs-redisplay-glyph-mouse-face glyph))))
                    (append reference nil))))
          (let* ((changed '(("prefix " . mode-line) ("9" . mode-line)
                            (" suffix" . mode-line)))
                 (updated (emacs-redisplay--cached-format-line-glyphs
                           "ignored" nil 80 'mode-line changed))
                 (updated-again (emacs-redisplay--cached-format-line-glyphs
                                "ignored" nil 80 'mode-line changed)))
            (should (= calls 4))
            (should (eq updated updated-again))
            (should-not (eq first updated))
            (let ((emacs-redisplay--line-face-generation 11))
              (should-not
               (eq updated
                   (emacs-redisplay--cached-format-line-glyphs
                    "ignored" nil 80 'mode-line changed)))
              (should (= calls 7)))))))))

(defun gui-incremental--row-signatures (matrix)
  "Return row text, faces, and absolute source positions from MATRIX."
  (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
           collect
           (list (emacs-redisplay-glyph-row-text row)
                 (emacs-redisplay-glyph-row-start-pos row)
                 (emacs-redisplay-glyph-row-end-pos row)
                 (emacs-redisplay-glyph-row-continuation-p row)
                 (cl-loop for index below (emacs-redisplay-glyph-row-used row)
                          for glyph = (aref (emacs-redisplay-glyph-row-glyphs row)
                                            index)
                          collect
                          (and glyph
                               (list (emacs-redisplay-glyph-char glyph)
                                     (emacs-redisplay-glyph-realized-face glyph)
                                     (emacs-redisplay--effective-buf-pos row glyph)
                                     (emacs-redisplay-glyph-width glyph)
                                     (emacs-redisplay-glyph-display-spec glyph)))))))

(defun gui-incremental--force-full-equivalent (handle window buffer matrix)
  "Force a full rebuild and assert that MATRIX's visible rows are unchanged."
  (let ((incremental (gui-incremental--row-signatures matrix)))
    (emacs-redisplay-mark-window-dirty handle window)
    (emacs-window-set-window-parameter
     window 'emacs-redisplay-source-cache nil)
    (with-current-buffer buffer
      (setq emacs-redisplay--edit-region nil))
    (let ((full (emacs-redisplay-redisplay-window handle window)))
      (should (equal incremental (gui-incremental--row-signatures full)))
      full)))

(ert-deftest gui-incremental/edited-matrix-matches-forced-full-rebuild ()
  "Bounded edits preserve the same rows as an independent full rebuild."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-incremental-equivalence*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (dotimes (index 24)
               (insert (format "row-%02d alpha beta gamma\n" index)))
             (setq mode-line-format nil header-line-format nil
                   font-lock-mode t jit-lock-mode t)
             (buffer-enable-undo)
             (setq buffer-undo-list nil)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (let ((edit-position
                    (with-current-buffer buffer
                      (goto-char (point-min))
                      (forward-line 3)
                      (forward-char 4)
                      (point))))
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (insert "X"))
               (emacs-window-set-window-point window (1+ edit-position))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (delete-char 1))
               (emacs-window-set-window-point window edit-position)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               ;; Newline edits and a three-line paste change the visual row
               ;; count, so they must take the guarded full path and agree.
               (let ((newline-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 5)
                        (forward-char 6)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char newline-position)
                   (insert "\n"))
                 (emacs-window-set-window-point window (1+ newline-position))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char newline-position)
                   (delete-char 1))
                 (emacs-window-set-window-point window newline-position)
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (let ((paste-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 8)
                        (forward-char 4)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char paste-position)
                   (insert "three\nline\npaste"))
                 (emacs-window-set-window-point window (+ paste-position 16))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               ;; Undo is another ordinary bounded edit and must converge to
               ;; the same rows after a forced full layout.
               (let ((undo-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 11)
                        (forward-char 3)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (undo-boundary)
                   (goto-char undo-position)
                   (insert "U")
                   (undo-boundary))
                 (emacs-window-set-window-point window (1+ undo-position))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (undo-boundary)
                   (undo 1)
                   (undo-boundary))
                 (emacs-window-set-window-point window undo-position)
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               ;; Text display properties and overlay before-strings decorate
               ;; only the dirty source slice; their glyph rows still match a
               ;; fresh viewport layout.
               (emacs-window-set-window-start window 1)
               (emacs-window-set-window-point window 1)
               (emacs-redisplay-mark-window-dirty handle window)
               (setq branches nil
                     matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'rebuild))
               (let ((display-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 4)
                        (forward-char 4)
                        (point))))
                 (with-current-buffer buffer
                   (put-text-property display-position (1+ display-position)
                                      'display "D"))
                 (emacs-redisplay-mark-window-dirty handle window)
                 (setq branches nil
                       matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char (+ display-position 2))
                   (insert "Y"))
                 (emacs-window-set-window-point window (+ display-position 3))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (let* ((overlay-position
                       (with-current-buffer buffer
                         (goto-char (point-min))
                         (forward-line 6)
                         (forward-char 3)
                         (point)))
                      (overlay (make-overlay overlay-position
                                             (+ overlay-position 5) buffer)))
                 (overlay-put overlay 'before-string
                              (propertize "<" 'face 'bold))
                 (emacs-redisplay-mark-window-dirty handle window)
                 (setq branches nil
                       matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char (+ overlay-position 2))
                   (insert "Z"))
                 (emacs-window-set-window-point window (+ overlay-position 3))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r44-org-folded-row-aligned-edits-match-full-rebuild ()
  "Edits in, before, and after an Org row spanning hidden text stay equivalent."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r44-org-row-splice*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-paint-mode-line-p nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 32
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Context\n* Parent title\n** Folded target\n")
               (dotimes (index 12)
                 (insert (format "Hidden body row %02d.\n" index)))
               (insert "* After folded body\n")
               (dotimes (index 12)
                 (insert (format "* Tail %02d\n" index)))
               (let ((org-fold-core-style style))
                 (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil)
               (goto-char (point-min))
               (search-forward "** Folded target")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil)
               (goto-char (point-min)))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (body-start (with-current-buffer buffer
                                  (save-excursion
                                    (goto-char (point-min))
                                    (search-forward "Hidden body row 00")
                                    (match-beginning 0))))
                    (fold-row
                     (cl-find-if
                      (lambda (row)
                        (string-match-p "Folded target"
                                        (emacs-redisplay-glyph-row-text row)))
                      (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))
               (should (get-char-property body-start 'invisible buffer))
               (should fold-row)
               (should (> (emacs-redisplay-glyph-row-end-pos fold-row)
                          body-start))
               (let ((edit-position
                      (with-current-buffer buffer
                        (save-excursion
                          (goto-char (point-min))
                          (search-forward "Folded target")
                          (- (point) (length "target"))))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (undo-boundary)
                   (insert "X")
                   (undo-boundary))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(visible-insert incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (undo-boundary)
                   (undo 1)
                   (undo-boundary))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 ;; Deleting visible text in the folded heading must exercise
                 ;; the row-aligned incremental splice rather than IR:9.
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (delete-char 1))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (dolist (heading '("After folded body" "Parent title"))
                 (setq branches nil)
                 (let ((position
                        (with-current-buffer buffer
                          (save-excursion
                            (goto-char (point-min))
                            (search-forward heading)
                            (- (point) (length heading))))))
                   (with-current-buffer buffer
                     (goto-char position)
                     (insert "X"))
                   (emacs-window-set-window-point
                    window (with-current-buffer buffer (point)))
                   (setq matrix (emacs-redisplay-redisplay-window handle window))
                   (should (memq (car branches) '(incremental rebuild)))
                   (setq branches nil
                         matrix (gui-incremental--force-full-equivalent
                                 handle window buffer matrix))
                   (should (eq (car branches) 'rebuild))))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gui-incremental/r44-org-heading-end-newline-edits-and-undo-match-full-rebuild ()
  "Newline insertion, deletion, and undo at a folded heading end match full layout."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r44-org-newline-splice*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 32
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Parent\n** Folded target\n")
               (dotimes (index 8)
                 (insert (format "Hidden newline body %02d.\n" index)))
               (insert "* After\n* Tail one\n* Tail two\n* Tail three\n")
               (dotimes (index 20)
                 (insert (format "* Tail extra %02d\n" index)))
               (let ((org-fold-core-style style))
                 (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil
                           font-lock-mode nil jit-lock-mode nil)
               (goto-char (point-min))
               (search-forward "** Folded target")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil)
               (goto-char (point-min)))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (newline-position
                     (with-current-buffer buffer
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "Folded target")
                         (line-end-position)))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char newline-position)
                 (undo-boundary)
                 (insert "\n")
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char newline-position)
                 (undo-boundary)
                 (delete-char 1)
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (undo-boundary)
                 (undo 1)
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gui-incremental/r44-outline-overlay-ellipsis-row-matches-full-rebuild ()
  "Outline ellipsis rows and adjacent edits match a full layout."
  (require 'outline)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r44-outline-row-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 10)
           (with-current-buffer buffer
             (insert "* Intro\n* Parent\n* Folded outline\n")
             (dotimes (index 8)
               (insert (format "Hidden outline row %02d.\n" index)))
             (insert "* After outline\n* Tail one\n* Tail two\n* Tail three\n")
             (outline-mode)
             (setq-local outline-ellipsis "..."
                         buffer-invisibility-spec '((outline . t))
                         mode-line-format nil header-line-format nil)
             (let ((body-start (save-excursion
                                 (goto-char (point-min))
                                 (search-forward "Hidden outline row 00")
                                 (match-beginning 0))))
               (overlay-put (make-overlay body-start (point-max) buffer)
                            'invisible 'outline))
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (body-start
                   (with-current-buffer buffer
                     (save-excursion
                       (goto-char (point-min))
                       (search-forward "Hidden outline row 00")
                       (match-beginning 0))))
                  (row-texts
                   (mapcar #'emacs-redisplay-glyph-row-text
                           (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))
             (should (get-char-property body-start 'invisible buffer))
             (should (cl-some (lambda (text) (string-match-p "\\.\\.\\." text))
                              row-texts))
             (let ((edit-position
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "Folded outline")
                        (- (point) (length "outline"))))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (delete-char 1))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r44-wrapped-line-next-to-fold-matches-full-rebuild ()
  "A long wrapped line beside a fold keeps its source rows equivalent."
  (require 'org)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r44-wrapped-fold-row*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 80
                 (emacs-window-total-lines window) 12)
           (with-current-buffer buffer
             (insert "* Intro\n* Context\n"
                     (mapconcat #'identity
                                (make-list 3 "This long visible line wraps over multiple rows next to a fold")
                                " ")
                     "\n* Folded target\n")
             (dotimes (index 8)
               (insert (format "Hidden wrapped-fold body %02d.\n" index)))
             (insert "* After fold\n* Tail one\n* Tail two\n* Tail three\n")
             (let ((org-fold-core-style 'overlays))
               (org-mode))
             (org-show-all)
             (setq-local word-wrap t truncate-lines nil
                         mode-line-format nil header-line-format nil)
             (goto-char (point-min))
             (search-forward "* Folded target")
             (beginning-of-line)
             (org-cycle)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (rows (emacs-redisplay-glyph-matrix-rows matrix)))
             (should (cl-some #'emacs-redisplay-glyph-row-continuation-p
                              (append rows nil)))
             (let ((edit-position
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "long visible line")
                        (- (point) (length "visible"))))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (insert "X"))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r45-org-folded-heading-end-space-delete-undo-match-full ()
  "A plain space beside either Org fold style uses row alignment."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r45-org-heading-end*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-paint-mode-line-p nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 48
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Parent\n** Folded heading end\n")
               (dotimes (index 10)
                 (insert (format "Hidden heading body %02d.\n" index)))
               (insert "* Tail one\n* Tail two\n* Tail three\n")
               (let ((org-fold-core-style style)) (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil
                           font-lock-mode nil jit-lock-mode nil)
               (goto-char (point-min))
               (search-forward "** Folded heading end")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (edit-position
                     (with-current-buffer buffer
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "** Folded heading end")
                         (line-end-position)))))
               (with-current-buffer buffer
                 (should (= (char-before edit-position) ?d))
                 (should (eq (char-after edit-position) ?\n))
                 (undo-boundary)
                 (goto-char edit-position)
                 (insert " ")
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (with-current-buffer buffer
                 (goto-char (1+ edit-position))
                 (undo-boundary)
                 (delete-char -1)
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (with-current-buffer buffer
                 (undo-boundary)
                 (undo 1)
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gui-incremental/default-mode-line-line-number-updates-on-empty-row ()
  "Refresh the real default mode-line position when point enters a blank row."
  (gui-incremental--world
   (let* ((emacs-redisplay-paint-mode-line-p t)
          (buffer (generate-new-buffer " *default-mode-line-empty-row*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\nfour\nfive\n\nseven\n")
             (emacs-lisp-mode)
             (font-lock-mode 1)
             (font-lock-ensure)
             (setq-local line-number-mode t column-number-mode nil
                         header-line-format nil
                         display-line-numbers 'relative
                         display-line-numbers-current-absolute t)
             (goto-char 6))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point window 6)
           (let* ((before (emacs-redisplay-redisplay-window handle window))
                  (before-row
                   (aref (emacs-redisplay-glyph-matrix-rows before)
                         (1- (emacs-redisplay-glyph-matrix-height before)))))
             (should (string-match-p "All L2"
                                     (emacs-redisplay-glyph-row-text before-row)))
             (with-current-buffer buffer (goto-char 25))
             (emacs-window-set-window-point window 25)
             (let ((emacs-redisplay-window-branch-hook
                    (list (lambda (_window branch) (push branch branches)))))
               (let* ((after (emacs-redisplay-redisplay-window handle window))
                      (after-row
                       (aref (emacs-redisplay-glyph-matrix-rows after)
                             (1- (emacs-redisplay-glyph-matrix-height after)))))
                 (should (equal '(cursor) branches))
                 (should (string-match-p "All L6"
                                         (emacs-redisplay-glyph-row-text after-row)))
                 (should (aref (emacs-redisplay-glyph-matrix-dirty-set after)
                               (1- (emacs-redisplay-glyph-matrix-height after)))))))
           ;; Negative control: retaining the old spans reproduces the stale L2.
           (with-current-buffer buffer (goto-char 6))
           (emacs-window-set-window-point window 6)
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer (goto-char 25))
           (emacs-window-set-window-point window 25)
           (cl-letf (((symbol-function 'emacs-redisplay--cursor-only-line-spans)
                      (lambda (_window _buffer old-spans &rest _) old-spans)))
             (let* ((stale (emacs-redisplay-redisplay-window handle window))
                    (stale-row
                     (aref (emacs-redisplay-glyph-matrix-rows stale)
                           (1- (emacs-redisplay-glyph-matrix-height stale)))))
               (should (string-match-p "All L2"
                                       (emacs-redisplay-glyph-row-text stale-row)))
               (should-not (string-match-p "All L6"
                                           (emacs-redisplay-glyph-row-text stale-row))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/source-paragraph-direction-hint-skips-global-scan ()
  (let ((emacs-redisplay--source-paragraph-direction-hint 'left-to-right)
        (emacs-redisplay--pixel-truncation-glyph t)
        (emacs-redisplay-truncate-lines t))
    (cl-letf (((symbol-function 'emacs-redisplay--pixel-buffer-paragraph-direction)
               (lambda (&rest _)
                 (ert-fail "Paragraph direction should come from the hint"))))
      (should (eq 'left-to-right
                  (emacs-redisplay--source-paragraph-direction nil nil 1 "x"))))))

(ert-deftest gui-incremental/ascii-ltr-direction-hint-rejects-unsafe-edits ()
  (should (eq 'left-to-right
              (emacs-redisplay--incremental-ascii-ltr-hint
               ?x t nil nil '(left-to-right left-to-right))))
  (should-not (emacs-redisplay--incremental-ascii-ltr-hint
               ?x t nil nil '(left-to-right right-to-left)))
  (should-not (emacs-redisplay--incremental-ascii-ltr-hint
               ?x t t nil '(left-to-right)))
  (should-not (emacs-redisplay--incremental-ascii-ltr-hint
               ?x t nil t '(left-to-right)))
  (should-not (emacs-redisplay--incremental-ascii-ltr-hint
               #x05D0 t nil nil '(left-to-right)))
  (should-not (emacs-redisplay--incremental-ascii-ltr-hint
               ?x nil nil nil '(left-to-right))))


(ert-deftest gui-incremental/default-mode-line-change-dirties-row-on-equal-hash ()
  "Mode-line span changes must damage a clean row even if its hash agrees."
  (gui-incremental--world
   (let* ((emacs-redisplay-paint-mode-line-p t)
          (buffer (generate-new-buffer " *default-mode-line-damage*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "one\ntwo\nthree\nfour\nfive\n\nseven\n")
             (emacs-lisp-mode)
             (setq-local line-number-mode t column-number-mode nil
                         header-line-format nil
                         display-line-numbers 'relative
                         display-line-numbers-current-absolute t)
             (goto-char 6))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-point window 6)
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (height (emacs-redisplay-glyph-matrix-height matrix))
                  (row-index (1- height))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix) row-index))
                  (old-spans (aref (emacs-redisplay-glyph-matrix-fingerprint matrix) 23))
                  (new-spans
                   (emacs-redisplay--cursor-only-line-spans
                    window buffer old-spans (emacs-redisplay-glyph-matrix-width matrix)
                    6 25)))
             (should (string-match-p "All L2" (emacs-redisplay-glyph-row-text row)))
             (should-not (equal old-spans new-spans))
             ;; Isolate the exact missed-damage condition: the row is clean,
             ;; its rendered inputs change, and the hash implementation reports
             ;; equality for both old and new content.
             (aset (emacs-redisplay-glyph-matrix-dirty-set matrix) row-index nil)
             (setf (emacs-redisplay-glyph-row-hash row) 12345)
             (let ((fill-row (symbol-function 'emacs-redisplay--fill-row)))
               (cl-letf (((symbol-function 'emacs-redisplay--fill-row)
                          (lambda (&rest args)
                            (apply fill-row args)
                            (setf (emacs-redisplay-glyph-row-hash row) 12345))))
                 (emacs-redisplay--refresh-cursor-only-lines
                  matrix window buffer
                  (emacs-redisplay-glyph-matrix-width matrix) height new-spans)))
             (should (string-match-p "All L6" (emacs-redisplay-glyph-row-text row)))
             (should (aref (emacs-redisplay-glyph-matrix-dirty-set matrix)
                           row-index))))
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (emacs-redisplay-shutdown handle)))))

(ert-deftest gui-incremental/render-boundary-includes-row-properties ()
  "The tokenizer boundary includes text properties used by row construction."
  (dolist (property '(line-prefix wrap-prefix display-line-numbers-disable))
    (with-temp-buffer
      (insert "abcd")
      (put-text-property 2 3 property
                         (if (memq property '(line-prefix wrap-prefix)) ">" t))
      (should (= 2 (emacs-redisplay--next-render-boundary
                    1 (point-max) (current-buffer) nil))))))

(ert-deftest gui-incremental/render-boundary-includes-font-lock-face-alias ()
  "Font Lock's face alias remains a rendered-property boundary."
  (with-temp-buffer
    (insert "abcd")
    (put-text-property 2 3 'font-lock-face 'bold)
    (should (= 2 (emacs-redisplay--next-render-boundary
                  1 (point-max) (current-buffer) nil)))))

(ert-deftest gui-incremental/font-name-carries-the-fontconfig-foundry ()
  (let ((nelisp-gui-pango--foundry-cache nil))
    (cl-letf (((symbol-function 'emacs-font-ffi-fontconfig-match)
               (lambda (&rest _) '(:foundry "PfEd"))))
      (should (equal (concat "-PfEd-DejaVu Sans Mono-regular-normal-normal"
                             "-*-15-*-*-*-m-0-iso10646-1")
                     (nelisp-gui-pango--xlfd-name "DejaVu Sans Mono" 15 400 0))))))
