;;; canvas-image.el --- Unit checks of canvas images -*- lexical-binding: t; -*-

;; Run from the tree root over a standalone runtime:
;;   $NELISP_BIN -L packages/emacs-lib-core/src -L packages/nl-ffi/src \
;;     -l packages/nelisp-gui-xcb/test/canvas-image.el
;; Prints one FAIL line per failed check and a final PASS or FAIL line.
;; With CANVAS_IMAGE_NEGATIVE set, one expectation is wrong on purpose and
;; the run must fail.

(require 'nl-ffi-memory)
(require 'emacs-cc-image-1)
;; A bare runtime has no buffer defaults that redisplay reads at load.
(unless (boundp 'mode-line-format) (defvar mode-line-format nil))
(unless (boundp 'header-line-format) (defvar header-line-format nil))
(require 'emacs-redisplay)
(load (expand-file-name "packages/nelisp-gui-xcb/src/nelisp-gui-pango.el") nil t)

(defvar canvas-test-failures 0)
(defvar canvas-test-count 0)

(defun canvas-test (name expected actual)
  (setq canvas-test-count (1+ canvas-test-count))
  (unless (equal expected actual)
    (setq canvas-test-failures (1+ canvas-test-failures))
    (princ (format "FAIL %s: expected %S, got %S\n" name expected actual))))

(defun canvas-test-spec (&rest properties)
  (append (list 'image :type 'canvas :id 'test) properties))

(defun canvas-test-pixel (entry index)
  (ptr-read-u32 (aref entry 3) (* 4 index)))

;; Validity.
(let ((good (canvas-test-spec :data-width 4 :data-height 3)))
  (canvas-test "valid" t (and (emacs-cc-image-1--canvas-parse good) t))
  (canvas-test "valid margin pair" t
               (and (emacs-cc-image-1--canvas-parse
                     (append good '(:margin (1 . 2) :ascent center)))
                    t))
  (dolist (bad (list (canvas-test-spec :data-width 4)
                     (canvas-test-spec :data-height 3)
                     (canvas-test-spec :data-width 0 :data-height 3)
                     (canvas-test-spec :data-width 4.0 :data-height 3)
                     (list 'image :type 'canvas :data-width 4 :data-height 3)
                     (list 'image :type 'canvas :id "a"
                           :data-width 4 :data-height 3)
                     (append good '(:file "f" :data "d"))
                     (append good '(:ascent 101))
                     (append good '(:margin -1))
                     (append good '(:data-width 5))
                     (append good '(:margin))))
    (canvas-test (format "invalid %S" bad) nil
                 (emacs-cc-image-1--canvas-parse bad))))

;; Geometry, with font ascent 13, descent 3 and cell width 8.
(let ((spec (canvas-test-spec :data-width 60 :data-height 40)))
  (canvas-test "metrics" '(60 40 20 0 0 60 40)
               (emacs-cc-image-1-image-metrics spec 13 3 8))
  (canvas-test "metrics margin scale" '(128 88 42 4 4 120 80)
               (emacs-cc-image-1-image-metrics
                (append spec '(:margin 4 :scale 2)) 13 3 8))
  (canvas-test "metrics center" 25
               (nth 2 (emacs-cc-image-1-image-metrics
                       (append spec '(:ascent center)) 13 3 8)))
  (canvas-test "metrics default scale, wide cell" 90
               (car (emacs-cc-image-1-image-metrics
                     (append spec '(:scale default)) 13 3 15)))
  (canvas-test "display list" spec
               (emacs-cc-image-1-display-image (list '(raise 1) spec)))
  (canvas-test "display other type" nil
               (emacs-cc-image-1-display-image
                '(image :type postscript :data "x"))))

;; Row height: ascents and descents add up separately.
(let ((emacs-redisplay--pixel-cell-width 8)
      (nelisp-gui-pango-baseline 13)
      (nelisp-gui-pango-line-height 16)
      (glyph (lambda (spec)
               (emacs-redisplay--make-glyph :char ?\s :display-spec spec))))
  (canvas-test "row height tall" 40
               (emacs-redisplay--glyph-vector-pixel-height
                (vector (funcall glyph (canvas-test-spec
                                        :data-width 6 :data-height 40)))
                16))
  (canvas-test "row height small image" 18
               (emacs-redisplay--glyph-vector-pixel-height
                (vector (funcall glyph (canvas-test-spec
                                        :data-width 6 :data-height 10)))
                16))
  (canvas-test "row height two ascents" 43
               (emacs-redisplay--glyph-vector-pixel-height
                (vector (funcall glyph (canvas-test-spec
                                        :data-width 6 :data-height 40
                                        :ascent 100))
                        (funcall glyph (canvas-test-spec
                                        :data-width 6 :data-height 6
                                        :ascent 50)))
                16)))

;; Pixel buffer.
(let* ((data (vector #xff112233 #x00445566 #x80000001 4294967295))
       (spec (canvas-test-spec :data-width 2 :data-height 2 :data data))
       (entry (emacs-cc-image-1-canvas-entry spec)))
  (canvas-test "vector pixels"
               (list #xff112233 #x00445566
                     (if (getenv "CANVAS_IMAGE_NEGATIVE") 0 #x80000001)
                     4294967295)
               (list (canvas-test-pixel entry 0) (canvas-test-pixel entry 1)
                     (canvas-test-pixel entry 2) (canvas-test-pixel entry 3)))
  (canvas-test "same entry by eq" t
               (eq entry (emacs-cc-image-1-canvas-entry spec)))
  (canvas-test "equal spec, other canvas" nil
               (eq entry (emacs-cc-image-1-canvas-entry (copy-sequence spec))))
  (aset data 0 #x01020304)
  (canvas-refresh spec)
  (canvas-test "refresh without reload" #xff112233 (canvas-test-pixel entry 0))
  (canvas-refresh spec t)
  (canvas-test "refresh with reload" #x01020304 (canvas-test-pixel entry 0))
  (canvas-test "refresh non-canvas" '(error "Not a canvas")
               (condition-case error
                   (canvas-refresh '(image :type png :data "x"))
                 (error error))))
(let* ((bytes (unibyte-string #x33 #x22 #x11 #xff 1 2 3 4))
       (entry (emacs-cc-image-1-canvas-entry
               (canvas-test-spec :data-width 2 :data-height 1 :data bytes))))
  (canvas-test "string pixels" (list #xff112233 #x04030201)
               (list (canvas-test-pixel entry 0) (canvas-test-pixel entry 1))))
(dotimes (_ 200)
  (canvas-refresh (car (list (canvas-test-spec :data-width 8
                                               :data-height 8)))))
;; A repaint would drop these references; none runs here.
(setq nelisp-gui-pango--dirty-images nil)
(garbage-collect)
(emacs-cc-image-1--canvas-sweep)
(canvas-test "dead canvases are freed" t
             (let ((left (length emacs-cc-image-1--canvas-entries)))
               (princ (format "entries after sweep: %d of 203\n" left))
               (< left 20)))
(emacs-cc-image-1-canvas-release-all)
(canvas-test "release all" 0 (length emacs-cc-image-1--canvas-entries))

;; Partial repaint: only rows that show the refreshed image are painted.
(let* ((spec (canvas-test-spec :data-width 60 :data-height 40))
       (other (canvas-test-spec :data-width 60 :data-height 40))
       (row (lambda (image)
              (emacs-redisplay--make-glyph-row
               :glyphs (vector (emacs-redisplay--make-glyph
                                :char ?a :width 1 :pixel-advance 8)
                               (emacs-redisplay--make-glyph
                                :char ?\s :width 8 :pixel-advance 60
                                :display-spec image))
               :used 2 :pixel-height 40)))
       (rows (vector (funcall row other) (funcall row spec)))
       (drawn nil)
       (nelisp-gui-pango-cell-width 8)
       (nelisp-gui-pango-baseline 13)
       (nelisp-gui-pango-line-height 16)
       (nelisp-gui-pango--cursor-image nil))
  (cl-letf (((symbol-function 'emacs-redisplay-glyph-matrix)
             (lambda (&rest _)
               (emacs-redisplay--make-glyph-matrix
                :rows rows :pixel-row-offsets (vector 0 24))))
            ((symbol-function 'emacs-redisplay-glyph-row-pixel-offset)
             (lambda (&rest _) 8))
            ((symbol-function 'nelisp-gui-pango--window-geometry)
             (lambda (&rest _)
               (list :text-left 10 :text-right 200 :bottom 300)))
            ((symbol-function 'emacs-window-window-edges)
             (lambda (&rest _) '(0 0 80 20)))
            ((symbol-function 'emacs-window-window-buffer)
             (lambda (&rest _) (current-buffer)))
            ((symbol-function 'emacs-frame-pixels-body-y)
             (lambda (line &rest _) (* 16 line)))
            ((symbol-function 'nelisp-gui-pango--row-baseline)
             (lambda (_) 20))
            ((symbol-function 'nelisp-gui-pango--draw-image)
             (lambda (&rest arguments) (push (cdr (cdr arguments)) drawn))))
    (canvas-test "repaint finds the image" t
                 (nelisp-gui-pango--repaint-window-images
                  nil nil nil nil (list spec)))
    ;; BOX, then the clip rectangle: row 1 is at 16 + 24.
    (canvas-test "repaint rectangles" '(((18 40 60 40) 18 40 60 40)) drawn)))

(princ (format "%s canvas-image: %d checks, %d failures\n"
               (if (zerop canvas-test-failures) "PASS" "FAIL")
               canvas-test-count canvas-test-failures))
(kill-emacs (if (zerop canvas-test-failures) 0 1))
;;; canvas-image.el ends here
