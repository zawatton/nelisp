;;; emacs-redisplay-test.el --- ERT for emacs-redisplay.el  -*- lexical-binding: t; -*-

;; Phase 3 module ERT per nelisp-emacs Doc 01 (LOCKED v2 §3.3),
;; mirroring NeLisp Doc 43 v2 §3.2 Phase 11.B redisplay engine MVP.
;; Phase 3.B.1 (face-realize MVP per Doc 43 §2.4) adds section G below.
;; Phase 3.B.2 (overlay before/after-string emission) adds section H.
;;
;; Coverage:
;;   A. driver lifecycle  (init / shutdown / handlep + version consts)
;;   B. text → glyph      (text-to-glyphs, char/face/buf-pos preservation)
;;   C. matrix building   (empty / multi-line / window-narrow / TAB)
;;   D. dirty tracking    (mark-window-dirty / mark-frame-dirty,
;;                         force-mode-line-update / redraw-display)
;;   E. backend wiring    (flush-frame writes to TUI canvas, set-cursor)
;;   F. cross-cutting     (handle errors, narrowed visible, overlays)
;;                         + invisible text/overlay suppression
;;   G. face-realize MVP  (Phase 3.B.1, Doc 43 §2.4) — registry, plist
;;                         + symbol + cascade resolution, color string
;;                         normalization, weight→bold, glyph realized-
;;                         face slot, overlay merge realize, SGR emit
;;   H. overlay strings   (Phase 3.B.2) — before-string / after-string
;;                         emission, face propagation, nil/empty graceful
;;                         handling, multi-overlay priority ordering,
;;                         mid-line anchor, end-of-line after-string

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacs-buffer)
(require 'emacs-window)
(require 'emacs-tui-backend)
(require 'emacs-redisplay)
(require 'emacs-window-builtins)
(require 'emacs-frame-pixels)
(require 'emacs-faces-builtins)

;; The runtime reads a buffer's property tree directly; under GNU Emacs these tests ask the host's current buffer.
(defvar nelisp--current-buffer nil)
(unless (fboundp 'nelisp-buffer-text-properties)
  (defalias 'nelisp-buffer-text-properties #'ignore))
(unless (fboundp 'nelisp--tp-plist-at)
  (defalias 'nelisp--tp-plist-at (lambda (pos _root) (text-properties-at (1+ pos)))))

(defvar emacs-redisplay--line-face-generation 0)
(defvar emacs-cc-xfaces-1-change-tick 0)
(defvar emacs-redisplay--visible-text-face-windows
  (make-hash-table :test #'eq))
(defvar emacs-redisplay--visible-line-face-windows
  (make-hash-table :test #'eq))

(declare-function face-remap-add-relative "face-remap" (face &rest specs))
(declare-function face-remap-remove-relative "face-remap" (cookie))


;; Optional NeLisp upstream APIs — guarded require so the test file
;; loads in either environment.  When upstream isn't available we
;; simply skip the dependent assertions inside individual tests.
(ignore-errors (require 'nelisp-emacs-compat-face))
(ignore-errors (require 'nelisp-textprop-display))
(ignore-errors (require 'nelisp-overlay))

;;; Fresh-world fixture

(defmacro emacs-redisplay-test--with-fresh-world (&rest body)
  "Run BODY with a clean emacs-window + nelisp-ec state."
  (declare (indent 0) (debug (body)))
  `(let ((nelisp-ec--buffers nil)
         (nelisp-ec--current-buffer nil)
         (emacs-window--id-counter 0)
         (emacs-window--root nil)
         (emacs-window--selected nil))
     ,@body))

(defmacro emacs-redisplay-test--with-buffer (var content &rest body)
  "Bind VAR to a fresh nelisp-ec-buffer pre-filled with CONTENT, run BODY."
  (declare (indent 2) (debug (symbolp form body)))
  `(let* ((,var (nelisp-ec-generate-new-buffer "rd-t")))
     (let ((nelisp-ec--current-buffer ,var))
       (nelisp-ec-insert ,content)
       (nelisp-ec-goto-char 1))
     ,@body))

;;; ANSI capture sink (reused from tui-backend test pattern)

(defvar emacs-redisplay-test--captured ""
  "Accumulator for ANSI escape output captured during tests.")

(defun emacs-redisplay-test--capture-fn (string)
  "Append STRING to `emacs-redisplay-test--captured'."
  (setq emacs-redisplay-test--captured
        (concat emacs-redisplay-test--captured string)))

(defmacro emacs-redisplay-test--with-capture (&rest body)
  "Run BODY with the TUI backend output redirected to a capture sink."
  (declare (indent 0) (debug (body)))
  `(let ((emacs-tui-backend-output-fn
          #'emacs-redisplay-test--capture-fn)
         (emacs-redisplay-test--captured ""))
     ,@body))

(ert-deftest emacs-redisplay-test/core-initial-paint-produces-output ()
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hello"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window))
             (frame (emacs-tui-backend-init)))
        (emacs-window-set-window-buffer w b)
        (emacs-redisplay-test--with-capture
          (should (emacs-redisplay-core-initial-paint h frame))
          (should (> (length emacs-redisplay-test--captured) 0)))))))

(ert-deftest emacs-redisplay-test/core-matrix-accessors-expose-cache-state ()
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window))
             (m nil))
        (should emacs-redisplay-paint-mode-line-p)
        (emacs-window-set-window-buffer w b)
        (setq m (emacs-redisplay-redisplay-window h w))
        (should (eq w (emacs-redisplay-glyph-matrix-window m)))
        (should (vectorp (emacs-redisplay-glyph-matrix-rows m)))
        (should (vectorp (emacs-redisplay-glyph-matrix-dirty-rows m)))
        (should (equal m (emacs-redisplay-glyph-matrix h w)))
        (should (consp (emacs-redisplay-handle-window-cache h)))
        (should (equal m (cdr (car (emacs-redisplay-handle-window-cache h)))))))))

;;; A. driver lifecycle (4 tests)

(ert-deftest emacs-redisplay-test-init-returns-handle ()
  "init returns an alive handle with monotonic id."
  (let ((h (emacs-redisplay-init)))
    (should (emacs-redisplay-handlep h))
    (should (emacs-redisplay-handle-alive-p h))
    (should (symbolp (emacs-redisplay-handle-id h)))))

(ert-deftest emacs-redisplay-test-init-with-backend ()
  "init :backend wires the TUI backend handle into the redisplay handle."
  (let* ((b (emacs-tui-backend-init))
         (h (emacs-redisplay-init (list :backend b))))
    (should (eq b (emacs-redisplay-handle-backend h)))))

(ert-deftest emacs-redisplay-test-shutdown-marks-dead ()
  "shutdown clears alive flag and rejects subsequent ops."
  (let ((h (emacs-redisplay-init)))
    (should (eq t (emacs-redisplay-shutdown h)))
    (should-not (emacs-redisplay-handle-alive-p h))
    (should-error (emacs-redisplay-redisplay h)
                  :type 'emacs-redisplay-bad-handle)))

(ert-deftest emacs-redisplay-test-version-constants ()
  "Driver + glyph-matrix contract version constants are >= 1."
  (should (>= emacs-redisplay-driver-contract-version 1))
  (should (>= emacs-redisplay-glyph-matrix-contract-version 1)))

;;; B. text → glyph (3 tests)

(ert-deftest emacs-redisplay-test-text-to-glyphs-from-string ()
  "text-to-glyphs accepts a literal string buffer (test convenience)."
  (let* ((h (emacs-redisplay-init))
         (g (emacs-redisplay-text-to-glyphs h "hi")))
    (should (= 2 (length g)))
    (should (eq ?h (emacs-redisplay-glyph-char (aref g 0))))
    (should (eq ?i (emacs-redisplay-glyph-char (aref g 1))))))

(ert-deftest emacs-redisplay-test-text-to-glyphs-from-buffer ()
  "text-to-glyphs reads buffer text + records buf-pos."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (let* ((h (emacs-redisplay-init))
             (g (emacs-redisplay-text-to-glyphs h b)))
        (should (= 4 (length g)))
        (should (eq ?a (emacs-redisplay-glyph-char (aref g 0))))
        (should (eq 1  (emacs-redisplay-glyph-buf-pos (aref g 0))))
        (should (eq ?d (emacs-redisplay-glyph-char (aref g 3))))
        (should (eq 4  (emacs-redisplay-glyph-buf-pos (aref g 3))))))))

(ert-deftest emacs-redisplay-test-font-lock-face-is-face-fallback ()
  "Glyph conversion uses `font-lock-face' only when `face' is nil."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-buffer-put-text-property 1 2 'font-lock-face 'font-lock-keyword-face b)
      (emacs-buffer-put-text-property 2 3 'face 'font-lock-string-face b)
      (emacs-buffer-put-text-property 2 3 'font-lock-face 'font-lock-comment-face b)
      (let* ((h (emacs-redisplay-init))
             (g (emacs-redisplay-text-to-glyphs h b)))
        (should (eq 'font-lock-keyword-face
                    (emacs-redisplay-glyph-face (aref g 0))))
        (should (eq 'font-lock-string-face
                    (emacs-redisplay-glyph-face (aref g 1))))
        (should-not (emacs-redisplay-glyph-face (aref g 2)))))))

(ert-deftest emacs-redisplay-test-text-to-glyphs-range ()
  "text-to-glyphs with START / END returns the slice only."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcdef"
      (let* ((h (emacs-redisplay-init))
             (g (emacs-redisplay-text-to-glyphs h b 2 5)))
        (should (= 3 (length g)))
        (should (eq ?b (emacs-redisplay-glyph-char (aref g 0))))
        (should (eq ?d (emacs-redisplay-glyph-char (aref g 2))))))))

;;; C. matrix building (8 tests)

(ert-deftest emacs-redisplay-test-xcb-line-and-wrap-prefix-layout ()
  "XCB prefixes affect row width; text properties override local values."
  (with-temp-buffer
    (insert "abcdefgh")
    (setq-local line-prefix ".." wrap-prefix ">")
    (put-text-property 1 9 'line-prefix "!")
    (let* ((emacs-redisplay--xcb-window-p t)
           (emacs-redisplay-truncate-lines nil)
           (tokens (emacs-redisplay--display-tokens (buffer-string) 1 (current-buffer) nil))
           (rows (emacs-redisplay--token-rows tokens 1 9 6 (current-buffer)))
           (row-text (lambda (entry)
                       (mapconcat (lambda (glyph)
                                    (string (emacs-redisplay-glyph-char glyph)))
                                  (delq nil (append (car entry) nil)) ""))))
      (should (= 2 (length rows)))
      (should (equal "!abcde" (funcall row-text (car rows))))
      (should (equal ">fgh" (funcall row-text (cadr rows)))))))

(ert-deftest emacs-redisplay-test-redisplay-empty-buffer-clears-canvas ()
  "An empty buffer yields a single empty row + height-1 padding rows."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b ""
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (= (emacs-window-window-width w)
                     (emacs-redisplay-glyph-matrix-width m)))
          (should (= (emacs-window-window-height w)
                     (emacs-redisplay-glyph-matrix-height m)))
          (should (string= ""
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0)))))))))

(ert-deftest emacs-redisplay-test-redisplay-text-draw-line ()
  "Single-line buffer paints characters into row 0."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hello"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (string= "hello"
                           (emacs-redisplay-glyph-row-text row)))
          (should (= 5 (emacs-redisplay-glyph-row-used row))))))))

(ert-deftest emacs-redisplay-test-glyph-row-text-preserves-multibyte ()
  "A glyph row can contain Greek, Hebrew, and Japanese characters."
  (let* ((text "αאב日")
         (glyphs (vconcat (mapcar (lambda (char)
                                   (emacs-redisplay--make-glyph :char char :width 1))
                                 (string-to-list text))))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used (length glyphs)))
         (ascii-row (emacs-redisplay--make-glyph-row
                     :glyphs (vector (emacs-redisplay--make-glyph :char ?A :width 1))
                     :used 1))
         (byte-row (emacs-redisplay--make-glyph-row
                    :glyphs (vector (emacs-redisplay--make-glyph :char #xe9 :width 1))
                    :used 1))
         (hole-row (emacs-redisplay--make-glyph-row
                    :glyphs (vector (emacs-redisplay--make-glyph :char ?α :width 1)
                                    nil
                                    (emacs-redisplay--make-glyph :char ?日 :width 1))
                    :used 3)))
    (should (equal text (emacs-redisplay-glyph-row-text row)))
    (should (equal "A" (emacs-redisplay-glyph-row-text ascii-row)))
    (should-not (multibyte-string-p (emacs-redisplay-glyph-row-text ascii-row)))
    (should (equal "\xe9" (emacs-redisplay-glyph-row-text byte-row)))
    (should (= #xe9 (aref (emacs-redisplay-glyph-row-text byte-row) 0)))
    (should-not (multibyte-string-p (emacs-redisplay-glyph-row-text byte-row)))
    (should (equal "α 日" (emacs-redisplay-glyph-row-text hole-row)))))

(ert-deftest emacs-redisplay-test-row-text-segments-wide-stride-preserves-blanks ()
  "TTY segments skip wide glyph continuation cells and retain real blanks."
  (let* ((wide (emacs-redisplay--make-glyph :char ?日 :width 2 :face 'first))
         (blank (emacs-redisplay--make-glyph :char ?\s :width 1 :face 'first))
         (narrow (emacs-redisplay--make-glyph :char ?x :width 1 :face 'second))
         (row (emacs-redisplay--make-glyph-row
               :glyphs (vector wide nil blank narrow) :used 4)))
    (should (equal '((0 "日 " first) (3 "x" second))
                   (emacs-redisplay--row-text-segments row 4)))))

(ert-deftest emacs-redisplay-test-frame-cell-posn-publishes-buffer-point ()
  "A painted cell exposes its buffer position to `posn-point'."
  (let* ((window (selected-window))
         (cell (list window 43 24 56 8 16 2 1 "x" 3)))
    (cl-letf (((symbol-function 'emacs-window-window-edges)
               (lambda (_window) '(2 3 80 24)))
              ((symbol-function 'emacs-frame-frame-char-width)
               (lambda (&optional _frame) 8))
              ((symbol-function 'emacs-frame-frame-char-height)
               (lambda (&optional _frame) 16)))
      (let ((posn (emacs-frame-pixels-cell-posn cell)))
        (should (equal (posn-point posn) 43))
        ;; Mouse dispatch still consumes this shared object slot.
        (should (equal (nth 1 posn) 43))
        ;; Existing column/row payload and realized geometry are unchanged.
        (should (equal (nth 6 posn) '(3 . 1)))
        (should (equal (posn-x-y posn) '(8 . 8)))
        (should (equal (posn-object-width-height posn) '(8 . 16)))))))

(ert-deftest emacs-redisplay-test-line-posn-keeps-formatted-string-object ()
  "A mode-line hit stores the formatted string and clicked character index."
  (let* ((window (selected-window))
         (buffer (current-buffer))
         (map (make-sparse-keymap))
         (string (propertize "Abc" 'local-map map 'help-echo "line help"))
         (geometry '(:left 0 :right 640 :box-left 0 :box-right 640
                     :top 0 :bottom 48 :text-left 0 :text-right 640)))
    (cl-letf (((symbol-function 'emacs-frame-pixels-query) (lambda (&rest _) nil))
              ((symbol-function 'emacs-frame-frame-char-height)
               (lambda (&optional _frame) 16))
              ((symbol-function 'emacs-frame-frame-char-width)
               (lambda (&optional _frame) 8))
              ((symbol-function 'emacs-window-window-buffer)
               (lambda (&optional _window) buffer))
              ((symbol-function 'emacs-window-window-frame)
               (lambda (&optional _window) nil))
              ((symbol-function 'emacs-frame-pixels--line-format)
               (lambda (_window _area) 'test-mode-line-format))
              ((symbol-function 'format-mode-line)
               (lambda (&rest _) string)))
      (let* ((position (emacs-frame-pixels--posn-for-window
                        window geometry 16 40 9))
             (object (nth 4 position)))
        (should (equal (nth 1 position) 'mode-line))
        (should (stringp (car object)))
        (should (equal (substring-no-properties (car object)) "Abc"))
        (should (= (cdr object) 2))
        (should (eq (get-text-property (cdr object) 'local-map (car object)) map))
        (should (equal (get-text-property (cdr object) 'help-echo (car object))
                       "line help"))))))

(ert-deftest emacs-redisplay-test-format-mode-line-preserves-string-properties ()
  "Mode-line expansion retains local-map and help-echo from its format string."
  (let* ((buffer (generate-new-buffer " *redisplay-props*"))
         (window (selected-window))
         (map (make-sparse-keymap))
         (source (propertize "%12b" 'local-map map 'help-echo "buffer help"
                             'mouse-face 'mode-line-highlight))
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&optional _window) buffer))
                  ((symbol-function 'emacs-window-window-frame)
                   (lambda (&optional _window) nil))
                  ((symbol-function 'emacs-window-window-parameter)
                   (lambda (&rest _) nil)))
          (let ((formatted (emacs-redisplay-format-mode-line
                            (list source) nil window buffer)))
            (should (> (length formatted) 0))
            (should (eq map (get-text-property 0 'local-map formatted)))
            (should (equal "buffer help"
                           (get-text-property 0 'help-echo formatted)))
            (should (eq 'mode-line-highlight
                        (get-text-property 0 'mouse-face formatted)))
            (should (get-text-property 0 'mode-line-elt-no formatted))))
      (kill-buffer buffer))))

(defvar emacs-redisplay-test--fresh-format-counter 0)

(ert-deftest emacs-redisplay-test-face-resolution-cache-is-frame-scoped-and-invalidated ()
  "Face resolutions are shared per frame and dropped on face invalidation."
  (let ((emacs-redisplay--face-resolution-cache nil)
        (emacs-redisplay--face-resolution-key nil)
        (emacs-redisplay--face-resolution-persistent-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--face-generation 0)
        (emacs-redisplay--face-frame 'frame-a)
        (emacs-redisplay--mode-line-window nil)
        (emacs-redisplay--face-cache (make-hash-table :test #'equal))
        (resolution-count 0)
        (face nil))
    (cl-letf (((symbol-function 'emacs-redisplay--face-resolve-spec-uncached)
               (lambda (_spec _depth _seen)
                 (setq resolution-count (1+ resolution-count))
                 (list :generation emacs-redisplay--face-generation))))
      (setq face (emacs-redisplay--face-resolve-spec 'mode-line 0 nil))
      (should (equal face
                     (emacs-redisplay--face-resolve-spec 'mode-line 0 nil)))
      (should (= resolution-count 1))
      (let ((emacs-redisplay--face-frame 'frame-b))
        (emacs-redisplay--face-resolve-spec 'mode-line 0 nil))
      (should (= resolution-count 2))
      (emacs-redisplay-face-cache-clear)
      (should-not (equal face
                         (emacs-redisplay--face-resolve-spec 'mode-line 0 nil)))
      (should (= resolution-count 3)))))

(ert-deftest emacs-redisplay-test-face-cache-invalidates-public-mutations-and-is-bounded ()
  "Face mutations invalidate resolution entries and the persistent table is bounded."
  (emacs-faces-ensure-invalidation-advice)
  (let ((emacs-redisplay--face-resolution-cache nil)
        (emacs-redisplay--face-resolution-key nil)
        (emacs-redisplay--face-resolution-persistent-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--face-generation 0)
        (emacs-redisplay--visible-text-face-windows
         (make-hash-table :test #'eq)))
    (let ((visible (make-hash-table :test #'eq)))
      (puthash 'r38-cache-face t visible)
      (puthash 'r38-public-cache-face t visible)
      (puthash 'r38-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (emacs-faces-set-attribute 'r38-cache-face nil :foreground "red")
    (let ((generation emacs-redisplay--face-generation))
      (emacs-faces-set-attribute 'r38-cache-face nil :foreground "blue")
      (should (> emacs-redisplay--face-generation generation)))
    (when (fboundp 'face-spec-set)
      (let ((generation emacs-redisplay--face-generation))
        (face-spec-set 'r38-cache-face '((t (:foreground "green"))))
        (emacs-faces-flush-pending-invalidation) (should (> emacs-redisplay--face-generation generation))))
    (when (fboundp 'set-face-attribute)
      (unless (facep 'r38-public-cache-face)
        (make-face 'r38-public-cache-face))
      (let ((generation emacs-redisplay--face-generation))
        (set-face-attribute 'r38-public-cache-face nil :foreground "yellow")
        (emacs-faces-flush-pending-invalidation) (should (> emacs-redisplay--face-generation generation))))
    (should-not (and (fboundp 'advice-member-p)
                     (advice-member-p
                      #'emacs-faces--native-attribute-after
                      'set-face-attribute)))
    (when (require 'face-remap nil t)
      (let ((key (emacs-redisplay--face-resolution-context-key))
            cookie)
        (setq cookie (face-remap-add-relative 'default '(:height 1.1)))
        (should-not (equal key
                           (emacs-redisplay--face-resolution-context-key)))
        (setq key (emacs-redisplay--face-resolution-context-key))
        (face-remap-remove-relative cookie)
        (should-not (equal key
                           (emacs-redisplay--face-resolution-context-key)))))
    (with-temp-buffer
      (setq-local face-remapping-alist nil)
      (let ((key (emacs-redisplay--face-resolution-context-key)))
        (setq-local face-remapping-alist '((default (:height 1.2))))
        (should-not (equal key
                           (emacs-redisplay--face-resolution-context-key)))))
    (dotimes (index (+ emacs-redisplay--face-resolution-cache-limit 32))
      (emacs-redisplay--face-resolve-spec
       (intern (format "r38-cache-face-%d" index)) 0 nil))
    (should (<= (hash-table-count
                 emacs-redisplay--face-resolution-persistent-cache)
                emacs-redisplay--face-resolution-cache-limit))))

(ert-deftest emacs-redisplay-test-unused-face-mutation-keeps-text-caches-warm ()
  "Cursor and unused-face changes leave visible text-face caches intact."
  (let* ((used-face 'r50-used-text-face)
         (unused-face 'r50-unused-text-face)
         (resolution-key (list used-face 0 nil 'r50-context))
         (font-key (list ?a used-face nil))
         (emacs-redisplay--face-generation 10)
         (emacs-redisplay--line-face-generation 20)
         (emacs-redisplay--face-cache (make-hash-table :test #'equal))
         (emacs-redisplay--face-resolution-persistent-cache
          (make-hash-table :test #'equal))
         (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
         (emacs-redisplay--visible-text-face-windows
          (make-hash-table :test #'eq))
         (emacs-redisplay--visible-line-face-windows
          (make-hash-table :test #'eq))
         (emacs-faces--invalidation-pending nil)
         (emacs-faces--pending-recalc nil)
         (emacs-faces--pending-native nil))
    (unless (facep unused-face) (make-face unused-face))
    (emacs-faces-ensure-invalidation-advice)
    (emacs-faces-flush-pending-invalidation)
    (when (fboundp 'set-cursor-color)
      (cl-letf (((symbol-function 'modify-frame-parameters)
                 (lambda (&rest _args) nil)))
        (set-cursor-color "red")))
    (emacs-faces-flush-pending-invalidation)
    (puthash used-face '(:foreground . red) emacs-redisplay--face-cache)
    (puthash 'cursor '(:background . red) emacs-redisplay--face-cache)
    (puthash resolution-key '(:foreground red)
             emacs-redisplay--face-resolution-persistent-cache)
    (puthash (list 'cursor 0 nil 'r50-context) '(:background red)
             emacs-redisplay--face-resolution-persistent-cache)
    (puthash font-key '(8 . "monospace") emacs-redisplay--pixel-font-cache)
    (puthash (list ?a 'cursor nil) '(8 . "monospace")
             emacs-redisplay--pixel-font-cache)
    (let ((visible (make-hash-table :test #'eq)))
      (puthash used-face t visible)
      (puthash 'r50-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (let ((generation emacs-redisplay--face-generation)
          (line-generation emacs-redisplay--line-face-generation))
      (when (fboundp 'set-cursor-color)
        (cl-letf (((symbol-function 'modify-frame-parameters)
                   (lambda (&rest _args) nil)))
          (set-cursor-color "red")))
      (should (= emacs-redisplay--face-generation generation))
      (should (= emacs-redisplay--line-face-generation line-generation))
      (should (equal (gethash used-face emacs-redisplay--face-cache)
                     '(:foreground . red)))
      (should (equal (gethash 'cursor emacs-redisplay--face-cache)
                     '(:background . red)))
      (should (gethash resolution-key
                       emacs-redisplay--face-resolution-persistent-cache))
      (should (gethash (list 'cursor 0 nil 'r50-context)
                       emacs-redisplay--face-resolution-persistent-cache))
      (should (gethash font-key emacs-redisplay--pixel-font-cache))
      (should (gethash (list ?a 'cursor nil)
                       emacs-redisplay--pixel-font-cache)))
    (let ((generation emacs-redisplay--face-generation)
          (line-generation emacs-redisplay--line-face-generation)
          (face-count (hash-table-count emacs-redisplay--face-cache))
          (resolution-count
           (hash-table-count emacs-redisplay--face-resolution-persistent-cache))
          (font-count (hash-table-count emacs-redisplay--pixel-font-cache)))
      (when (fboundp 'set-face-attribute)
        (let ((current
               (internal-get-lisp-face-attribute 'cursor :background nil)))
          (set-face-attribute 'cursor nil :background
                              (if (equal current "red") "blue" "red")))
        (emacs-faces-flush-pending-invalidation)
        (should (= emacs-redisplay--face-generation generation))
        (when (fboundp 'emacs-redisplay-face-cache-invalidate-faces)
          (should (= emacs-redisplay--line-face-generation line-generation)))
        (should-not (gethash 'cursor emacs-redisplay--face-cache))
        (should-not (gethash (list 'cursor 0 nil 'r50-context)
                             emacs-redisplay--face-resolution-persistent-cache))
        (should-not (gethash (list ?a 'cursor nil)
                             emacs-redisplay--pixel-font-cache))
        (should (gethash used-face emacs-redisplay--face-cache))
        (should (gethash resolution-key
                         emacs-redisplay--face-resolution-persistent-cache))
        (should (gethash font-key emacs-redisplay--pixel-font-cache))
        (set-face-attribute unused-face nil :foreground "orange")
        (emacs-faces-flush-pending-invalidation))
      (should (= emacs-redisplay--face-generation generation))
      (when (fboundp 'emacs-redisplay-face-cache-invalidate-faces)
        (should (= emacs-redisplay--line-face-generation line-generation)))
      (should (= (1- face-count) (hash-table-count emacs-redisplay--face-cache)))
      (should (= (1- resolution-count)
                 (hash-table-count emacs-redisplay--face-resolution-persistent-cache)))
      (should (= (1- font-count) (hash-table-count emacs-redisplay--pixel-font-cache)))
      (should (gethash used-face emacs-redisplay--face-cache))
      (should (gethash resolution-key
                       emacs-redisplay--face-resolution-persistent-cache))
      (should (gethash font-key emacs-redisplay--pixel-font-cache)))
    (let ((generation emacs-redisplay--face-generation))
      (emacs-faces-set-attribute used-face nil :foreground "blue")
      (should (> emacs-redisplay--face-generation generation))
      (should-not (gethash used-face emacs-redisplay--face-cache))
      (should-not (gethash resolution-key
                           emacs-redisplay--face-resolution-persistent-cache)))))

(ert-deftest emacs-redisplay-test-visible-text-face-set-tracks-inheritance ()
  "The text-face use set includes inherited faces and excludes the mode line."
  (let* ((parent 'r50-visible-parent-face)
         (child 'r50-visible-child-face)
         (line-face 'r50-visible-line-face)
         (window 'r50-face-window)
         (text-glyph (emacs-redisplay--make-glyph :char ?x :face child))
         (line-glyph (emacs-redisplay--make-glyph :char ?m :face line-face))
         (text-row (emacs-redisplay--make-glyph-row
                    :glyphs (vector text-glyph) :used 1
                    :start-pos 1 :end-pos 2))
         (line-row (emacs-redisplay--make-glyph-row
                    :glyphs (vector line-glyph) :used 1))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows (vector text-row line-row) :height 2 :width 1))
         (emacs-redisplay--visible-text-face-windows
          (make-hash-table :test #'eq))
         (emacs-redisplay--visible-line-face-windows
          (make-hash-table :test #'eq))
         (emacs-redisplay--face-generation 10)
         (emacs-redisplay--line-face-generation 20))
    (emacs-faces-set-attribute child nil :inherit parent)
    (emacs-redisplay--remember-visible-text-faces window matrix)
    (let ((faces (gethash window emacs-redisplay--visible-text-face-windows)))
      (should (gethash child faces))
      (should (gethash parent faces))
      (should-not (gethash line-face faces)))
    (should (emacs-redisplay--face-used-by-visible-line-p line-face))
    (let ((generation emacs-redisplay--face-generation)
          (line-generation emacs-redisplay--line-face-generation))
      (emacs-faces-set-attribute line-face nil :foreground "blue")
      (should (= emacs-redisplay--face-generation generation))
      (should (> emacs-redisplay--line-face-generation line-generation)))))

(ert-deftest emacs-redisplay-test-unrelated-native-face-tick-keeps-font-cache-warm ()
  "An unrelated native face change does not discard cached text metrics."
  (let ((emacs-redisplay--face-generation 10)
        (emacs-redisplay--pixel-cell-width 8)
        (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
        (emacs-redisplay--pixel-font-cache-key nil)
        (emacs-cc-xfaces-1-change-tick 1)
        (measure-count 0))
    (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font-1)
               (lambda (_char _face _buffer)
                 (setq measure-count (1+ measure-count))
                 '(8 . "monospace")))
              ((symbol-function 'emacs-redisplay--face-resolution-context-key)
               (lambda (&optional _window) nil)))
      (should (equal '(8 . "monospace")
                     (emacs-redisplay--measure-pixel-font ?a 'default)))
      (setq emacs-cc-xfaces-1-change-tick
            (1+ emacs-cc-xfaces-1-change-tick))
      (should (equal '(8 . "monospace")
                     (emacs-redisplay--measure-pixel-font ?a 'default)))
      (should (= measure-count 1)))))

(ert-deftest emacs-redisplay-test-pixel-font-cache-shares-equivalent-buffers ()
  "Font metrics share across buffers with the same face remapping."
  (require 'face-remap)
  (let* ((first (generate-new-buffer " *r50-font-cache-first*"))
         (second (generate-new-buffer " *r50-font-cache-second*"))
         (emacs-redisplay--face-generation 10)
         (emacs-redisplay--pixel-cell-width 8)
         (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
         (emacs-redisplay--pixel-font-cache-key nil)
         (emacs-redisplay--pixel-font-cache-config-change-count 0)
         (measure-count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font-1)
                   (lambda (_char _face _buffer)
                     (setq measure-count (1+ measure-count))
                     '(8 . "monospace"))))
          (should (equal '(8 . "monospace")
                         (emacs-redisplay--measure-pixel-font ?a 'default first)))
          (should (equal '(8 . "monospace")
                         (emacs-redisplay--measure-pixel-font ?a 'default second)))
          (should (= measure-count 1))
          (with-current-buffer second
            (setq-local face-remapping-alist '((default (:height 1.2)))))
          (should (equal '(8 . "monospace")
                         (emacs-redisplay--measure-pixel-font ?a 'default second)))
          (should (= measure-count 2))
          (should (= emacs-redisplay--pixel-font-cache-config-change-count 2)))
      (when (buffer-live-p first) (kill-buffer first))
      (when (buffer-live-p second) (kill-buffer second)))))

(defun emacs-redisplay-test--prime-cache-face (face)
  "Register FACE in red, clear old resolutions, and return its cached attrs."
  (unless (facep face) (make-face face))
  (put face 'face-defface-spec nil)
  (put face 'theme-face nil)
  (emacs-faces-set-attribute face nil :foreground "red")
  (emacs-redisplay--face-resolve-spec face 0 nil))

(ert-deftest emacs-redisplay-test-face-cache-follows-direct-remapping-alist-setq ()
  "A directly assigned local remapping changes the cached face result."
  (require 'face-remap)
  (let ((face 'r39-direct-remap-face))
    (with-temp-buffer
      (setq-local face-remapping-alist nil)
      (should (equal (plist-get (emacs-redisplay-test--prime-cache-face face)
                                :foreground)
                     "red"))
      (setq-local face-remapping-alist
                  `((,face (:foreground "blue"))))
      (should (equal
               (plist-get (emacs-redisplay--face-resolve-spec face 0 nil)
                         :foreground)
               "blue")))))

(ert-deftest emacs-redisplay-test-face-cache-follows-custom-set-faces ()
  "A user customization refreshes a cached face without manual clearing."
  (should (fboundp 'custom-set-faces))
  (let ((face 'r39-custom-set-face))
    (emacs-redisplay-test--prime-cache-face face)
    (custom-set-faces `(,face ((t (:foreground "blue")))))
    (should (equal
             (plist-get (emacs-redisplay--face-resolve-spec face 0 nil)
                       :foreground)
             "blue"))))

(ert-deftest emacs-redisplay-test-face-cache-follows-defface-spec-recalc ()
  "Replacing face-defface-spec and recalculating refreshes cached attrs."
  (emacs-faces-ensure-invalidation-advice)
  (should (fboundp 'face-spec-recalc))
  (let ((face 'r39-recalc-face))
    (unless (facep face) (make-face face))
    (emacs-faces-set-attribute face nil :foreground "red")
    (put face 'face-defface-spec '((t (:foreground "red"))))
    (face-spec-recalc face (selected-frame))
    (should (equal
             (plist-get (emacs-redisplay--face-resolve-spec face 0 nil)
                       :foreground)
             "red"))
    (put face 'face-defface-spec '((t (:foreground "magenta"))))
    (face-spec-recalc face (selected-frame))
    (should (equal
             (plist-get (emacs-redisplay--face-resolve-spec face 0 nil)
                       :foreground)
             "magenta"))))

(ert-deftest emacs-redisplay-test-face-cache-follows-native-face-setter ()
  "A direct low-level face mutator advances the cache generation once the
pending invalidation is flushed (it is flushed lazily, at the next face
resolution)."
  (emacs-faces-ensure-invalidation-advice)
  (should (fboundp 'internal-set-lisp-face-attribute))
  (let ((face 'r39-native-face)
        (emacs-redisplay--visible-text-face-windows
         (make-hash-table :test #'eq)))
    (let ((visible (make-hash-table :test #'eq)))
      (puthash face t visible)
      (puthash 'r39-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (should (equal
             (plist-get (emacs-redisplay-test--prime-cache-face face)
                       :foreground)
             "red"))
    (let ((generation emacs-redisplay--face-generation))
      (funcall (symbol-function 'internal-set-lisp-face-attribute)
               face :foreground "orange" (selected-frame))
      (emacs-faces-flush-pending-invalidation) (should (> emacs-redisplay--face-generation generation)))
    (should (equal
             (plist-get (emacs-redisplay--face-resolve-spec face 0 nil)
                       :foreground)
             "orange"))))

(ert-deftest emacs-redisplay-test-native-copy-face-invalidates-used-face ()
  "Copying a face records its destination for selective cache invalidation."
  (emacs-faces-ensure-invalidation-advice)
  (should (fboundp 'internal-copy-lisp-face))
  (let ((source 'r50-native-copy-source)
        (destination 'r50-native-copy-destination)
        (emacs-redisplay--visible-text-face-windows
         (make-hash-table :test #'eq)))
    (unless (facep source) (make-face source))
    (unless (facep destination) (make-face destination))
    (emacs-faces-flush-pending-invalidation)
    (let ((visible (make-hash-table :test #'eq)))
      (puthash destination t visible)
      (puthash 'r50-copy-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (let ((generation emacs-redisplay--face-generation))
      (internal-copy-lisp-face source destination (selected-frame) nil)
      (emacs-faces-flush-pending-invalidation)
      (should (> emacs-redisplay--face-generation generation)))))

(ert-deftest emacs-redisplay-test-native-same-face-attribute-keeps-generation ()
  "Setting an already equal native face value leaves text caches warm."
  (emacs-faces-ensure-invalidation-advice)
  (let ((face 'r50-same-native-face)
        (emacs-redisplay--visible-text-face-windows
         (make-hash-table :test #'eq)))
    (unless (facep face) (make-face face))
    (set-face-attribute face nil :foreground "orange")
    (emacs-faces-flush-pending-invalidation)
    (let ((visible (make-hash-table :test #'eq)))
      (puthash face t visible)
      (puthash 'r50-same-face-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (let ((generation emacs-redisplay--face-generation)
          (line-generation emacs-redisplay--line-face-generation))
      (set-face-attribute face nil :foreground "orange")
      (emacs-faces-flush-pending-invalidation)
      (should (= emacs-redisplay--face-generation generation))
      (should (= emacs-redisplay--line-face-generation line-generation)))))

(ert-deftest emacs-redisplay-test-native-setter-skips-cold-cache-snapshot ()
  "A cold native setter records invalidation without reading frame attributes."
  (let ((emacs-redisplay--face-cache (make-hash-table :test #'equal))
        (emacs-redisplay--face-resolution-cache nil)
        (emacs-redisplay--face-resolution-persistent-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
        (emacs-faces--invalidation-pending nil)
        (emacs-faces--pending-native nil)
        (face 'r51-cold-native-face))
    (cl-letf (((symbol-function 'emacs-faces--native-attribute-snapshot)
               (lambda (&rest _args)
                 (ert-fail "cold cache should skip native attribute snapshots"))))
      (should (eq 'called
                  (emacs-faces--native-attribute-around
                   (lambda (&rest _args) 'called)
                   face :foreground "orange" nil)))
      (should emacs-faces--invalidation-pending)
      (should (equal emacs-faces--pending-native
                     (list (cons face nil)))))))

(ert-deftest emacs-redisplay-test-pending-native-batch-skips-snapshot ()
  "A setter joins an existing mutation batch without another frame scan."
  (let ((face 'r51-batched-native-face)
        (emacs-redisplay--visible-text-face-windows
         (make-hash-table :test #'eq))
        (emacs-redisplay--visible-line-face-windows
         (make-hash-table :test #'eq))
        (emacs-redisplay--face-cache (make-hash-table :test #'equal))
        (emacs-redisplay--face-resolution-cache nil)
        (emacs-redisplay--face-resolution-persistent-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
        (emacs-faces--invalidation-pending t)
        (emacs-faces--pending-native nil))
    (let ((visible (make-hash-table :test #'eq)))
      (puthash face t visible)
      (puthash 'r51-batched-visible-window visible
               emacs-redisplay--visible-text-face-windows))
    (cl-letf (((symbol-function 'emacs-faces--native-attribute-snapshot)
               (lambda (&rest _args)
                 (ert-fail "pending batch should skip frame snapshots"))))
      (should (eq 'called
                  (emacs-faces--native-attribute-around
                   (lambda (&rest _args) 'called)
                   face :foreground "orange" nil)))
      (should (equal emacs-faces--pending-native
                     (list (cons face nil))))
      (should emacs-faces--invalidation-pending))))

(ert-deftest emacs-redisplay-test-noop-cursor-native-setter-keeps-caches ()
  "A no-op cursor mutation checks native values before invalidating caches."
  (let* ((face-cache (make-hash-table :test #'equal))
         (resolution-cache (make-hash-table :test #'equal))
         (font-cache (make-hash-table :test #'equal))
         (emacs-redisplay--face-cache face-cache)
         (emacs-redisplay--face-resolution-cache nil)
         (emacs-redisplay--face-resolution-persistent-cache resolution-cache)
         (emacs-redisplay--pixel-font-cache font-cache)
         (emacs-redisplay--visible-text-face-windows
          (make-hash-table :test #'eq))
         (emacs-redisplay--visible-line-face-windows
          (make-hash-table :test #'eq))
         (emacs-faces--invalidation-pending nil)
         (emacs-faces--pending-native nil)
         (snapshot-count 0))
    (puthash 'cursor '(:background . red) face-cache)
    (puthash '(cursor 0 nil r51-context) '(:background red) resolution-cache)
    (puthash '(?x cursor nil) '(8 . "monospace") font-cache)
    (cl-letf (((symbol-function 'emacs-faces--native-attribute-snapshot)
               (lambda (&rest _args)
                 (setq snapshot-count (1+ snapshot-count))
                 'same-native-value)))
      (should (eq 'called
                  (emacs-faces--native-attribute-around
                   (lambda (&rest _args) 'called)
                   'cursor :background "red" nil)))
      (should (= snapshot-count 2))
      (should-not emacs-faces--invalidation-pending)
      (emacs-faces-flush-pending-invalidation))
    (should (gethash 'cursor face-cache))
    (should (gethash '(cursor 0 nil r51-context) resolution-cache))
    (should (gethash '(?x cursor nil) font-cache))))

(ert-deftest emacs-redisplay-test-native-unseen-face-skips-snapshot ()
  "A non-visible face invalidates only its own entries without frame snapshots."
  (let* ((face 'r51-unseen-native-face)
         (used-face 'r51-visible-native-face)
         (visible (make-hash-table :test #'eq))
         (text-faces (make-hash-table :test #'eq))
         (emacs-redisplay--visible-text-face-windows text-faces)
         (emacs-redisplay--visible-line-face-windows (make-hash-table :test #'eq))
         (emacs-redisplay--face-cache (make-hash-table :test #'equal))
         (emacs-redisplay--face-resolution-cache nil)
         (emacs-redisplay--face-resolution-persistent-cache
          (make-hash-table :test #'equal))
         (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
         (emacs-faces--invalidation-pending nil)
         (emacs-faces--pending-native nil)
         (emacs-redisplay--face-generation 10))
    (puthash used-face t visible)
    (puthash 'r51-visible-window visible text-faces)
    (puthash used-face '(:foreground . red) emacs-redisplay--face-cache)
    (puthash (list used-face 0 nil) '(:foreground red)
             emacs-redisplay--face-resolution-persistent-cache)
    (puthash (list ?x used-face) '(8 . "monospace")
             emacs-redisplay--pixel-font-cache)
    (cl-letf (((symbol-function 'emacs-faces--native-attribute-snapshot)
               (lambda (&rest _args)
                 (ert-fail "non-visible face should skip frame snapshots"))))
      (should (eq 'called
                  (emacs-faces--native-attribute-around
                   (lambda (&rest _args) 'called)
                   face :foreground "orange" nil)))
      (emacs-faces-flush-pending-invalidation))
    (should (= emacs-redisplay--face-generation 10))
    (should (= (hash-table-count emacs-redisplay--face-cache) 1))
    (should (= (hash-table-count
                emacs-redisplay--face-resolution-persistent-cache) 1))
    (should (= (hash-table-count emacs-redisplay--pixel-font-cache) 1))))

(defun emacs-redisplay-test--pinned-native-rows ()
  "Return baked native row names supplied by the test harness.
NELISP_BAKED_PIN_FILE may name the workspace's pin manifest; the test
still checks the face mutator when run without that task-specific file."
  (let ((manifest (getenv "NELISP_BAKED_PIN_FILE")))
    (if (and manifest (file-readable-p manifest))
        (with-temp-buffer
          (insert-file-contents manifest)
          (delq nil
                (mapcar (lambda (line)
                          (let ((name (car (split-string line "[[:space:]]+" t))))
                            (and name (not (string-prefix-p "#" name))
                                 (intern-soft name))))
                        (split-string (buffer-string) "\n" t))))
      '(set-face-attribute))))

(ert-deftest emacs-redisplay-test-no-package-advice-on-pinned-face-setter ()
  "No baked provider in the pin manifest carries package advice."
  (when (fboundp 'advice-mapc)
    (let (package-advice)
      (dolist (function (emacs-redisplay-test--pinned-native-rows))
        (when (fboundp function)
          (advice-mapc
           (lambda (advice _properties)
             (when (and (symbolp advice)
                        (string-match-p "\\`emacs-[[:alnum:]-]+--"
                                        (symbol-name advice)))
               (push (cons function advice) package-advice)))
           function)))
      (should-not package-advice))))

(defvar emacs-redisplay-test--mode-line-counter 0)
(defvar emacs-redisplay-test--mode-line-map nil)
(defvar emacs-redisplay-test--nested-mode-line nil)

(defun emacs-redisplay-test--mode-line-propertized-value ()
  "Return a multi-run status string used by the formatter parity test."
  (let ((text (make-string 80 ?x)) (position 0))
    (while (< position (length text))
      (add-text-properties position (min (length text) (+ position 8))
                           (list 'face (if (= (% (/ position 8) 2) 0)
                                           'mode-line-highlight 'shadow)
                                 'help-echo "status help"
                                 'local-map emacs-redisplay-test--mode-line-map
                                 'mouse-face 'mode-line-highlight)
                           text)
      (setq position (+ position 8)))
    text))

(defun emacs-redisplay-test--mode-line-dynamic-value ()
  "Return an incrementing propertized string for formatter freshness tests."
  (setq emacs-redisplay-test--mode-line-counter
        (1+ emacs-redisplay-test--mode-line-counter))
  (propertize (format "value-%d" emacs-redisplay-test--mode-line-counter)
              'face 'mode-line-emphasis 'help-echo "dynamic help"))

(ert-deftest emacs-redisplay-test-mode-line-span-fast-path-matches-legacy-24-forms ()
  "Optimized public mode-line spans retain text and properties of the legacy path."
  (let* ((buffer (generate-new-buffer " *r39-mode-line-spans*"))
         (window (selected-window))
         (emacs-redisplay-test--mode-line-counter 0)
         (emacs-redisplay-test--mode-line-map (make-sparse-keymap))
         (emacs-redisplay--ml-fast-public-eval t)
         (formats
          (list "literal"
                (propertize "property run" 'help-echo "help"
                            'local-map emacs-redisplay-test--mode-line-map)
                "%b" "%12b" "%5b:%3b" "%%" "%F"
                '(:eval (emacs-redisplay-test--mode-line-dynamic-value))
                '(:eval (emacs-redisplay-test--mode-line-propertized-value))
                '(:eval "eval literal")
                '(:eval "100% literal")
                '(:propertize "hover" help-echo "hover help"
                              local-map emacs-redisplay-test--mode-line-map
                              mouse-face mode-line-highlight)
                '(:propertize (:eval (emacs-redisplay-test--mode-line-dynamic-value))
                              help-echo "outer help" mouse-face mode-line-highlight)
                '(:eval (format-mode-line emacs-redisplay-test--nested-mode-line nil
                                           (selected-window) (current-buffer)))
                '("left" (:eval (emacs-redisplay-test--mode-line-propertized-value))
                  "right")
                '(5 "short") '(-8 "longer than field")
                (list 5 '(:eval (emacs-redisplay-test--mode-line-propertized-value)))
                '(-8 (:propertize "wide styled field" face shadow help-echo "width help"))
                '(mode-line-buffer-identification "%b")
                '((buffer-modified-p) "changed" "clean")
                '((:propertize "nested" face mode-line-emphasis
                               help-echo "nested help") ":" "%3b")
                '(:eval (format-mode-line ("[" (:eval "inner") "]") nil
                                           (selected-window) (current-buffer)))
                '("a" (:propertize ("b" (:eval "c"))
                                   local-map emacs-redisplay-test--mode-line-map)
                  "d")))
         old optimized)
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
          (with-current-buffer buffer
            (insert "r39 buffer")
            (setq emacs-redisplay-test--nested-mode-line
                  '("[" (:eval (emacs-redisplay-test--mode-line-dynamic-value))
                    " " "%5b" "]")))
          (let ((noninteractive nil)
                (emacs-redisplay--ml-optimize-spans nil))
            (setq old
                  (mapcar (lambda (format)
                            (format-mode-line format 'mode-line window buffer))
                          formats)))
          (let ((noninteractive nil)
                (emacs-redisplay--ml-optimize-spans t))
            (setq emacs-redisplay-test--mode-line-counter 0)
            (setq optimized
                  (mapcar (lambda (format)
                            (format-mode-line format 'mode-line window buffer))
                          formats)))
          (should (= (length formats) 24))
          (should (equal old optimized)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-mode-line-constant-cache-refreshes-mutated-properties ()
  "A cached literal subtree stops using the cache after its string gains props."
  (let* ((text (copy-sequence "constant"))
         (format (list text))
         (emacs-redisplay--ml-public t)
         (emacs-redisplay--ml-no-properties nil)
         (emacs-redisplay--ml-optimize-spans t)
         (emacs-redisplay--ml-trace-active nil)
         (emacs-redisplay--ml-risky nil)
         (emacs-redisplay--ml-call-depth 0)
         (emacs-redisplay--ml-element-number 0)
         (emacs-redisplay--ml-constant-cache (make-hash-table :test #'eq)))
    (with-temp-buffer
      (let ((first (emacs-redisplay--ml-spans format (current-buffer) nil 80 0)))
        (should (equal "constant" (caar first)))
        (should (gethash format emacs-redisplay--ml-constant-cache))
        (put-text-property 0 1 'help-echo "changed" text)
        (let* ((second (emacs-redisplay--ml-spans format (current-buffer) nil 80 0))
               (value (get-text-property 0 'help-echo (caar second))))
          (should (equal "changed" value)))))))

(ert-deftest emacs-redisplay-test-simple-eval-face-arguments-preserve-properties ()
  "Simple propertized :eval strings retain GNU face semantics for every FACE mode."
  (let* ((buffer (generate-new-buffer " *r39-mode-line-face-semantics*"))
         (window (selected-window))
         (format '(:eval (emacs-redisplay-test--mode-line-propertized-value)))
         (emacs-redisplay--ml-fast-public-eval t)
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&optional _window) buffer))
                  ((symbol-function 'emacs-window-window-frame)
                   (lambda (&optional _window) nil))
                  ((symbol-function 'emacs-window-window-parameter)
                   (lambda (&rest _args) nil)))
          (with-current-buffer buffer (insert "face test"))
          (dolist (face '(nil t mode-line 1))
            (let* ((emacs-redisplay--ml-optimize-spans t)
                   (fast (emacs-redisplay-format-mode-line format face window buffer)))
              (should (equal 80 (length fast)))
              (pcase face
                ('nil
                 (should (eq 'mode-line-highlight (get-text-property 0 'face fast)))
                 (should (eq 'mode-line-highlight (get-text-property 0 'mouse-face fast))))
                ('t
                 (should (equal '(mode-line-highlight mode-line-active)
                                (get-text-property 0 'face fast)))
                 (should (eq 'mode-line-highlight (get-text-property 0 'mouse-face fast))))
                ('mode-line
                 (should (equal '(mode-line-highlight mode-line)
                                (get-text-property 0 'face fast)))
                 (should (eq 'mode-line-highlight (get-text-property 0 'mouse-face fast))))
                (_ (should-not (text-properties-at 0 fast))))
              (unless (integerp face)
                (should (equal "status help" (get-text-property 0 'help-echo fast)))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-format-mode-line-evaluates-every-call ()
  "Public mode-line formatting evaluates each `:eval' on every call."
  (let* ((buffer (generate-new-buffer " *redisplay-eval-freshness*"))
         (window (selected-window))
         (emacs-redisplay-test--fresh-format-counter 0)
         (format '((:eval
                   (number-to-string
                    (cl-incf emacs-redisplay-test--fresh-format-counter)))))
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

(ert-deftest emacs-redisplay-test-redisplay-multi-line-buffer ()
  "Multi-line buffer fills consecutive rows."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "one\ntwo\nthree"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (string= "one"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0))))
          (should (string= "two"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 1))))
          (should (string= "three"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 2)))))))))

(ert-deftest emacs-redisplay-test-redisplay-truncates-long-line ()
  "Lines wider than the window width are clipped, ending in `$' (truncate-lines = t)."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b (make-string 200 ?x)
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window))
             (width (emacs-window-window-width w)))
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (<= (emacs-redisplay-glyph-row-used row) width))
          ;; Doc 06 E6: a clipped line ends in the `$' truncation marker
          ;; (Emacs TTY convention under `truncate-lines').
          (should (string-match-p "^x+\\$\\'"
                                  (emacs-redisplay-glyph-row-text row))))))))

(ert-deftest emacs-redisplay-test-xcb-wrap-uses-full-window-width ()
  "XCB wraps at the text edge while terminal rows reserve a marker cell."
  (let ((emacs-redisplay-truncate-lines nil)
        (tokens (emacs-redisplay--plain-ascii-tokens "abcdefghij" 1))
        terminal xcb)
    (setq terminal (emacs-redisplay--token-rows tokens 1 11 5)
          xcb (let ((emacs-redisplay--xcb-window-p t))
                (emacs-redisplay--token-rows tokens 1 11 5)))
    (should (= (length terminal) 3))
    (should (= (length xcb) 2))
    (should (equal (emacs-redisplay-glyph-row-text
                    (emacs-redisplay--make-glyph-row
                     :glyphs (car (car terminal)) :used (length (car (car terminal)))))
                   "abcd\\"))
    (should (equal (emacs-redisplay-glyph-row-text
                    (emacs-redisplay--make-glyph-row
                     :glyphs (car (car xcb)) :used (length (car (car xcb)))))
                   "abcde"))))

(ert-deftest emacs-redisplay-test-xcb-native-truncation-row-flags ()
  "Pixel-clipped rows carry logical edge flags; short and exact rows do not."
  (let ((emacs-redisplay--pixel-cell-width 10)
        (emacs-redisplay--pixel-row-capacity 35)
        (emacs-redisplay--pixel-truncation-glyph t)
        (emacs-redisplay--pixel-truncation-width 8)
        (emacs-redisplay--pixel-left-fringe-hidden nil)
        (emacs-redisplay--pixel-right-fringe-hidden nil)
        (emacs-redisplay--xcb-window-p t)
        (emacs-redisplay-truncate-lines t))
    (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
               (lambda (char &optional _face)
                 (cons (if (= char ?W) 15 10) "test"))))
      (cl-labels ((row-for (text direction)
                  (let* ((emacs-redisplay--pixel-paragraph-direction direction)
                         (rows (emacs-redisplay--token-rows
                                (emacs-redisplay--plain-ascii-tokens text 1)
                                1 (1+ (length text)) 80)))
                    (car (last rows)))))
      (let ((ltr (row-for "abcdefgh" 'left-to-right))
            (rtl (row-for "abcdefgh" 'right-to-left))
            (short (row-for "ab" 'left-to-right))
            (exact (row-for "abW" 'left-to-right))
            (over (row-for "abWz" 'left-to-right)))
        (should-not (nth 7 ltr))
        (should (nth 8 ltr))
        (should-not (nth 7 rtl))
        (should (nth 8 rtl))
        (should-not (nth 7 short))
        (should-not (nth 8 short))
        (should-not (nth 7 exact))
        (should-not (nth 8 exact))
        ;; The extra source glyph is off-screen: visible glyphs and their
        ;; legacy row hash stay the same while the logical end flag changes.
        (should (equal (car exact) (car over)))
        (should (= (emacs-redisplay--row-hash (car exact) 3)
                   (emacs-redisplay--row-hash (car over) 3)))
        (should-not (nth 8 exact))
        (should (nth 8 over)))))))

;; A hash above 30 bits makes the products in the hash bignums, whose number
;; depends on the hash values and so changes from build to build.
(ert-deftest emacs-redisplay-test-row-hash-stays-small ()
  "Row hashes keep to 30 bits, and a spliced row hashes like a filled one."
  (cl-letf (((symbol-function 'sxhash-equal)
             (lambda (object) (- most-positive-fixnum (length (format "%S" object))))))
    (let ((emacs-redisplay--nil-padding-cache nil)
          (cells (lambda (text)
                   (vconcat (mapcar (lambda (char)
                                      (emacs-redisplay--mint-glyph
                                       :char char :width 1
                                       :face (if (= (% char 2) 0) 'bold 'italic)))
                                    text)))))
      (dolist (flags '(0 #x40000000 #x80000000 #xC0000000))
        (let ((row (emacs-redisplay--make-glyph-row :glyphs (make-vector 40 nil)))
              (whole (emacs-redisplay--make-glyph-row :glyphs (make-vector 40 nil))))
          (emacs-redisplay--fill-row row (funcall cells "some text here") 40 1 15)
          (setf (emacs-redisplay-glyph-row-hash row)
                (logxor flags (emacs-redisplay-glyph-row-hash row)))
          (emacs-redisplay--fill-spliced-row
           row (funcall cells "some xtext here") 5 40 1 16)
          (emacs-redisplay--fill-row whole (funcall cells "some xtext here") 40 1 16)
          (should (<= 0 (emacs-redisplay-glyph-row-hash whole) #x3FFFFFFF))
          (should (= (emacs-redisplay-glyph-row-hash row)
                     (emacs-redisplay-glyph-row-hash whole))))))))

(ert-deftest emacs-redisplay-test-xcb-plain-source-retains-truncation-flags ()
  "Plain-source rows retain exact and clipped logical edge flags in the matrix."
  (emacs-redisplay-test--with-fresh-world
    (let* ((emacs-redisplay--pixel-cell-width 10)
           (emacs-redisplay--pixel-row-capacity 35)
           (emacs-redisplay--pixel-truncation-glyph ?$)
           (emacs-redisplay--pixel-truncation-width 8)
           (emacs-redisplay--pixel-left-fringe-hidden nil)
           (emacs-redisplay--pixel-right-fringe-hidden nil)
           (handle (emacs-redisplay-init))
           (window (emacs-window-selected-window)))
      (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                 (lambda (_) t))
                ((symbol-function 'emacs-redisplay--measure-pixel-font)
                 (lambda (_char &optional _face _buffer) (cons 10 "test"))))
        (cl-labels
            ((matrix-row (text direction)
               (let ((buffer (generate-new-buffer " *xcb-plain-truncation*")))
                 (unwind-protect
                     (progn
                       (with-current-buffer buffer
                         (insert text)
                         ;; Point past the edge would scroll the line
                         ;; sideways, as `auto-hscroll-mode' does in GNU.
                         (goto-char (point-min))
                         (setq-local truncate-lines t)
                         (setq-local bidi-paragraph-direction direction))
                       (should (emacs-redisplay--plain-source-p
                                buffer 1 (1+ (length text)) nil))
                       (emacs-window-set-window-buffer window buffer)
                       (let* ((matrix (emacs-redisplay-redisplay-window
                                       handle window))
                              (row (emacs-redisplay-glyph-row matrix 0)))
                         (list (emacs-redisplay-glyph-row-direction row)
                               (emacs-redisplay-glyph-row-left-truncated-p row)
                               (emacs-redisplay-glyph-row-right-truncated-p row))))
                   (when (buffer-live-p buffer) (kill-buffer buffer))))))
          ;; Three 10px glyphs fit in 35px; the fourth crosses the threshold.
          (let* ((exact (matrix-row "abc" 'left-to-right))
                 (clipped (matrix-row "abcd" 'left-to-right))
                 (rtl (matrix-row (string #x05D0 #x05D1 #x05D2 #x05D3)
                                  'right-to-left)))
            (should (eq (car exact) 'left-to-right))
            (should-not (nth 2 exact))
            (should (eq (car clipped) 'left-to-right))
            (should-not (nth 1 clipped))
            (should (nth 2 clipped))
            ;; The source-end flag stays logical-right in an RTL paragraph;
            ;; the XCB painter maps it to the visual left fringe.
            (should (eq (car rtl) 'right-to-left))
            (should-not (nth 1 rtl))
            (should (nth 2 rtl))))))))

(ert-deftest emacs-redisplay-test-hscroll-clips-glyphs-at-the-left ()
  "A glyph cut by the left edge keeps the rest of the row in place."
  (let ((narrow (emacs-redisplay--mint-glyph :char ?a :width 1))
        (wide (emacs-redisplay--mint-glyph :char ?漢 :width 2))
        (tall (emacs-redisplay--mint-glyph :char ?漢 :width 2 :pixel-advance 14)))
    (should (equal (emacs-redisplay--clip-left narrow 3 nil) '(2)))
    (should (equal (emacs-redisplay--clip-left wide 2 nil) '(0)))
    ;; A terminal shows the wide character that is cut as a whole.
    (should (eq (cadr (emacs-redisplay--clip-left wide 1 nil)) wide))
    (should (equal (emacs-redisplay--clip-left tall 20 8) '(6)))
    (let ((rest (emacs-redisplay--clip-left tall 8 8)))
      (should (= (car rest) 0))
      (should (= (length (cdr rest)) 1))
      (should (= (emacs-redisplay-glyph-char (cadr rest)) ?\s))
      (should (= (emacs-redisplay-glyph-pixel-advance (cadr rest)) 6)))))

(ert-deftest emacs-redisplay-test-hscroll-marks-hidden-text ()
  "A `$' marks text hidden at the left, two of them in place of a wide glyph."
  (let ((chars (lambda (row)
                 (mapcar (lambda (g) (and g (emacs-redisplay-glyph-char g))) row)))
        (glyph (lambda (char width)
                 (emacs-redisplay--mint-glyph :char char :width width))))
    (should (equal (funcall chars (emacs-redisplay--mark-left-truncation (vector)))
                   '(?$)))
    (should (equal (funcall chars (emacs-redisplay--mark-left-truncation
                                   (vector (funcall glyph ?a 1) (funcall glyph ?b 1))))
                   '(?$ ?b)))
    (should (equal (funcall chars (emacs-redisplay--mark-left-truncation
                                   (vector (funcall glyph ?漢 2) nil
                                           (funcall glyph ?b 1))))
                   '(?$ ?$ ?b)))))

(ert-deftest emacs-redisplay-test-hscroll-of-one-line ()
  "In current-line mode only the line of point has the scroll of the window."
  (let ((emacs-redisplay--hscroll nil))
    (should (= (emacs-redisplay--line-hscroll 5) 0))
    (setq emacs-redisplay--hscroll [7 nil nil 7])
    (should (= (emacs-redisplay--line-hscroll 5) 7))
    (setq emacs-redisplay--hscroll [7 10 20 2])
    (should (equal (mapcar #'emacs-redisplay--line-hscroll '(9 10 19 20))
                   '(2 7 7 2)))))

(ert-deftest emacs-redisplay-test-hscroll-point-fits ()
  "Only a point that cannot reach the right edge is not measured."
  (with-temp-buffer
    (let* ((limit 10)
           (fits (lambda (&optional prefix)
                   (and (emacs-window-builtins--hscroll-point-fits-p
                         (line-beginning-position) (point) limit prefix)
                        t)))
           (after (lambda (text &optional prefix)
                    (erase-buffer) (insert "above\n" text)
                    (save-excursion (insert (make-string 50 ?z) "\n"))
                    (funcall fits prefix)))
           (string (make-string 40 ?x)))
      ;; What follows point does not matter.
      (should (funcall after "short"))
      (should (funcall after ""))
      (should (funcall after "123456789"))
      (should-not (funcall after "1234567890"))
      (should-not (funcall after "12345678" "> "))
      (should-not (funcall after "a\tb"))
      (should-not (funcall after "漢字漢字漢"))
      (should-not (funcall after "\^A\^A\^A\^A"))
      (should-not (funcall after "short" '(space :width 8)))
      (should-not (funcall after (propertize "short" 'display string)))
      (should-not (funcall after (propertize "short" 'invisible 'fold)))
      ;; Overlay strings before the line, in it and at point.
      (dolist (place '((1 7 after-string) (7 7 before-string) (8 9 display)
                       (8 9 invisible) (12 13 before-string)))
        (should (funcall after "short"))
        (overlay-put (make-overlay (nth 0 place) (nth 1 place)) (nth 2 place) string)
        (should-not (funcall fits))
        (remove-overlays)))))

(ert-deftest emacs-redisplay-test-xcb-hscroll-fixed-cell-ascii-row ()
  "Horizontal scroll slices plain LTR fixed-cell rows and keeps source metadata."
  (emacs-redisplay-test--with-fresh-world
    (let* ((emacs-redisplay--pixel-cell-width 10)
           (emacs-redisplay--pixel-row-capacity 50)
           (emacs-redisplay--pixel-truncation-glyph ?$)
           (emacs-redisplay--pixel-truncation-width 8)
           (handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (metric-calls 0)
           (buffer (generate-new-buffer " *xcb-hscroll*")))
      (unwind-protect
          (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                     (lambda (_) t))
                    ((symbol-function 'window-hscroll)
                     (lambda (&optional target)
                       (or (emacs-window-window-parameter target 'ccore-hscroll) 0)))
                    ((symbol-function 'set-window-hscroll)
                     (lambda (target columns)
                       (emacs-window-set-window-parameter
                        target 'ccore-hscroll columns)))
                    ((symbol-function 'emacs-redisplay--measure-pixel-font)
                     (lambda (_char &optional _face)
                       (setq metric-calls (1+ metric-calls))
                       (cons 10 "test"))))
            (with-current-buffer buffer
              (insert "abcdefghijklmnop")
              (setq-local truncate-lines t)
              (setq-local bidi-paragraph-direction 'left-to-right))
            (emacs-window-set-window-buffer window buffer)
            (let* ((before (emacs-redisplay-redisplay-window handle window))
                   (before-row (emacs-redisplay-glyph-row before 0)))
              (should (equal (substring (emacs-redisplay-glyph-row-text before-row) 0 5)
                             "abcde"))
              (setq metric-calls 0)
              (set-window-hscroll window 3)
              (let* ((after (emacs-redisplay-redisplay-window handle window))
                     (row (emacs-redisplay-glyph-row after 0))
                     (glyphs (emacs-redisplay-glyph-row-glyphs row)))
                (should (equal (substring (emacs-redisplay-glyph-row-text row) 0 5)
                               "defgh"))
                (should (emacs-redisplay-glyph-row-left-truncated-p row))
                (should (emacs-redisplay-glyph-row-right-truncated-p row))
                ;; One measurement per distinct glyph proves the hscroll
                ;; predicate and row builder share their metric evidence.
                (should (= metric-calls 16))
                (should (= (emacs-redisplay--effective-buf-pos row (aref glyphs 0)) 4))
                (should (= (emacs-redisplay--effective-buf-pos row (aref glyphs 4)) 8)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-xcb-hscroll-overscroll-short-row-keeps-start-flag ()
  "A nonempty row wholly before hscroll keeps its logical start indicator."
  (emacs-redisplay-test--with-fresh-world
    (let* ((emacs-redisplay--pixel-cell-width 10)
           (emacs-redisplay--pixel-row-capacity 50)
           (emacs-redisplay--pixel-truncation-glyph ?$)
           (emacs-redisplay--pixel-truncation-width 8)
           (handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *xcb-hscroll-short*"))
           (empty-buffer (generate-new-buffer "xcb-hscroll-empty")))
      (unwind-protect
          (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                     (lambda (_) t))
                    ((symbol-function 'window-hscroll)
                     (lambda (&optional target)
                       (or (emacs-window-window-parameter target 'ccore-hscroll) 0)))
                    ((symbol-function 'set-window-hscroll)
                     (lambda (target columns)
                       (emacs-window-set-window-parameter
                        target 'ccore-hscroll columns)))
                    ((symbol-function 'emacs-redisplay--measure-pixel-font)
                     (lambda (_char &optional _face _buffer) (cons 10 "test"))))
            (with-current-buffer buffer
              (insert "abcdefghijkl")
              (setq-local truncate-lines t)
              (setq-local bidi-paragraph-direction 'left-to-right))
            (emacs-window-set-window-buffer window buffer)
            (set-window-hscroll window 16)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (row (emacs-redisplay-glyph-row matrix 0)))
              (should (= (emacs-redisplay-glyph-row-used row) 0))
              (should (emacs-redisplay-glyph-row-left-truncated-p row))
              (should-not (emacs-redisplay-glyph-row-right-truncated-p row)))
            (emacs-window-set-window-buffer window empty-buffer)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (row (emacs-redisplay-glyph-row matrix 0)))
              (should-not (emacs-redisplay-glyph-row-left-truncated-p row))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (when (buffer-live-p empty-buffer) (kill-buffer empty-buffer))))))

(ert-deftest emacs-redisplay-test-xcb-hscroll-metrics-measure-distinct-glyphs-once ()
  "The fixed-cell proof measures each distinct source glyph only once."
  (emacs-redisplay-test--with-fresh-world
    (let ((emacs-redisplay--xcb-window-p t)
          (emacs-redisplay-truncate-lines t)
          (emacs-redisplay--pixel-cell-width 10)
          (calls 0)
          (window (emacs-window-selected-window)))
      (emacs-window-set-window-parameter window 'ccore-hscroll 2)
      (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                 (lambda (_char &optional _face)
                   (setq calls (1+ calls))
                   (cons 10 "test"))))
        (should (= 2 (emacs-redisplay--plain-hscroll-offset
                      window "aabbaa" nil 1 (make-hash-table :test 'eql))))
        (should (= calls 2))))))

(ert-deftest emacs-redisplay-test-redisplay-tab-expands ()
  "TAB is expanded to spaces up to the next tab stop."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "a\tb"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (text (emacs-redisplay-glyph-row-text row)))
          ;; "a", spaces filling to col 8, "b" → 9 chars used, last is "b".
          (should (eq ?a (aref text 0)))
          (should (eq ?b (aref text (1- (length text)))))
          (should (string-match-p "^a +b$" text)))))))

(ert-deftest emacs-redisplay-test-redisplay-window-narrow-region ()
  "Smaller window width forces narrower row, truncated with a `$' marker."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcdef"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (setf (emacs-window-total-cols  w) 4)
        (setf (emacs-window-total-lines w) 2)
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (= 4 (emacs-redisplay-glyph-matrix-width m)))
          (should (<= (emacs-redisplay-glyph-row-used row) 4))
          ;; "abcdef" clipped to a 4-cell window: 3 chars + `$' marker.
          (should (string= "abc$"
                           (emacs-redisplay-glyph-row-text row))))))))

(ert-deftest emacs-redisplay-test-native-scrollbar-reserves-body-only ()
  "A native scrollbar reservation rebuilds body rows, not mode-line width."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcdefghijklmnopqrst"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (setf (emacs-window-total-cols w) 10
              (emacs-window-total-lines w) 3)
        (emacs-window-set-window-buffer w b)
        (let* ((before (emacs-redisplay-redisplay-window h w))
               (before-fp (emacs-redisplay-glyph-matrix-fingerprint before)))
          (emacs-window-set-window-parameter
           w 'emacs-redisplay-native-body-columns-reserved 2)
          (should (= 2 (emacs-window-window-parameter
                        w 'emacs-redisplay-native-body-columns-reserved)))
          (let* ((after (emacs-redisplay-redisplay-window h w))
                 (body (emacs-redisplay-glyph-row after 0))
                 (mode (emacs-redisplay-glyph-row after 2)))
            (should (= 10 (emacs-redisplay-glyph-matrix-width after)))
            (should-not (equal before-fp
                               (emacs-redisplay-glyph-matrix-fingerprint after)))
            (should (string= "abcdefg$"
                             (emacs-redisplay-glyph-row-text body)))
            (should (= 10 (length (emacs-redisplay-glyph-row-text mode))))))))))

(ert-deftest emacs-redisplay-test-redisplay-window-start-offsets-display ()
  "Setting window-start past line 1 starts display from later position."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta\ngamma"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-window-set-window-start w 7) ;; "beta"
        (let* ((m (emacs-redisplay-redisplay-window h w)))
          (should (string= "beta"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0))))
          (should (string= "gamma"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 1)))))))))

;; --- Phase 3.C.1 gate #2: window scroll re-fill after redisplay ---

(ert-deftest emacs-redisplay-test-scroll-after-redisplay-shifts-row-content ()
  "Changing window-start after redisplay #1 makes redisplay #2 re-fill rows."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta\ngamma\ndelta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        ;; Initial state: window-start = 1 → row 0 is "alpha".
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (string= "alpha"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0)))))
        ;; Now scroll: window-start = 7 (= start of "beta").
        (emacs-window-set-window-start w 7)
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (string= "beta"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0))))
          (should (string= "gamma"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 1)))))))))

(ert-deftest emacs-redisplay-test-scroll-back-restores-row-content ()
  "Scrolling away then back rebuilds the original visible region."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta\ngamma\ndelta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-redisplay-redisplay-window h w)
        ;; Scroll to "beta", then back to "alpha".
        (emacs-window-set-window-start w 7)
        (emacs-redisplay-redisplay-window h w)
        (emacs-window-set-window-start w 1)
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (string= "alpha"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 0))))
          (should (string= "beta"
                           (emacs-redisplay-glyph-row-text
                            (emacs-redisplay-glyph-row m 1)))))))))

(ert-deftest emacs-redisplay-test-backward-point-scrolls-selected-window-only ()
  "A point moved above the viewport is revealed without moving peer windows."
  (emacs-redisplay-test--with-fresh-world
    (let ((content (mapconcat (lambda (n) (format "%02d row\n" n))
                              (number-sequence 1 75) "")))
      (emacs-redisplay-test--with-buffer b content
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window))
               (end-point (1+ (length content)))
               (middle-start (1+ (string-match "43 row\n" content)))
               (middle-point (+ middle-start 4)))
          (setf (emacs-window-total-cols w) 60
                (emacs-window-total-lines w) 8)
          (emacs-window-set-window-buffer w b)
          (emacs-window-set-window-point w 1)
          (let ((m (emacs-redisplay-redisplay-window h w)))
            (should (= 1 (emacs-window-start w)))
            (should (string-prefix-p
                     "01 row"
                     (emacs-redisplay-glyph-row-text
                      (emacs-redisplay-glyph-row m 0)))))
          (emacs-window-set-window-point w end-point)
          (let ((m (emacs-redisplay-redisplay-window h w)))
            (should (> (emacs-window-start w) 1))
            (should (consp (emacs-redisplay-glyph-matrix-cursor m))))
          (emacs-window-set-window-point w middle-point)
          (let ((m (emacs-redisplay-redisplay-window h w)))
            (should (= middle-start (emacs-window-start w)))
            (should (string-prefix-p
                     "43 row"
                     (emacs-redisplay-glyph-row-text
                      (emacs-redisplay-glyph-row m 0))))
            (should (equal '(0 . 4)
                           (emacs-redisplay-glyph-matrix-cursor m))))
          (emacs-window-set-window-point w 1)
          (let ((m (emacs-redisplay-redisplay-window h w)))
            (should (= 1 (emacs-window-start w)))
            (should (string-prefix-p
                     "01 row"
                     (emacs-redisplay-glyph-row-text
                      (emacs-redisplay-glyph-row m 0)))))
          (let ((peer (emacs-window-split-window w)))
            (setf (emacs-window-total-lines peer) 6)
            (emacs-window-set-window-point peer end-point)
            (emacs-window-set-window-start peer end-point)
            (nelisp-ec-with-current-buffer b
              (nelisp-ec-goto-char end-point))
            (emacs-redisplay-redisplay-window h peer)
            (let ((peer-start (emacs-window-start peer)))
              (should (> peer-start 1))
              (nelisp-ec-with-current-buffer b
                (nelisp-ec-goto-char 1))
              (emacs-redisplay-redisplay-window h peer)
              (should (= peer-start (emacs-window-start peer))))))))))

(ert-deftest emacs-redisplay-test-scroll-after-redisplay-marks-rows-dirty ()
  "Scroll mutates window-start so the fingerprint changes and rows dirty."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta\ngamma\ndelta"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          ;; Scroll → fingerprint must invalidate.
          (emacs-window-set-window-start w 7)
          (emacs-redisplay-redisplay-window h w)
          (should (> (emacs-redisplay-flush-frame h fr) 0)))))))

(ert-deftest emacs-redisplay-test-redisplay-cursor-position ()
  "Cursor (ROW . COL) is computed from window-point."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc\ndef"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-window-set-window-point w 6) ;; "e" of "def"
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (cur (emacs-redisplay-glyph-matrix-cursor m)))
          (should (consp cur))
          (should (= 1 (car cur)))
          (should (= 1 (cdr cur))))))))

;;; D. dirty tracking / diff redraw / trigger handlers (7 tests)

(ert-deftest emacs-redisplay-test-mark-window-dirty-drops-cache ()
  "mark-window-dirty drops only the targeted matrix; nil if uncached."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (should-not (emacs-redisplay-mark-window-dirty h w))
        (emacs-redisplay-redisplay-window h w)
        (should (emacs-redisplay-glyph-matrix h w))
        (should (eq t (emacs-redisplay-mark-window-dirty h w)))
        (should-not (emacs-redisplay-glyph-matrix h w))))))

(ert-deftest emacs-redisplay-test-mark-frame-dirty-clears-all ()
  "mark-frame-dirty drops every cached entry."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-redisplay-redisplay-window h w)
        (should (= 1 (emacs-redisplay-mark-frame-dirty h)))
        (should-not (emacs-redisplay-glyph-matrix h w))))))

(ert-deftest emacs-redisplay-test-redisplay-rebuilds-after-dirty ()
  "After mark-window-dirty, redisplay rebuilds a fresh matrix."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((m1 (emacs-redisplay-redisplay-window h w)))
          (emacs-redisplay-mark-window-dirty h w)
          (let ((m2 (emacs-redisplay-redisplay-window h w)))
            (should-not (eq m1 m2))
            (should (string= "alpha"
                             (emacs-redisplay-glyph-row-text
                              (emacs-redisplay-glyph-row m2 0))))))))))

(ert-deftest emacs-redisplay-test-redisplay-unchanged-row-skips-flush ()
  "A second identical redisplay leaves row dirty bits clear."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "stable"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (should (> (emacs-redisplay-flush-frame h fr) 0))
          (emacs-redisplay-redisplay-window h w)
          (should (= 0 (emacs-redisplay-flush-frame h fr))))))))

(ert-deftest emacs-redisplay-test-redisplay-fingerprint-stamps-matrix ()
  "After redisplay, the matrix carries a non-nil fingerprint slot."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "fp"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((m (emacs-redisplay-redisplay-window h w)))
          (should (emacs-redisplay-glyph-matrix-fingerprint m)))))))

(ert-deftest emacs-redisplay-test-redisplay-short-circuits-on-equal-fingerprint ()
  "When inputs are unchanged, redisplay skips rebuild — every row stays nil."
  ;; Setup: redisplay once, flush (clears dirty bits), record cursor identity,
  ;; redisplay again on the unchanged buffer.  The second call must NOT raise
  ;; any dirty bit because it short-circuits.
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "short-circuit"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (dirty (emacs-redisplay-glyph-matrix-dirty-set m)))
            (dotimes (r (length dirty))
              (should-not (aref dirty r)))))))))

(ert-deftest emacs-redisplay-test-redisplay-rebuilds-when-buffer-grows ()
  "Buffer-size change invalidates the fingerprint and forces rebuild."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "ab"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((nelisp-ec--current-buffer b))
            (nelisp-ec-goto-char 3)
            (nelisp-ec-insert "c"))
          (emacs-redisplay-redisplay-window h w)
          ;; Some row must be dirty (= row containing the change).
          (should (> (emacs-redisplay-flush-frame h fr) 0)))))))

(ert-deftest emacs-redisplay-test-redisplay-changed-row-flushes-again ()
  "A changed row hash is marked dirty on the next redisplay pass."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "before"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((nelisp-ec--current-buffer b))
            (nelisp-ec-delete-region 1 (1+ (length "before")))
            (nelisp-ec-insert "after"))
          (emacs-redisplay-redisplay-window h w)
          (should (> (emacs-redisplay-flush-frame h fr) 0))
          (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                 (row (aref canvas 0)))
            (should (eq ?a (car (aref row 0))))))))))

;; --- Phase 3.C.1 gate #1: text-property face change → dirty propagation ---

(ert-deftest emacs-redisplay-test-face-change-after-redisplay-marks-row-dirty ()
  "put-text-property-after-redisplay invalidates the cached fingerprint."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "abcd"
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          ;; Clear dirty bits via a simulated flush (mark all nil).
          (let* ((m (emacs-redisplay-glyph-matrix h w))
                 (dirty (emacs-redisplay-glyph-matrix-dirty-set m)))
            (dotimes (r (length dirty)) (aset dirty r nil)))
          ;; Now mutate a text-property face — same buffer size + point.
          (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
          (emacs-redisplay-redisplay-window h w)
          (let* ((m (emacs-redisplay-glyph-matrix h w))
                 (dirty (emacs-redisplay-glyph-matrix-dirty-set m)))
            ;; Row 0 holds "abcd" — its hash must have changed.
            (should (aref dirty 0))))))))

(ert-deftest emacs-redisplay-test-face-change-after-redisplay-flushes-new-sgr ()
  "Changing a `face' property after redisplay re-emits the new SGR escape."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "abcd"
        (emacs-redisplay-test--with-capture
          (let* ((bk (emacs-tui-backend-init))
                 (fr (emacs-tui-backend-frame-create bk "frm"))
                 (h  (emacs-redisplay-init (list :backend bk)))
                 (w  (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (emacs-redisplay-redisplay-window h w)
            (emacs-redisplay-flush-frame h fr)
            (setq emacs-redisplay-test--captured "")
            (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
            (emacs-redisplay-redisplay-window h w)
            (should (> (emacs-redisplay-flush-frame h fr) 0))
            ;; SGR 31 = ANSI red foreground.
            (should (string-match-p "\e\\[[^m]*31[^m]*m"
                                    emacs-redisplay-test--captured))))))))

(ert-deftest emacs-redisplay-test-remove-text-property-also-marks-row-dirty ()
  "remove-text-properties bumps modified-tick so dirty propagates."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "abcd"
        (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (let* ((m (emacs-redisplay-glyph-matrix h w))
                 (dirty (emacs-redisplay-glyph-matrix-dirty-set m)))
            (dotimes (r (length dirty)) (aset dirty r nil)))
          (emacs-buffer-remove-text-properties 2 3 '(face) b)
          (emacs-redisplay-redisplay-window h w)
          (let* ((m (emacs-redisplay-glyph-matrix h w))
                 (dirty (emacs-redisplay-glyph-matrix-dirty-set m)))
            (should (aref dirty 0))))))))

;; --- Phase 3.B.6 row-incremental rebuild: skip path correctness ---

(ert-deftest emacs-redisplay-test-row-incremental-skips-unchanged-rows ()
  "Single-line edit: only the changed row is rebuilt, others reuse glyphs."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta\ngamma\ndelta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window))
             (rebuild-count 0))
        (emacs-window-set-window-buffer w b)
        (emacs-redisplay-redisplay-window h w)
        ;; Spy on --clear-row to count actual row rebuilds.
        (advice-add 'emacs-redisplay--clear-row :before
                    (lambda (&rest _) (cl-incf rebuild-count)))
        (unwind-protect
            (progn
              ;; Edit only line 1 ("beta" → "betaX").
              (let ((nelisp-ec--current-buffer b))
                (nelisp-ec-goto-char 11) ;; end of "beta"
                (nelisp-ec-insert "X"))
              (setq rebuild-count 0)
              (emacs-redisplay-redisplay-window h w)
              ;; Only row 1 should have been cleared+rebuilt; row 0/2/3
              ;; reuse cached glyphs.  Mode-line row may also be cleared
              ;; (cache miss on first call after dim change), but normal
              ;; static buffer keeps it stable.
              (should (<= rebuild-count 2)))
          (advice-remove 'emacs-redisplay--clear-row
                         (lambda (&rest _) (cl-incf rebuild-count))))))))

(ert-deftest emacs-redisplay-test-row-incremental-shifts-buf-pos-via-pos-delta ()
  "After insert before a row, glyph effective-buf-pos reflects the shift."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row1 (emacs-redisplay-glyph-row m 1))
               (row1-glyph0 (aref (emacs-redisplay-glyph-row-glyphs row1) 0))
               (orig-bp (emacs-redisplay-glyph-buf-pos row1-glyph0)))
          ;; Insert at start (= shifts buffer positions for row 1 by +1).
          (let ((nelisp-ec--current-buffer b))
            (nelisp-ec-goto-char 1)
            (nelisp-ec-insert "X"))
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row1 (emacs-redisplay-glyph-row m 1))
                 (row1-glyph0 (aref (emacs-redisplay-glyph-row-glyphs row1) 0))
                 (eff-bp (emacs-redisplay--effective-buf-pos row1 row1-glyph0)))
            ;; Effective position must reflect the +1 shift.
            (should (= (1+ orig-bp) eff-bp))))))))

(ert-deftest emacs-redisplay-test-text-tick-bumps-on-insert ()
  "Phase 3.B.7: nelisp-ec-insert advice bumps emacs-buffer text-tick."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let ((tick0 (emacs-buffer-buffer-text-tick b)))
        (let ((nelisp-ec--current-buffer b))
          (nelisp-ec-goto-char 4)
          (nelisp-ec-insert "d"))
        (should (> (emacs-buffer-buffer-text-tick b) tick0))))))

(ert-deftest emacs-redisplay-test-text-tick-unchanged-by-text-property ()
  "Phase 3.B.7: text-property mutation does NOT bump text-tick."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (let ((tick0 (emacs-buffer-buffer-text-tick b)))
        (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
        (should (= (emacs-buffer-buffer-text-tick b) tick0))))))

(ert-deftest emacs-redisplay-test-buffer-string-cache-hits-on-stable-tick ()
  "Phase 3.B.7: cached buffer-string is reused when text-tick is stable."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha"
      (let* ((h (emacs-redisplay-init))
             (n-bs 0))
        (advice-add 'emacs-redisplay--buffer-string :before
                    (lambda (&rest _) (cl-incf n-bs)))
        (unwind-protect
            (progn
              (emacs-redisplay--cached-buffer-string h b)
              (should (= 1 n-bs))
              ;; Same buffer + same tick → reuse cached.
              (emacs-redisplay--cached-buffer-string h b)
              (should (= 1 n-bs))
              (emacs-redisplay--cached-buffer-string h b)
              (should (= 1 n-bs)))
          (advice-remove 'emacs-redisplay--buffer-string
                         (lambda (&rest _) (cl-incf n-bs))))))))

(ert-deftest emacs-redisplay-test-buffer-string-cache-misses-after-edit ()
  "Phase 3.B.7: cache key includes text-tick; edit invalidates it."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha"
      (let* ((h (emacs-redisplay-init))
             (s1 (emacs-redisplay--cached-buffer-string h b)))
        (let ((nelisp-ec--current-buffer b))
          (nelisp-ec-goto-char 6)
          (nelisp-ec-insert "X"))
        (let ((s2 (emacs-redisplay--cached-buffer-string h b)))
          (should-not (string= s1 s2))
          (should (string= "alphaX" s2)))))))

(ert-deftest emacs-redisplay-test-row-incremental-cursor-after-shift ()
  "cursor-for-point lands correctly even after a skip-path row shift."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-redisplay-redisplay-window h w)
        (let ((nelisp-ec--current-buffer b))
          (nelisp-ec-goto-char 1)
          (nelisp-ec-insert "X"))
        ;; Place cursor on "e" of "beta" (now at pos 9 after insert).
        (emacs-window-set-window-point w 9)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (cur (emacs-redisplay-glyph-matrix-cursor m)))
          ;; Row 1 column 1 = "e" of "beta".
          (should (consp cur))
          (should (= 1 (car cur)))
          (should (= 1 (cdr cur))))))))

(ert-deftest emacs-redisplay-test-force-mode-line-update-redraws-mode-line ()
  "force-mode-line-update makes an unchanged mode-line row flush again."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "body"
      (emacs-buffer-set-buffer-local-value 'mode-line-format b " ML:%b ")
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (setf (emacs-window-total-lines w) 3)
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (should (> (emacs-redisplay-flush-frame h fr) 0))
          (emacs-redisplay-redisplay-window h w)
          (should (= 0 (emacs-redisplay-flush-frame h fr)))
          (should (eq t (emacs-redisplay-force-mode-line-update h nil w)))
          (emacs-redisplay-redisplay-window h w)
          (should (> (emacs-redisplay-flush-frame h fr) 0))
          (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                 (row (aref canvas 2))
                 (text (apply #'string
                              (cl-loop for i below 7
                                       collect (car (aref row i))))))
            (should (string= " ML:rd-" text))))))))

(ert-deftest emacs-redisplay-test-redraw-display-invalidates-all-windows ()
  "redraw-display drops cached matrices and runs a full redisplay pass."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((m1 (emacs-redisplay-redisplay-window h w)))
          (should (= 1 (emacs-redisplay-redraw-display h)))
          (let ((m2 (emacs-redisplay-glyph-matrix h w)))
            (should (emacs-redisplay-glyph-matrix-p m2))
            (should-not (eq m1 m2))))))))

;;; E. backend wiring + cursor (4 tests)

(ert-deftest emacs-redisplay-test-flush-frame-writes-to-canvas ()
  "flush-frame draws into the TUI backend's canvas."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hi"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (let ((emitted (emacs-redisplay-flush-frame h fr)))
            (should (> emitted 0))
            ;; Backend canvas should now contain "h" + "i" as the first
            ;; two cells of row 0.
            (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                   (row (aref canvas 0)))
              (should (eq ?h (car (aref row 0))))
              (should (eq ?i (car (aref row 1)))))
            (should (string-match-p (regexp-quote "h")
                                    emacs-redisplay-test--captured))))))))

(ert-deftest emacs-redisplay-test-flush-frame-without-backend-noop ()
  "flush-frame returns 0 when no backend is wired."
  (let ((h (emacs-redisplay-init)))
    (should (= 0 (emacs-redisplay-flush-frame h nil)))))

(ert-deftest emacs-redisplay-test-set-cursor-emits-cup ()
  "set-cursor delegates to backend cursor-show, emitting CUP."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc\ndef"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-window-set-window-point w 6) ;; row=1 col=1
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (emacs-redisplay-set-cursor h fr w)
          (should (string-match-p "\e\\[" emacs-redisplay-test--captured)))))))

(ert-deftest emacs-redisplay-test-redisplay-pass-counts-windows ()
  "redisplay returns the count of leaf windows visited."
  (emacs-redisplay-test--with-fresh-world
    (let* ((h (emacs-redisplay-init))
           (w1 (emacs-window-selected-window)))
      (emacs-window-set-window-buffer
       w1 (nelisp-ec-generate-new-buffer "t1"))
      (emacs-window-set-window-buffer
       (emacs-window-split-window)
       (nelisp-ec-generate-new-buffer "t2"))
      (let ((count (emacs-redisplay-redisplay h)))
        (should (= 2 count))))))

;;; F. cross-cutting (4 tests)

(ert-deftest emacs-redisplay-test-redisplay-rejects-non-window ()
  "redisplay-window signals on non-emacs-window argument."
  (let ((h (emacs-redisplay-init)))
    (should-error (emacs-redisplay-redisplay-window h 'not-a-window)
                  :type 'wrong-type-argument)))

(ert-deftest emacs-redisplay-test-glyph-matrix-nil-before-redisplay ()
  "glyph-matrix returns nil for a window with no cached matrix."
  (emacs-redisplay-test--with-fresh-world
    (let ((h (emacs-redisplay-init))
          (w (emacs-window-selected-window)))
      (should-not (emacs-redisplay-glyph-matrix h w)))))

(ert-deftest emacs-redisplay-test-overlay-face-applies ()
  "Overlay face is merged into the glyph face slot.
We mock the overlay accessor trio so the test exercises the redisplay
merge logic without depending on the upstream `nelisp-ovly' storage
layer (which only accepts raw Emacs buffers, not `nelisp-ec-buffer')."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (let ((mock-ov 'mock-overlay))
        (cl-letf (((symbol-function 'emacs-redisplay--overlays-in)
                   (lambda (_beg _end &optional _buffer) (list mock-ov)))
                  ((symbol-function 'emacs-redisplay--ovly-bounds)
                   (lambda (ov)
                     (when (eq ov mock-ov) (cons 2 4))))
                  ((symbol-function 'emacs-redisplay--ovly-prop)
                   (lambda (ov prop)
                     (when (and (eq ov mock-ov) (eq prop 'face))
                       'highlight))))
          (let* ((h  (emacs-redisplay-init))
                 (w  (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (let* ((m (emacs-redisplay-redisplay-window h w))
                   (row (emacs-redisplay-glyph-row m 0))
                   (vec (emacs-redisplay-glyph-row-glyphs row)))
              ;; "b" (pos 2) = 2nd glyph, "c" (pos 3) = 3rd glyph
              ;; should carry the overlay face.  "a" + "d" should not.
              (should-not (emacs-redisplay-glyph-face (aref vec 0)))
              (should (let ((f (emacs-redisplay-glyph-face (aref vec 1))))
                        (or (eq f 'highlight)
                            (and (listp f) (memq 'highlight f)))))
              (should (let ((f (emacs-redisplay-glyph-face (aref vec 2))))
                        (or (eq f 'highlight)
                            (and (listp f) (memq 'highlight f))))))))))))
;;; H'. mouse-face (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-mouse-face-text-property ()
  "A `mouse-face' text property is copied into the glyph mouse-face slot."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (emacs-buffer-put-text-property 2 3 'mouse-face 'highlight b)
      (let* ((h (emacs-redisplay-init))
             (g (emacs-redisplay-text-to-glyphs h b)))
        ;; pos 2 = "b" = glyph 1 carries mouse-face; neighbours do not
        (should-not (emacs-redisplay-glyph-mouse-face (aref g 0)))
        (should (eq 'highlight (emacs-redisplay-glyph-mouse-face (aref g 1))))
        (should-not (emacs-redisplay-glyph-mouse-face (aref g 2)))))))

(ert-deftest emacs-redisplay-test-mouse-face-overlay ()
  "Overlay `mouse-face' is merged into the glyph mouse-face slot.
Mocks the overlay accessor trio (as the overlay-face test does) so the
merge is exercised without the upstream `nelisp-ovly' storage layer."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (let ((mock-ov 'mock-overlay))
        (cl-letf (((symbol-function 'emacs-redisplay--overlays-in)
                   (lambda (_beg _end &optional _buffer) (list mock-ov)))
                  ((symbol-function 'emacs-redisplay--ovly-bounds)
                   (lambda (ov) (when (eq ov mock-ov) (cons 2 4))))
                  ((symbol-function 'emacs-redisplay--ovly-prop)
                   (lambda (ov prop)
                     (when (and (eq ov mock-ov) (eq prop 'mouse-face))
                       'highlight))))
          (let* ((h (emacs-redisplay-init))
                 (w (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (let* ((m   (emacs-redisplay-redisplay-window h w))
                   (row (emacs-redisplay-glyph-row m 0))
                   (vec (emacs-redisplay-glyph-row-glyphs row)))
              ;; overlay spans pos 2..4 ("b","c") = glyphs 1,2
              (should-not (emacs-redisplay-glyph-mouse-face (aref vec 0)))
              (should (eq 'highlight
                          (emacs-redisplay-glyph-mouse-face (aref vec 1))))
              (should (eq 'highlight
                          (emacs-redisplay-glyph-mouse-face (aref vec 2)))))))))))

(ert-deftest emacs-redisplay-test-mouse-face-overlay-overrides-text-property ()
  "An overlay `mouse-face' overrides the text-property mouse-face by priority."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (emacs-buffer-put-text-property 2 3 'mouse-face 'from-text b)
      (let ((mock-ov 'mock-overlay))
        (cl-letf (((symbol-function 'emacs-redisplay--overlays-in)
                   (lambda (_beg _end &optional _buffer) (list mock-ov)))
                  ((symbol-function 'emacs-redisplay--ovly-bounds)
                   (lambda (ov) (when (eq ov mock-ov) (cons 2 3))))
                  ((symbol-function 'emacs-redisplay--ovly-prop)
                   (lambda (ov prop)
                     (when (and (eq ov mock-ov) (eq prop 'mouse-face))
                       'from-overlay))))
          (let* ((h (emacs-redisplay-init))
                 (w (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (let* ((m   (emacs-redisplay-redisplay-window h w))
                   (row (emacs-redisplay-glyph-row m 0))
                   (vec (emacs-redisplay-glyph-row-glyphs row)))
              (should (eq 'from-overlay
                          (emacs-redisplay-glyph-mouse-face (aref vec 1)))))))))))

;;; H''. display property — (space ...) stretch (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-display-space-width ()
  "A `(space :width N)' display property makes the glyph N cells wide."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "aX"
      (emacs-buffer-put-text-property 1 2 'display '(space :width 5) b)
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (vec (emacs-redisplay-glyph-row-glyphs row)))
          ;; pos 1 ("a") becomes a 5-cell blank stretch; "X" follows at col 5.
          ;; A terminal has no stretch glyph: GNU's produce_stretch_glyph
          ;; (xdisp.c) appends one blank glyph per column there.
          (dotimes (column 5)
            (should (= 1 (emacs-redisplay-glyph-width (aref vec column))))
            (should (eq ?\s (emacs-redisplay-glyph-char (aref vec column)))))
          ;; the resolved spec is normalized to a list of specs
          (should (emacs-redisplay-glyph-display-spec (aref vec 0)))
          (should (eq ?X (emacs-redisplay-glyph-char (aref vec 5)))))))))

(ert-deftest emacs-redisplay-test-display-space-align-to ()
  "A `(space :align-to C)' display property stretches to column C."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abZ"
      ;; space spec on pos 3 ("Z"), which lays out at col 2 -> stretch to
      ;; col 8 = width 6
      (emacs-buffer-put-text-property 3 4 'display '(space :align-to 8) b)
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (vec (emacs-redisplay-glyph-row-glyphs row)))
          (should (eq ?a (emacs-redisplay-glyph-char (aref vec 0))))
          (should (eq ?b (emacs-redisplay-glyph-char (aref vec 1))))
          ;; One blank glyph per column, as GNU's terminal matrix has.
          (cl-loop for column from 2 below 8
                   do (should (= 1 (emacs-redisplay-glyph-width (aref vec column))))
                   (should (eq ?\s (emacs-redisplay-glyph-char (aref vec column))))))))))

(ert-deftest emacs-redisplay-test-display-space-pixel-metrics ()
  "GUI stretches keep their requested pixel advance and pixel alignment."
  (should (equal '(2 . 17)
                 (emacs-redisplay--space-display-width
                  '((space :width (17))) 1 nil 10)))
  (should (equal '(2 . 20)
                 (emacs-redisplay--space-display-width
                  '((space :width 2)) 1 nil 10)))
  (should (equal '(2 . 15)
                 (emacs-redisplay--space-display-width
                  '((space :width 1.5)) 1 nil 10)))
  (should (equal '(2 . 19)
                 (emacs-redisplay--space-display-width
                  '((space :align-to (29))) 1 10 10)))
  (should (equal '(2 . 20)
                 (emacs-redisplay--space-display-width
                  '((space :align-to 3)) 1 10 10)))
  (should (equal '(1 . 0)
                 (emacs-redisplay--space-display-width
                  '((space :align-to (5))) 1 10 10)))
  (should (equal '(1 . 0)
                 (emacs-redisplay--space-display-width
                  '((space :align-to (10))) 1 10 10)))
  (should (equal '(1 . 0)
                 (emacs-redisplay--space-display-width
                  '((space :width (0))) 1 10 10)))
  (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
             (lambda (_char _face) '(10 . "Test Sans"))))
    (should (equal '(2 . 20)
                   (emacs-redisplay--space-display-width
                    '((space :relative-width 2)) 1 nil 10 ?X 'default))))
  (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
             (lambda (_char _face) nil)))
    (should (equal '(2 . 20)
                   (emacs-redisplay--space-display-width
                    '((space :relative-width 2)) 1 nil 10 ?X 'default))))
  ;; Without a GUI cell metric, retain the established terminal cell rules.
  (should (= 17 (emacs-redisplay--space-display-width
                 '((space :width 17)) 1))))

(ert-deftest emacs-redisplay-test-display-space-align-to-walk-is-bounded ()
  "Alignment display specs terminate the source token walk in all rows."
  (dolist (spec '((space :align-to 10)
                  (space :align-to (+ left 10))
                  (space :align-to (- right 5))
                  (space :align-to center)))
    (with-temp-buffer
      (insert "ab cd")
      (put-text-property 3 4 'display spec)
      (let ((emacs-redisplay--pixel-cell-width 9)
            (emacs-redisplay--pixel-row-capacity 720))
        (with-timeout (1 (ert-fail (format "alignment walk timed out: %S" spec)))
          (should (= 5 (length
                        (emacs-redisplay--display-tokens
                         (buffer-string) 1 (current-buffer) nil)))))))))

(ert-deftest emacs-redisplay-test-display-space-symbolic-align-to-matches-columns ()
  "Symbolic right and center alignment use the logical row width."
  (let ((emacs-redisplay--pixel-cell-width 9)
        (emacs-redisplay--pixel-row-capacity 720))
    (should (equal '(10 . 90)
                   (emacs-redisplay--space-display-width
                    '(space :align-to 10) 0 0 9)))
    (should (equal '(10 . 90)
                   (emacs-redisplay--space-display-width
                    '(space :align-to (+ left 10)) 0 0 9)))
    (should (equal '(75 . 675)
                   (emacs-redisplay--space-display-width
                    '(space :align-to (- right 5)) 0 0 9)))
    (should (equal '(40 . 360)
                   (emacs-redisplay--space-display-width
                    '(space :align-to center) 0 0 9)))))

(ert-deftest emacs-redisplay-test-pixel-tab-advance-after-stretch ()
  "GUI tabs use rendered x and skip a stop with less than one font space."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "x"
      (let ((emacs-redisplay--pixel-cell-width 10)
            (emacs-redisplay-default-tab-width 3)
            (emacs-redisplay--token-pixel-x 10))
        (let ((laid (emacs-redisplay--string-tokens "\t" 1 nil nil b nil 1)))
          ;; At x=10 the next 30px stop is two spaces away.
          (should (= 3 (cdr laid)))
          (should (= 30 emacs-redisplay--token-pixel-x)))
        (let ((emacs-redisplay--token-pixel-x 21))
          (emacs-redisplay--string-tokens "\t" 1 nil nil b nil 1)
          ;; Nine pixels remain to the next stop, so GNU skips that stop.
          (should (= 60 emacs-redisplay--token-pixel-x)))))))

(ert-deftest emacs-redisplay-test-space-stretch-pixel-fallback ()
  "A GUI stretch without font metrics falls back to nominal cell pixels."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "x"
      (emacs-buffer-put-text-property 1 2 'display '(space) b)
      (let ((emacs-redisplay--pixel-cell-width 10))
        (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                   (lambda (&rest _) nil)))
          (let* ((tokens (emacs-redisplay--display-tokens "x" 1 b nil))
                 (glyph (car tokens)))
            (should (= 1 (emacs-redisplay-glyph-width glyph)))
            (should (= 10 (emacs-redisplay-glyph-pixel-advance glyph)))))))))

(ert-deftest emacs-redisplay-test-plain-long-line-does-not-scan-pixel-prefix ()
  "Ordinary GUI text does not rescan prior glyphs for stretch alignment."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "plain"
      (let ((emacs-redisplay--pixel-cell-width 10))
        (cl-letf (((symbol-function
                    'emacs-redisplay--reversed-token-pixel-width)
                   (lambda (&rest _)
                     (ert-fail "Plain text triggered a pixel-prefix scan"))))
          (should
           (= 512
              (length (emacs-redisplay--display-tokens
                       (make-string 512 ?x) 1 b nil)))))))))

(ert-deftest emacs-redisplay-test-display-non-space-keeps-char ()
  "A non-`(space ...)' display spec is stored but does not change layout.
Image/slice specs need backend glyph support (later increment); the
char width and codepoint must stay intact so they do not regress."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "aX"
      (emacs-buffer-put-text-property 1 2 'display '(image :file "x.png") b)
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (vec (emacs-redisplay-glyph-row-glyphs row)))
          (should (= 1 (emacs-redisplay-glyph-width (aref vec 0))))
          (should (eq ?a (emacs-redisplay-glyph-char (aref vec 0))))
          (should (eq ?X (emacs-redisplay-glyph-char (aref vec 1)))))))))

;;; H'''. composition — combining marks (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-composition-combining-mark ()
  "A zero-width combining mark merges into the previous glyph (no extra cell)."
  (emacs-redisplay-test--with-fresh-world
    ;; "e" + U+0301 COMBINING ACUTE ACCENT + "X"
    (emacs-redisplay-test--with-buffer b (concat "e" (string 769) "X")
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (vec (emacs-redisplay-glyph-row-glyphs row)))
          ;; "e" keeps col 0 and carries the mark; "X" lands at col 1, not col 2
          (should (eq ?e (emacs-redisplay-glyph-char (aref vec 0))))
          (should (equal (list 769)
                         (emacs-redisplay-glyph-composition (aref vec 0))))
          (should (eq ?X (emacs-redisplay-glyph-char (aref vec 1)))))))))

(ert-deftest emacs-redisplay-test-composition-multiple-marks ()
  "Multiple combining marks accumulate on the base glyph in order."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b (concat "a" (string 769) (string 770))
      (let* ((c   (emacs-redisplay--lay-out-line
                   (concat "a" (string 769) (string 770)) 1 b nil 80))
             (vec (car c)))
        (should (= 1 (length vec)))              ; one visual cell only
        (should (eq ?a (emacs-redisplay-glyph-char (aref vec 0))))
        (should (equal (list 769 770)
                       (emacs-redisplay-glyph-composition (aref vec 0))))))))

(ert-deftest emacs-redisplay-test-composition-output-string ()
  "Glyph paint output is the base char plus any composition chars."
  (let ((g (emacs-redisplay--make-glyph :char ?e :composition (list 769))))
    (should (equal (concat (string ?e) (string 769))
                   (emacs-redisplay--glyph-output-string g))))
  (let ((g (emacs-redisplay--make-glyph :char ?a)))
    (should (equal "a" (emacs-redisplay--glyph-output-string g))))
  (should (equal " " (emacs-redisplay--glyph-output-string nil))))

;;; H''''. dedicated mode-line row (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-mode-line-full-width-inverse ()
  "The mode-line is a full-width bar: every cell carries the inverse face."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hi"
      (let ((vec (emacs-redisplay--mode-line-glyphs b 20)))
        (should (= 20 (length vec)))
        ;; including the cells past the format text (= padding bar)
        (dotimes (i 20)
          (should (equal '(:inverse-video t)
                         (emacs-redisplay-glyph-face (aref vec i)))))
        (should (eq ?\s (emacs-redisplay-glyph-char (aref vec 19))))))))

(ert-deftest emacs-redisplay-test-mode-line-modified-indicator ()
  "The `%*' / `%+' mode-line constructs reflect the buffer modified flag."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hi"
      (setf (nelisp-ec-buffer-modified-p b) t)
      (should (equal "*" (emacs-redisplay--mode-line-format-to-string "%*" b)))
      (should (equal "*" (emacs-redisplay--mode-line-format-to-string "%+" b)))
      (setf (nelisp-ec-buffer-modified-p b) nil)
      (should (equal "-" (emacs-redisplay--mode-line-format-to-string "%*" b)))
      (should (equal "-" (emacs-redisplay--mode-line-format-to-string "%+" b))))))

;;; H'''''. bidi base-direction detection (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-char-class ()
  "Strong bidi classes: Latin L, Hebrew R, Arabic AL, others neutral."
  (should (eq 'L (emacs-redisplay--char-bidi-class ?A)))
  (should (eq 'L (emacs-redisplay--char-bidi-class ?z)))
  (should (eq 'L (emacs-redisplay--char-bidi-class #x3042)))  ; HIRAGANA A
  (should (eq 'R (emacs-redisplay--char-bidi-class #x05D0)))  ; HEBREW ALEF
  (should (eq 'AL (emacs-redisplay--char-bidi-class #x0627))) ; ARABIC ALEF
  (should (eq 'EN (emacs-redisplay--char-bidi-class ?5)))     ; digits are EN
  (should (eq 'CS (emacs-redisplay--char-bidi-class ?.)))     ; . common separator
  (should (eq 'ES (emacs-redisplay--char-bidi-class ?+)))     ; + - separators
  (should (eq 'ET (emacs-redisplay--char-bidi-class ?%)))     ; % terminator
  (should (eq 'neutral (emacs-redisplay--char-bidi-class ?\s)))
  (should (eq 'neutral (emacs-redisplay--char-bidi-class ?\;))))

(ert-deftest emacs-redisplay-test-bidi-base-direction ()
  "Base direction follows the first strong char (UAX #9 P2/P3)."
  (should (eq 'left-to-right (emacs-redisplay--base-direction "hello")))
  (should (eq 'right-to-left
              (emacs-redisplay--base-direction (string #x05E9 #x05DC #x05DD))))
  (should (eq 'right-to-left
              (emacs-redisplay--base-direction (string #x0633 #x0644 #x0627))))
  ;; neutrals / digits only -> default LTR
  (should (eq 'left-to-right (emacs-redisplay--base-direction "12:34 ... ")))
  ;; leading neutrals then a strong Hebrew char -> RTL
  (should (eq 'right-to-left
              (emacs-redisplay--base-direction (string ?1 ?\s #x05D0 ?a))))
  ;; leading neutrals then a strong Latin char -> LTR
  (should (eq 'left-to-right
              (emacs-redisplay--base-direction (string ?\s ?\s ?a #x05D0)))))

(ert-deftest emacs-redisplay-test-bidi-row-direction ()
  "Laid-out content rows record their base paragraph direction."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "hello"
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (eq 'left-to-right
                      (emacs-redisplay-glyph-row-direction row)))))))
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b (string #x05E9 #x05DC #x05DD)
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (eq 'right-to-left
                      (emacs-redisplay-glyph-row-direction row))))))))

(ert-deftest emacs-redisplay-test-bidi-explicit-direction-decorated-row-key ()
  "Decorated rows carry explicit direction outside the row cache key slot."
  (emacs-redisplay-test--with-fresh-world
    (let* ((window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *redisplay-bidi-decorated*"))
           (tokens (list (emacs-redisplay--make-glyph :char ?a :width 1 :buf-pos 1)
                         (emacs-redisplay--make-glyph :char ?b :width 1 :buf-pos 2)
                         (emacs-redisplay--make-glyph :char ?c :width 1 :buf-pos 3)))
           (emacs-redisplay--pixel-paragraph-direction nil)
           (emacs-redisplay--pixel-cell-width nil)
           (emacs-redisplay--xcb-window-p nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "abc")
              (setq bidi-paragraph-direction 'right-to-left))
            (let* ((rtl (car (emacs-redisplay--source-entries
                              window "abc" 1 4 20 buffer nil)))
                   (rtl-key (nth 4 rtl)))
              (should (eq 'right-to-left (nth 6 rtl)))
              (with-current-buffer buffer
                (setq bidi-paragraph-direction 'left-to-right))
              (let ((ltr (car (emacs-redisplay--source-entries
                               window "abc" 1 4 20 buffer nil))))
                (should (eq 'left-to-right (nth 6 ltr)))
                (should-not (equal rtl-key (nth 4 ltr)))))
            (with-current-buffer buffer
              (setq bidi-paragraph-direction 'right-to-left))
            (cl-letf (((symbol-function 'emacs-redisplay--selective-tokens)
                       (lambda (&rest _) tokens)))
              (let* ((rtl (car (emacs-redisplay--source-entries
                                window "abc" 1 4 20 buffer '(decorated))))
                     (rtl-key (nth 4 rtl)))
                (should (eq :bidi (car rtl-key)))
                (should (null (nth 5 rtl)))
                (should (eq 'right-to-left (nth 6 rtl)))
                (with-current-buffer buffer
                  (setq bidi-paragraph-direction 'left-to-right))
                (let ((ltr (car (emacs-redisplay--source-entries
                                 window "abc" 1 4 20 buffer '(decorated)))))
                  (should (eq :bidi (car (nth 4 ltr))))
                  (should (eq 'left-to-right (nth 6 ltr)))
                  (should-not (equal rtl-key (nth 4 ltr))))))
            (with-current-buffer buffer
              (setq bidi-paragraph-direction 'right-to-left)
              (setq bidi-display-reordering nil))
            (should-not (emacs-redisplay--buffer-bidi-reordering-enabled-p buffer))
            (should (eq 'left-to-right
                        (emacs-redisplay--explicit-buffer-paragraph-direction buffer))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-bidi-disabled-keeps-logical-row-order ()
  "Disabling bidi reordering preserves source order for Hebrew glyphs."
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *redisplay-bidi-disabled*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert (string #x05D0 #x05D1 #x05D2))
              (setq-local bidi-display-reordering nil)
              (goto-char (point-min)))
            (emacs-window-set-window-buffer window buffer)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (row (emacs-redisplay-glyph-row matrix 0))
                   (glyphs (emacs-redisplay-glyph-row-glyphs row)))
              (should (eq 'left-to-right
                          (emacs-redisplay-glyph-row-direction row)))
              (should (= #x05D0 (emacs-redisplay-glyph-char (aref glyphs 0))))
              (should (= #x05D2 (emacs-redisplay-glyph-char (aref glyphs 2)))))
        (when (buffer-live-p buffer) (kill-buffer buffer)))))))

;;; H''''''. bidi RTL reordering (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-rtl-row-reversed ()
  "An RTL paragraph row reverses its glyphs into visual order."
  (emacs-redisplay-test--with-fresh-world
    ;; alef U+05D0, bet U+05D1, gimel U+05D2 (logical order)
    (emacs-redisplay-test--with-buffer b (string #x05D0 #x05D1 #x05D2)
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          (should (eq 'right-to-left (emacs-redisplay-glyph-row-direction row)))
          ;; RTL is right-aligned: content fills the last 3 cells.
          ;; leftmost content cell (W-3) = logical-last char (gimel, pos 3)
          (should (= #x05D2 (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (= 3 (emacs-redisplay-glyph-buf-pos (aref v (- W 3)))))
          ;; right edge (W-1) = logical-first char (alef, pos 1)
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1)))))
          (should (= 1 (emacs-redisplay-glyph-buf-pos (aref v (- W 1))))))))))

(ert-deftest emacs-redisplay-test-composition-interior-caret-uses-following-glyph ()
  "An interior composition position maps to the following visual glyph."
  (let* ((glyphs (vector
                  (emacs-redisplay--make-glyph :char ?a :buf-pos 1
                                                :composition '(769))
                  (emacs-redisplay--make-glyph :char ?b :buf-pos 3)
                  (emacs-redisplay--make-glyph :char #x05D1 :buf-pos 5)
                  (emacs-redisplay--make-glyph :char #x05D0 :buf-pos 4)
                  (emacs-redisplay--make-glyph :char ?c :buf-pos 6)))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used (length glyphs) :start-pos 1 :end-pos 8))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows (vector row) :height 1 :width 5)))
    (should (equal '(0 . 0)
                   (emacs-redisplay--visual-cursor-for-point matrix 1)))
    ;; Position 2 is the combining mark inside the composed glyph.  GNU
    ;; locates its cursor on the following source glyph before scanning.
    (should (equal '(0 . 1)
                   (emacs-redisplay--visual-cursor-for-point matrix 2)))
    (should (equal '(0 . 1)
                   (emacs-redisplay--visual-cursor-for-point matrix 3)))))

(ert-deftest emacs-redisplay-test-rtl-row-boundaries-use-source-newline-caret ()
  "RTL row transitions use the source newline, including trailing EOB."
  (with-temp-buffer
    (insert "abcdef\nxy\n")
    (let ((first (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 8))
          (second (emacs-redisplay--make-glyph-row :start-pos 8 :end-pos 11))
          (eob (emacs-redisplay--make-glyph-row :start-pos 11 :end-pos 11)))
      (should (= 7 (emacs-redisplay--visual-row-newline-caret
                    first second 6 (current-buffer))))
      (should (= 7 (emacs-redisplay--visual-row-newline-caret
                    second first 8 (current-buffer))))
      (should (= 11 (emacs-redisplay--visual-row-newline-caret
                     second eob 10 (current-buffer))))
      (should-not (emacs-redisplay--visual-row-newline-caret
                   eob second 11 (current-buffer)))
      (setf (emacs-redisplay-glyph-row-continuation-p second) t)
      (should-not (emacs-redisplay--visual-row-newline-caret
                   first second 6 (current-buffer))))))

(ert-deftest emacs-redisplay-test-bidi-ltr-row-not-reversed ()
  "An LTR paragraph row keeps logical order (no reordering)."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row)))
          (should (eq 'left-to-right (emacs-redisplay-glyph-row-direction row)))
          (should (eq ?a (emacs-redisplay-glyph-char (aref v 0))))
          (should (eq ?c (emacs-redisplay-glyph-char (aref v 2)))))))))

(ert-deftest emacs-redisplay-test-bidi-reverse-glyph-vector ()
  "reverse-glyph-vector returns glyphs in reverse order; originals intact."
  (let* ((g0 (emacs-redisplay--make-glyph :char ?a))
         (g1 (emacs-redisplay--make-glyph :char ?b))
         (g2 (emacs-redisplay--make-glyph :char ?c))
         (out (emacs-redisplay--reverse-glyph-vector (vector g0 g1 g2))))
    (should (= 3 (length out)))
    (should (eq g2 (aref out 0)))
    (should (eq g1 (aref out 1)))
    (should (eq g0 (aref out 2)))))

;;; H'''''''. bidi mixed-run level reordering (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-mixed-latin-keeps-order ()
  "In an RTL row, an embedded Latin run keeps its internal (logical) order."
  (emacs-redisplay-test--with-fresh-world
    ;; logical: alef(1) bet(2) a(3) b(4) — base is RTL (first strong = Hebrew)
    (emacs-redisplay-test--with-buffer b (concat (string #x05D0 #x05D1) "ab")
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          (should (eq 'right-to-left (emacs-redisplay-glyph-row-direction row)))
          ;; right-aligned: content fills the last 4 cells.
          ;; embedded Latin "ab" stays in order a then b (ascending pos)
          (should (eq ?a (emacs-redisplay-glyph-char (aref v (- W 4)))))
          (should (eq ?b (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (< (emacs-redisplay-glyph-buf-pos (aref v (- W 4)))
                     (emacs-redisplay-glyph-buf-pos (aref v (- W 3)))))
          ;; Hebrew reversed toward the right edge: bet then alef
          (should (= #x05D1 (emacs-redisplay-glyph-char (aref v (- W 2)))))
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1))))))))))

(ert-deftest emacs-redisplay-test-bidi-mixed-number-keeps-order ()
  "In an RTL row, an embedded number keeps its left-to-right digit order."
  (emacs-redisplay-test--with-fresh-world
    ;; logical: alef(1) 1(2) 2(3)
    (emacs-redisplay-test--with-buffer b (concat (string #x05D0) "12")
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          ;; right-aligned: number "12" keeps order at the last three cells
          (should (eq ?1 (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (eq ?2 (emacs-redisplay-glyph-char (aref v (- W 2)))))
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1))))))))))

(ert-deftest emacs-redisplay-test-bidi-reorder-glyphs-unit ()
  "bidi-reorder-glyphs: pure RTL fully reverses; LTR-only keeps order."
  (let ((mk (lambda (c) (emacs-redisplay--make-glyph :char c))))
    ;; pure RTL (all Hebrew) at base level 1 -> fully reversed
    (let ((out (emacs-redisplay--bidi-reorder-glyphs
                (vector (funcall mk #x05D0) (funcall mk #x05D1)
                        (funcall mk #x05D2))
                1)))
      (should (= #x05D2 (emacs-redisplay-glyph-char (aref out 0))))
      (should (= #x05D0 (emacs-redisplay-glyph-char (aref out 2)))))
    ;; LTR-only at base level 0 -> logical order preserved
    (let ((out (emacs-redisplay--bidi-reorder-glyphs
                (vector (funcall mk ?a) (funcall mk ?b) (funcall mk ?c))
                0)))
      (should (eq ?a (emacs-redisplay-glyph-char (aref out 0))))
      (should (eq ?c (emacs-redisplay-glyph-char (aref out 2)))))))

;;; H''''''''. bidi RTL right-alignment (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-rtl-right-aligned ()
  "An RTL row is flush against the right edge; left cells are blank."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b (string #x05D0 #x05D1 #x05D2)
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          ;; right edge holds the logical-first char (alef) = RTL reading start
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1)))))
          ;; far-left cell is blank padding (nil or a space glyph)
          (let ((g (aref v 0)))
            (should (or (null g) (eq ?\s (emacs-redisplay-glyph-char g))))))))))

(ert-deftest emacs-redisplay-test-bidi-right-align-glyphs-unit ()
  "right-align-glyphs pads the left and places the content flush right."
  (let* ((g0 (emacs-redisplay--make-glyph :char ?x))
         (g1 (emacs-redisplay--make-glyph :char ?y))
         (out (emacs-redisplay--right-align-glyphs (vector g0 g1) 5)))
    (should (= 5 (length out)))
    (should (null (aref out 0)))
    (should (null (aref out 2)))
    (should (eq g0 (aref out 3)))
    (should (eq g1 (aref out 4))))
  ;; a vector already at / over the width is returned unchanged
  (let ((vv (vector (emacs-redisplay--make-glyph :char ?a))))
    (should (eq vv (emacs-redisplay--right-align-glyphs vv 1)))))

;;; H'''''''''. bidi RTL cursor mapping (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-rtl-cursor ()
  "In an RTL row the cursor starts at the right edge and moves left as point
advances; end-of-line sits just left of the content."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b (string #x05D0 #x05D1 #x05D2)
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let ((W (emacs-redisplay-glyph-matrix-width
                  (emacs-redisplay-redisplay-window h w))))
          (cl-flet ((ccol (p)
                      (emacs-window-set-window-point w p)
                      (cdr (emacs-redisplay-glyph-matrix-cursor
                            (emacs-redisplay-redisplay-window h w)))))
            (should (= (- W 1) (ccol 1)))   ; alef (logical first) at right edge
            (should (= (- W 2) (ccol 2)))   ; bet
            (should (= (- W 3) (ccol 3)))   ; gimel
            (should (= (- W 4) (ccol 4)))))))))  ; end-of-line, left of content

(ert-deftest emacs-redisplay-test-bidi-ltr-cursor-unchanged ()
  "An LTR row keeps logical cursor mapping (col == offset from line start)."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (emacs-window-set-window-point w 2)
        (let ((cur (emacs-redisplay-glyph-matrix-cursor
                    (emacs-redisplay-redisplay-window h w))))
          (should (= 0 (car cur)))
          (should (= 1 (cdr cur))))))))   ; point 2 = col 1 in "abc"


(ert-deftest emacs-redisplay-test-text-to-glyphs-skips-invisible-property ()
  "The Phase 3 MVP `invisible' text property suppresses glyph output."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (emacs-buffer-put-text-property 2 4 'invisible t b)
      (let* ((h (emacs-redisplay-init))
             (g (emacs-redisplay-text-to-glyphs h b)))
        (should (= 2 (length g)))
        (should (eq ?a (emacs-redisplay-glyph-char (aref g 0))))
        (should (eq 1  (emacs-redisplay-glyph-buf-pos (aref g 0))))
        (should (eq ?d (emacs-redisplay-glyph-char (aref g 1))))
        (should (eq 4  (emacs-redisplay-glyph-buf-pos (aref g 1))))))))
;;; H''''''''''. bidi weak/neutral resolution — rule N1 (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-neutral-joins-embedded-run ()
  "Rule N1: a space inside an embedded Latin run (in RTL) stays with the run,
keeping its internal left-to-right order instead of splitting it."
  (emacs-redisplay-test--with-fresh-world
    ;; logical: alef(1) a(2) SPACE(3) b(4) — base RTL
    (emacs-redisplay-test--with-buffer b (concat (string #x05D0) "a b")
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          ;; right-aligned last 4 cells: a, space, b, alef
          (should (eq ?a (emacs-redisplay-glyph-char (aref v (- W 4)))))
          (should (eq ?\s (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (eq ?b (emacs-redisplay-glyph-char (aref v (- W 2)))))
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1)))))
          ;; the Latin run keeps logical order: a before b
          (should (< (emacs-redisplay-glyph-buf-pos (aref v (- W 4)))
                     (emacs-redisplay-glyph-buf-pos (aref v (- W 2))))))))))

(ert-deftest emacs-redisplay-test-bidi-levels-unit ()
  "bidi-levels: rule N1 resolves a neutral between same-direction strongs;
rule N2 falls back to the base direction when the sides disagree."
  (let ((mk (lambda (c) (emacs-redisplay--make-glyph :char c))))
    ;; [R L sp L] base RTL -> the space joins the Latin run: [1 2 2 2]
    (should (equal [1 2 2 2]
                   (emacs-redisplay--bidi-levels
                    (vector (funcall mk #x05D0) (funcall mk ?a)
                            (funcall mk ?\s) (funcall mk ?b))
                    1)))
    ;; [R sp R] base RTL -> neutral between two R stays RTL: [1 1 1]
    (should (equal [1 1 1]
                   (emacs-redisplay--bidi-levels
                    (vector (funcall mk #x05D0) (funcall mk ?\s)
                            (funcall mk #x05D1))
                    1)))
    ;; [L sp R] base LTR -> sides disagree -> neutral takes base (L): [0 0 1]
    (should (equal [0 0 1]
                   (emacs-redisplay--bidi-levels
                    (vector (funcall mk ?a) (funcall mk ?\s)
                            (funcall mk #x05D0))
                    0)))))

;;; H'''''''''''. bidi weak resolution — rules W2-W7 (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-resolve-weak-unit ()
  "bidi-resolve-weak: W4 (separator between EN), W6 (lone separator -> neutral),
W2+W3 (EN after AL -> AN, AL -> R), W5 (ET adjacent to EN -> EN),
W7 (EN after L -> L)."
  ;; W4: CS between two EN -> EN
  (let ((cl (vector 'EN 'CS 'EN)))
    (emacs-redisplay--bidi-resolve-weak cl 1)
    (should (equal [EN EN EN] cl)))
  ;; W6: a CS not between numbers becomes a neutral
  (let ((cl (vector 'L 'CS 'L)))
    (emacs-redisplay--bidi-resolve-weak cl 0)
    (should (equal [L neutral L] cl)))
  ;; W2 + W3: EN after AL -> AN, then AL -> R
  (let ((cl (vector 'AL 'EN)))
    (emacs-redisplay--bidi-resolve-weak cl 1)
    (should (equal [R AN] cl)))
  ;; W5: a run of ET next to EN -> EN (base RTL so W7 leaves the EN as EN)
  (let ((cl (vector 'EN 'ET 'ET)))
    (emacs-redisplay--bidi-resolve-weak cl 1)
    (should (equal [EN EN EN] cl)))
  ;; W7: EN after an L -> L
  (let ((cl (vector 'L 'EN)))
    (emacs-redisplay--bidi-resolve-weak cl 0)
    (should (equal [L L] cl))))

(ert-deftest emacs-redisplay-test-bidi-number-with-separator ()
  "Rule W4: a separator inside a number (\"3.14\") keeps the number together
as one left-to-right run inside RTL text (not split into \"14.3\")."
  (emacs-redisplay-test--with-fresh-world
    ;; logical: alef(1) 3(2) .(3) 1(4) 4(5) — base RTL
    (emacs-redisplay-test--with-buffer b (concat (string #x05D0) "3.14")
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          ;; right-aligned last 5 cells = "3.14" then alef
          (should (eq ?3 (emacs-redisplay-glyph-char (aref v (- W 5)))))
          (should (eq ?. (emacs-redisplay-glyph-char (aref v (- W 4)))))
          (should (eq ?1 (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (eq ?4 (emacs-redisplay-glyph-char (aref v (- W 2)))))
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 1))))))))))

;;; H''''''''''''. bidi bracket pairs — rule N0 (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-brackets-n0 ()
  "Rule N0: a matched bracket pair takes one consistent direction from its
content and surrounding context (N1 alone could split the pair)."
  (let ((mk (lambda (c) (emacs-redisplay--make-glyph :char c))))
    ;; LTR base, "alef ( bet ) c": opposite-dir (R) content + R context before
    ;; -> both brackets resolve to R together
    (let ((vec (vector (funcall mk #x05D0) (funcall mk ?\() (funcall mk #x05D1)
                       (funcall mk ?\)) (funcall mk ?c)))
          (cl  (vector 'R 'neutral 'R 'neutral 'L)))
      (emacs-redisplay--bidi-resolve-brackets vec cl 0)
      (should (eq 'R (aref cl 1)))
      (should (eq 'R (aref cl 3))))
    ;; embedding-direction (L) content inside -> brackets take the embedding (L)
    (let ((vec (vector (funcall mk #x05D0) (funcall mk ?\() (funcall mk ?x)
                       (funcall mk ?\)) (funcall mk ?c)))
          (cl  (vector 'R 'neutral 'L 'neutral 'L)))
      (emacs-redisplay--bidi-resolve-brackets vec cl 0)
      (should (eq 'L (aref cl 1)))
      (should (eq 'L (aref cl 3))))
    ;; no strong type inside -> brackets stay neutral (left for N1)
    (let ((vec (vector (funcall mk ?\() (funcall mk ?\s) (funcall mk ?\))))
          (cl  (vector 'neutral 'neutral 'neutral)))
      (emacs-redisplay--bidi-resolve-brackets vec cl 0)
      (should (eq 'neutral (aref cl 0)))
      (should (eq 'neutral (aref cl 2))))))

(ert-deftest emacs-redisplay-test-bidi-brackets-levels ()
  "Through bidi-levels, an N0-resolved pair gets a consistent embedding level."
  (let* ((mk (lambda (c) (emacs-redisplay--make-glyph :char c)))
         ;; LTR base: alef ( bet ) c  -> brackets + bet at level 1, c at 0
         (vec (vector (funcall mk #x05D0) (funcall mk ?\() (funcall mk #x05D1)
                      (funcall mk ?\)) (funcall mk ?c))))
    (should (equal [1 1 1 1 0] (emacs-redisplay--bidi-levels vec 0)))))

;;; H'''''''''''''. bidi mirroring — rule L4 (C1 v2 increment — Doc 15)

(ert-deftest emacs-redisplay-test-bidi-mirror-char-unit ()
  "bidi-mirror-char mirrors brackets / angle brackets / guillemets."
  (should (eq ?\) (emacs-redisplay--bidi-mirror-char ?\()))
  (should (eq ?\( (emacs-redisplay--bidi-mirror-char ?\))))
  (should (eq ?\] (emacs-redisplay--bidi-mirror-char ?\[)))
  (should (eq ?> (emacs-redisplay--bidi-mirror-char ?<)))
  (should (eq #x00BB (emacs-redisplay--bidi-mirror-char #x00AB)))
  (should-not (emacs-redisplay--bidi-mirror-char ?a)))

(ert-deftest emacs-redisplay-test-bidi-rtl-mirroring ()
  "Rule L4: brackets at an RTL level are displayed mirrored, so an RTL
\"(text)\" still visually reads as parentheses around the text."
  (emacs-redisplay-test--with-fresh-world
    ;; ( alef ) -- base RTL (first strong char is alef)
    (emacs-redisplay-test--with-buffer b (concat "(" (string #x05D0) ")")
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row))
               (W   (emacs-redisplay-glyph-matrix-width m)))
          ;; right-aligned last 3 cells display as "(", alef, ")"
          (should (eq ?\( (emacs-redisplay-glyph-char (aref v (- W 3)))))
          (should (= #x05D0 (emacs-redisplay-glyph-char (aref v (- W 2)))))
          (should (eq ?\) (emacs-redisplay-glyph-char (aref v (- W 1))))))))))

(ert-deftest emacs-redisplay-test-bidi-ltr-no-mirror ()
  "LTR rows are not mirrored: \"(a)\" stays \"(a)\"."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "(a)"
      (let* ((h (emacs-redisplay-init)) (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m   (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0))
               (v   (emacs-redisplay-glyph-row-glyphs row)))
          (should (eq ?\( (emacs-redisplay-glyph-char (aref v 0))))
          (should (eq ?a (emacs-redisplay-glyph-char (aref v 1))))
          (should (eq ?\) (emacs-redisplay-glyph-char (aref v 2)))))))))


(ert-deftest emacs-redisplay-test-redisplay-skips-invisible-property ()
  "redisplay-window omits characters with non-nil `invisible'."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcde"
      (emacs-buffer-put-text-property 2 5 'invisible t b)
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window)))
        (emacs-window-set-window-buffer w b)
        (let* ((m (emacs-redisplay-redisplay-window h w))
               (row (emacs-redisplay-glyph-row m 0)))
          (should (string= "ae" (emacs-redisplay-glyph-row-text row)))
          (should (= 2 (emacs-redisplay-glyph-row-used row))))))))

(ert-deftest emacs-redisplay-test-handle-bad-after-shutdown ()
  "Multiple post-shutdown ops all raise emacs-redisplay-bad-handle."
  (let ((h (emacs-redisplay-init)))
    (emacs-redisplay-shutdown h)
    (should-error (emacs-redisplay-redisplay-window
                   h (emacs-window-selected-window))
                  :type 'emacs-redisplay-bad-handle)
    (should-error (emacs-redisplay-mark-frame-dirty h)
                  :type 'emacs-redisplay-bad-handle)
    (should-error (emacs-redisplay-text-to-glyphs h "x")
                  :type 'emacs-redisplay-bad-handle)))

;;; G. face-realize MVP (Phase 3.B.1, Doc 43 §2.4) — 10 tests

(defmacro emacs-redisplay-test--with-fresh-face-registry (&rest body)
  "Reset the local face registry + cache before BODY."
  (declare (indent 0) (debug (body)))
  `(let ((emacs-redisplay--face-registry (make-hash-table :test 'eq))
         (emacs-redisplay--default-mode-line-faces (make-hash-table :test 'eq))
         (emacs-redisplay--face-cache (make-hash-table :test 'equal)))
     ,@body))

(ert-deftest emacs-redisplay-test-gui-mode-line-defaults-use-gnu-specs-unless-explicit ()
  "Color GUI mode lines use GNU active/inactive specs, but keep explicit faces."
  (let ((emacs-redisplay--face-registry (make-hash-table :test 'eq))
        (emacs-redisplay--default-mode-line-faces (make-hash-table :test 'eq))
        (emacs-redisplay--face-cache (make-hash-table :test 'equal))
        (emacs-redisplay--face-frame 'test-color-frame))
    (puthash 'mode-line '(:inverse-video t) emacs-redisplay--face-registry)
    (puthash 'mode-line t emacs-redisplay--default-mode-line-faces)
    (puthash 'mode-line-inactive '(:inherit mode-line) emacs-redisplay--face-registry)
    (puthash 'mode-line-inactive t emacs-redisplay--default-mode-line-faces)
    (cl-letf (((symbol-function 'nelisp-face-attributes) (lambda (_face) nil))
              ((symbol-function 'emacs-redisplay--gnu-color-frame-p)
               (lambda (frame) (eq frame 'test-color-frame)))
              ((symbol-function 'emacs-redisplay--gnu-face-attributes)
               (lambda (face)
                 (pcase face
                   ('mode-line '(:foreground "black" :background "grey75"))
                   ('mode-line-inactive
                    '(:foreground "grey20" :background "grey90"))
                   (_ nil)))))
      (should (equal '(:foreground "black" :background "grey75")
                     (emacs-redisplay--face-attributes-from-registry 'mode-line)))
      (should (equal '(:foreground "grey20" :background "grey90")
                     (emacs-redisplay--face-attributes-from-registry 'mode-line-inactive)))
      (emacs-redisplay-defface 'mode-line '(:foreground "pink"))
      (should (equal '(:foreground "pink")
                     (emacs-redisplay--face-attributes-from-registry 'mode-line))))))

(ert-deftest emacs-redisplay-test-realize-face-nil-returns-nil ()
  "Realizing nil yields nil (= default face, no SGR emitted)."
  (emacs-redisplay-test--with-fresh-face-registry
    (should-not (emacs-redisplay-realize-face nil))))

(ert-deftest emacs-redisplay-test-realize-face-plist-foreground-string ()
  "Color string `\"red\"' normalizes to backend symbol `red'."
  (emacs-redisplay-test--with-fresh-face-registry
    (let ((alist (emacs-redisplay-realize-face '(:foreground "red"))))
      (should (consp alist))
      (should (eq 'red (cdr (assq :foreground alist)))))))

(ert-deftest emacs-redisplay-test-realize-face-plist-bg-and-attrs ()
  "Background + bold + underline survive normalization."
  (emacs-redisplay-test--with-fresh-face-registry
    (let ((a (emacs-redisplay-realize-face
              '(:background "blue" :weight bold :underline t))))
      (should (eq 'blue (cdr (assq :background a))))
      (should (eq t (cdr (assq :bold a))))
      (should (eq t (cdr (assq :underline a)))))))

(ert-deftest emacs-redisplay-test-realize-face-defface-symbol ()
  "Symbol face spec resolves through the local registry."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-defface 'rdt-warn '(:foreground "yellow" :weight bold))
    (let ((a (emacs-redisplay-realize-face 'rdt-warn)))
      (should (eq 'yellow (cdr (assq :foreground a))))
      (should (eq t (cdr (assq :bold a)))))))

(ert-deftest emacs-redisplay-test-realize-face-cascade-left-wins ()
  "Cascade list (FACE PLIST) merges left-wins on conflicting keys."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-defface 'rdt-base '(:foreground "blue"
                                          :background "white"))
    (let ((a (emacs-redisplay-realize-face
              '((:foreground "red") rdt-base))))
      ;; left-wins: foreground = red, background = white (from base).
      (should (eq 'red   (cdr (assq :foreground a))))
      (should (eq 'white (cdr (assq :background a)))))))

(ert-deftest emacs-redisplay-test-realize-face-inherit-chain ()
  "`:inherit' from a registered face flattens into the result."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-defface 'rdt-parent '(:foreground "green"))
    (emacs-redisplay-defface 'rdt-child  '(:weight bold :inherit rdt-parent))
    (let ((a (emacs-redisplay-realize-face 'rdt-child)))
      (should (eq t (cdr (assq :bold a))))
      (should (eq 'green (cdr (assq :foreground a)))))))

(ert-deftest emacs-redisplay-test-realize-face-cache-hit ()
  "Repeated realize calls hit the memo cache (= same eq alist returned)."
  (emacs-redisplay-test--with-fresh-face-registry
    (let* ((spec '(:foreground "cyan"))
           (a1 (emacs-redisplay-realize-face spec))
           (a2 (emacs-redisplay-realize-face spec)))
      (should (eq a1 a2)))))

(ert-deftest emacs-redisplay-test-defface-clears-cache ()
  "Registering a face invalidates the realization cache."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-defface 'rdt-flip '(:foreground "red"))
    (let ((a1 (emacs-redisplay-realize-face 'rdt-flip)))
      (should (eq 'red (cdr (assq :foreground a1)))))
    ;; Re-defface with a different color → cache flushed → new value.
    (emacs-redisplay-defface 'rdt-flip '(:foreground "green"))
    (let ((a2 (emacs-redisplay-realize-face 'rdt-flip)))
      (should (eq 'green (cdr (assq :foreground a2)))))))

(ert-deftest emacs-redisplay-test-glyph-carries-realized-face ()
  "`emacs-redisplay-redisplay-window' populates glyph realized-face slot.
We attach a `face' text-property to one cell and verify the realized
form is a backend-ready alist (not the raw plist)."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "hello"
        ;; Mark cell 2 (= "e") with a `face' property.
        (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0))
                 (vec (emacs-redisplay-glyph-row-glyphs row))
                 (g1  (aref vec 1)))
            (let ((realized (emacs-redisplay-glyph-realized-face g1)))
              (should (consp realized))
              (should (eq 'red (cdr (assq :foreground realized)))))))))))

(ert-deftest emacs-redisplay-test-flush-emits-sgr-for-realized-face ()
  "flush-frame routes the realized face into the backend → SGR escape."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "ab"
        (emacs-buffer-put-text-property 1 3 'face '(:foreground "red") b)
        (emacs-redisplay-test--with-capture
          (let* ((bk (emacs-tui-backend-init))
                 (fr (emacs-tui-backend-frame-create bk "frm"))
                 (h  (emacs-redisplay-init (list :backend bk)))
                 (w  (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (emacs-redisplay-redisplay-window h w)
            (emacs-redisplay-flush-frame h fr)
            ;; SGR 31 = ANSI red foreground (= 30 + 1 from color table).
            (should (string-match-p "\e\\[[^m]*31[^m]*m"
                                    emacs-redisplay-test--captured))))))))

;;; H. overlay before-string / after-string (Phase 3.B.2) — 7 tests

(defmacro emacs-redisplay-test--with-mock-overlays (overlays-spec &rest body)
  "Run BODY with mocked overlay accessors driven by OVERLAYS-SPEC.
OVERLAYS-SPEC is a list of plists, one per mock overlay, with keys:
  :id     SYMBOL  (= the overlay identity returned by the accessors)
  :start  INT     (= overlay start, inclusive)
  :end    INT     (= overlay end, exclusive)
  :face   FACE    (optional)
  :before STR     (optional)
  :after  STR     (optional)
  :invisible VAL  (optional)
  :prio   INT     (optional, default 0)

The mocks teach `emacs-redisplay--overlays-in' to return every defined
overlay (Phase 3.B.2 callers filter by start/end internally)."
  (declare (indent 1) (debug (form body)))
  (let ((spec (gensym "spec-")))
    `(let* ((,spec ,overlays-spec))
       (cl-letf (((symbol-function 'emacs-redisplay--overlays-in)
                  (lambda (_b _e &optional _buf)
                    (mapcar (lambda (o) (plist-get o :id)) ,spec)))
                 ((symbol-function 'emacs-redisplay--ovly-bounds)
                  (lambda (ov)
                    (cl-loop for o in ,spec
                             when (eq (plist-get o :id) ov)
                             return (cons (plist-get o :start)
                                          (plist-get o :end)))))
                 ((symbol-function 'emacs-redisplay--ovly-prop)
                  (lambda (ov prop)
                    (cl-loop for o in ,spec
                             when (eq (plist-get o :id) ov)
                             return
                             (cond
                              ((eq prop 'face)          (plist-get o :face))
                              ((eq prop 'before-string) (plist-get o :before))
                              ((eq prop 'after-string)  (plist-get o :after))
                              ((eq prop 'invisible)     (plist-get o :invisible))
                              ((eq prop 'priority)      (plist-get o :prio))
                              (t nil))))))
         ,@body))))

(ert-deftest emacs-redisplay-test-overlay-before-string-emits-glyphs ()
  "Overlay :before-string is emitted as glyphs *before* the buffer char."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov1 :start 2 :end 3 :before "[X]"))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            ;; Expected painted prefix: "a" + "[X]" + "bc"
            (should (string-match-p "^a\\[X\\]bc"
                                    (emacs-redisplay-glyph-row-text row)))
            (should (>= (emacs-redisplay-glyph-row-used row) 6))))))))

(ert-deftest emacs-redisplay-test-overlay-after-string-emits-glyphs ()
  "Overlay :after-string is emitted as glyphs *after* the buffer char.
The overlay's exclusive end is 3 (= just past `b'), so the after-string
emits between the `b' and the `c'."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov1 :start 2 :end 3 :after ">>"))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            (should (string-match-p "^ab>>c"
                                    (emacs-redisplay-glyph-row-text row)))))))))

(ert-deftest emacs-redisplay-test-overlay-before-string-face-propagates ()
  "Overlay :before-string glyphs carry the overlay's `face' property."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "ab"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov1 :start 1 :end 2
                      :before "X" :face 'highlight))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0))
                 (vec (emacs-redisplay-glyph-row-glyphs row))
                 ;; Glyph 0 is the injected before-string "X".
                 (g0 (aref vec 0)))
            (should (eq ?X (emacs-redisplay-glyph-char g0)))
            (let ((f (emacs-redisplay-glyph-face g0)))
              (should (or (eq f 'highlight)
                          (and (listp f) (memq 'highlight f)))))))))))

(ert-deftest emacs-redisplay-test-overlay-after-string-face-propagates ()
  "Overlay :after-string glyphs carry the overlay's `face' property."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "ab"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov1 :start 1 :end 2
                      :after "Z" :face 'warning))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0))
                 (vec (emacs-redisplay-glyph-row-glyphs row))
                 ;; Layout: "a" (0), "Z" injected at (1), "b" (2).
                 (g1 (aref vec 1)))
            (should (eq ?Z (emacs-redisplay-glyph-char g1)))
            (let ((f (emacs-redisplay-glyph-face g1)))
              (should (or (eq f 'warning)
                          (and (listp f) (memq 'warning f)))))))))))

(ert-deftest emacs-redisplay-test-overlay-empty-strings-are-graceful ()
  "Empty / nil :before-string and :after-string emit no glyphs."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov-empty :start 2 :end 3 :before "" :after "")
                (list :id 'ov-nil   :start 1 :end 2 :before nil :after nil))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            ;; Painted text equals raw buffer text, no extra glyphs.
            (should (string= "abc"
                             (emacs-redisplay-glyph-row-text row)))
            (should (= 3 (emacs-redisplay-glyph-row-used row)))))))))

(ert-deftest emacs-redisplay-test-overlay-invisible-suppresses-covered-text ()
  "Overlay `invisible' suppresses covered buffer glyphs."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcd"
      (emacs-redisplay-test--with-mock-overlays
          '((:id ov-hide :start 2 :end 4 :invisible t))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            (should (string= "ad" (emacs-redisplay-glyph-row-text row)))
            (should (= 2 (emacs-redisplay-glyph-row-used row)))))))))

(ert-deftest emacs-redisplay-test-overlay-multiple-before-strings-priority ()
  "Multiple :before-string overlays at the same start emit in priority
order: lower priority first → higher priority *closest* to the buffer
char.  So spec [(prio=10 \"H\") (prio=1 \"L\")] anchored at pos 1
yields painted prefix \"LHabc\"."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov-h :start 1 :end 4 :before "H" :prio 10)
                (list :id 'ov-l :start 1 :end 4 :before "L" :prio 1))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            (should (string-match-p "^LHabc"
                                    (emacs-redisplay-glyph-row-text row)))))))))

(ert-deftest emacs-redisplay-test-overlay-before-string-mid-line ()
  "Overlay :before-string anchored mid-line is emitted right before the
buffer char at the overlay's start position."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcde"
      (emacs-redisplay-test--with-mock-overlays
          (list (list :id 'ov1 :start 3 :end 4 :before "[!]"))
        (let* ((h (emacs-redisplay-init))
               (w (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (let* ((m (emacs-redisplay-redisplay-window h w))
                 (row (emacs-redisplay-glyph-row m 0)))
            (should (string-match-p "^ab\\[!\\]cde"
                                    (emacs-redisplay-glyph-row-text row)))))))))

;;; I. Phase 3.B.3 — color spec parser + realize layer for 256/truecolor

(ert-deftest emacs-redisplay-test-parse-color-spec-nil-and-unspecified ()
  "Parser returns nil for nil / `unspecified' (= no SGR override)."
  (should (eq nil (emacs-redisplay--parse-color-spec nil)))
  (should (eq nil (emacs-redisplay--parse-color-spec 'unspecified))))

(ert-deftest emacs-redisplay-test-parse-color-spec-16-symbol ()
  "Parser maps a plain symbol to a 16-color descriptor."
  (let ((p (emacs-redisplay--parse-color-spec 'red)))
    (should (eq 16 (plist-get p :type)))
    (should (eq 'red (plist-get p :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-basic-name-by-frame ()
  "A basic color name is an X color on XCB frames and a palette entry elsewhere."
  (cl-letf (((symbol-function 'emacs-redisplay--named-color-rgb)
             (lambda (name) (and (equal name "green") '(0 128 0)))))
    (cl-letf (((symbol-function 'emacs-redisplay--xcb-face-frame-p)
               (lambda (_frame) t)))
      (should (equal '(:type truecolor :value (0 128 0))
                     (emacs-redisplay--parse-color-spec "green")))
      ;; A name that X does not know keeps its palette entry.
      (should (equal '(:type 16 :value bright-red)
                     (emacs-redisplay--parse-color-spec "brightred"))))
    (cl-letf (((symbol-function 'emacs-redisplay--xcb-face-frame-p)
               (lambda (_frame) nil)))
      (should (equal '(:type 16 :value green)
                     (emacs-redisplay--parse-color-spec "green"))))))

(ert-deftest emacs-redisplay-test-parse-color-spec-hex-string-truecolor ()
  "Parser maps `#ff0000' to truecolor (255 0 0)."
  (let ((p (emacs-redisplay--parse-color-spec "#ff0000")))
    (should (eq 'truecolor (plist-get p :type)))
    (should (equal '(255 0 0) (plist-get p :value))))
  (let ((p (emacs-redisplay--parse-color-spec "#01ABcd")))
    ;; mixed case + non-zero G/B
    (should (eq 'truecolor (plist-get p :type)))
    (should (equal '(1 171 205) (plist-get p :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-rgb-plist ()
  "Parser maps `(:r 0 :g 255 :b 128)' to truecolor (0 255 128)."
  (let ((p (emacs-redisplay--parse-color-spec '(:r 0 :g 255 :b 128))))
    (should (eq 'truecolor (plist-get p :type)))
    (should (equal '(0 255 128) (plist-get p :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-palette-list ()
  "Parser maps `(palette 200)' and `(palette . 17)' to 256-color."
  (let ((p1 (emacs-redisplay--parse-color-spec '(palette 200)))
        (p2 (emacs-redisplay--parse-color-spec '(palette . 17))))
    (should (eq 256 (plist-get p1 :type)))
    (should (= 200 (plist-get p1 :value)))
    (should (eq 256 (plist-get p2 :type)))
    (should (= 17 (plist-get p2 :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-palette-keyword ()
  "Parser maps `:palette-42' keyword to 256-color descriptor."
  (let ((p (emacs-redisplay--parse-color-spec :palette-42)))
    (should (eq 256 (plist-get p :type)))
    (should (= 42 (plist-get p :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-clamps ()
  "Parser clamps out-of-range integers to [0,255] (graceful degrade)."
  (let ((p1 (emacs-redisplay--parse-color-spec '(palette 999)))
        (p2 (emacs-redisplay--parse-color-spec '(:r 999 :g -1 :b 128))))
    (should (= 255 (plist-get p1 :value)))
    (should (equal '(255 0 128) (plist-get p2 :value)))))

(ert-deftest emacs-redisplay-test-parse-color-spec-invalid-shapes ()
  "Parser returns nil for shapes it cannot interpret (= robust)."
  (should (eq nil (emacs-redisplay--parse-color-spec "not-a-known-name")))
  (should (eq nil (emacs-redisplay--parse-color-spec "#zzzz")))
  (should (eq nil (emacs-redisplay--parse-color-spec '(:r 1 :g 2)))) ;; missing :b
  (should (eq nil (emacs-redisplay--parse-color-spec 42)))
  (should (eq nil (emacs-redisplay--parse-color-spec '(rgb 1 2)))))  ;; arity

(ert-deftest emacs-redisplay-test-realize-face-emits-truecolor-descriptor ()
  "Realize face propagates `#ff0000' as `(:foreground . (rgb 255 0 0))'."
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face '(:foreground "#ff0000"))))
    (should (equal '(rgb 255 0 0) (cdr (assq :foreground alist))))))

(ert-deftest emacs-redisplay-test-realize-face-emits-256-descriptor ()
  "Realize face propagates `(palette 200)' as `(:foreground . (palette 200))'."
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face
                '(:foreground (palette 200)))))
    (should (equal '(palette 200) (cdr (assq :foreground alist))))))

(ert-deftest emacs-redisplay-test-realize-face-emits-rgb-plist-descriptor ()
  "Realize face propagates `(:r 0 :g 255 :b 128)' as `(rgb 0 255 128)'."
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face
                '(:foreground (:r 0 :g 255 :b 128)))))
    (should (equal '(rgb 0 255 128) (cdr (assq :foreground alist))))))

(ert-deftest emacs-redisplay-test-realize-face-keeps-16-color-symbol ()
  "Realize face keeps the bare 16-color path unchanged (= regression)."
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face '(:foreground "red"))))
    (should (eq 'red (cdr (assq :foreground alist))))))

(ert-deftest emacs-redisplay-test-realize-face-invalid-color-degrades ()
  "Invalid color spec degrades to nil / `default' rather than crashing."
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face '(:foreground "#zzzz"))))
    ;; Unknown string degrades to `default', which is filtered out by
    ;; the SGR layer (= no escape emitted).
    (should (memq (cdr (assq :foreground alist)) '(nil default))))
  (emacs-redisplay-face-cache-clear)
  (let ((alist (emacs-redisplay-realize-face '(:foreground (palette nope)))))
    ;; Non-integer palette index → drop the foreground attribute.
    (should (null (assq :foreground alist)))))

(ert-deftest emacs-redisplay-test-face-realize-contract-version-bumped ()
  "Phase 3.B.3 bumps face-realize contract version 1 → 2."
  (should (= 2 emacs-redisplay-face-realize-contract-version)))

;;; J. Phase 3.C.1 integration smoke (TUI + xdisp full pipeline, gate #6)
;;
;; Each test exercises the FULL pipeline (= window-set-buffer →
;; redisplay-window → flush-frame → backend canvas) and asserts the
;; resulting canvas cell contents directly.  This is the visual-smoke
;; surface Doc 43 §3.2 "integration smoke ~20 cases" calls for.

(defun emacs-redisplay-test--row-string (canvas row n)
  "Return first N cells of canvas ROW (0-based) as a string of chars."
  (let* ((r (aref canvas row)))
    (apply #'string
           (cl-loop for i below n collect (car (aref r i))))))

(ert-deftest emacs-redisplay-test-smoke-multi-line-canvas ()
  "Multi-line buffer paints row 0 = first line, row 1 = second line."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "alpha\nbeta"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((canvas (emacs-tui-backend-frame-canvas fr)))
            (should (string= "alpha"
                             (emacs-redisplay-test--row-string canvas 0 5)))
            (should (string= "beta"
                             (emacs-redisplay-test--row-string canvas 1 4)))))))))

(ert-deftest emacs-redisplay-test-smoke-empty-buffer-canvas-blank ()
  "Empty buffer paints row 0 as all spaces."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b ""
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((canvas (emacs-tui-backend-frame-canvas fr)))
            (should (string= "          "
                             (emacs-redisplay-test--row-string canvas 0 10)))))))))

(ert-deftest emacs-redisplay-test-smoke-tab-expands-on-canvas ()
  "TAB character expands to multiple cells on the rendered canvas."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "a\tb"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                 (s (emacs-redisplay-test--row-string canvas 0 10)))
            ;; "a" then spaces until next tab stop, then "b" — "b" must land
            ;; later than column 1 (= TAB visibly expanded).
            (should (eq ?a (aref s 0)))
            (should (eq ?\s (aref s 1)))
            (should (cl-position ?b (substring s 1)))))))))

(ert-deftest emacs-redisplay-test-smoke-invisible-textprop-hidden-on-canvas ()
  "`invisible' text-property suppresses cells in the rendered canvas."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abcde"
      (emacs-buffer-put-text-property 2 5 'invisible t b)
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                 (s (emacs-redisplay-test--row-string canvas 0 5)))
            ;; "a" + "e" + 3 spaces (b/c/d hidden).
            (should (eq ?a (aref s 0)))
            (should (eq ?e (aref s 1)))
            (should (eq ?\s (aref s 2)))))))))

(ert-deftest emacs-redisplay-test-smoke-redisplay-then-edit-then-flush-canvas ()
  "Full cycle: redisplay → flush → edit → redisplay → flush updates canvas."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "abc"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((nelisp-ec--current-buffer b))
            (nelisp-ec-goto-char 4)
            (nelisp-ec-insert "DEF"))
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                 (s (emacs-redisplay-test--row-string canvas 0 6)))
            (should (string= "abcDEF" s))))))))

(ert-deftest emacs-redisplay-test-smoke-scroll-then-flush-canvas ()
  "After scroll, flush paints the new visible region into the canvas."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "first\nsecond\nthird"
      (emacs-redisplay-test--with-capture
        (let* ((bk (emacs-tui-backend-init))
               (fr (emacs-tui-backend-frame-create bk "frm"))
               (h  (emacs-redisplay-init (list :backend bk)))
               (w  (emacs-window-selected-window)))
          (emacs-window-set-window-buffer w b)
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (emacs-window-set-window-start w 7) ;; "second"
          (emacs-redisplay-redisplay-window h w)
          (emacs-redisplay-flush-frame h fr)
          (let ((canvas (emacs-tui-backend-frame-canvas fr)))
            (should (string= "second"
                             (emacs-redisplay-test--row-string canvas 0 6)))
            (should (string= "third"
                             (emacs-redisplay-test--row-string canvas 1 5)))))))))

(ert-deftest emacs-redisplay-test-smoke-face-change-then-flush-canvas-face ()
  "After put-text-property face change, the canvas cell carries new face."
  (emacs-redisplay-test--with-fresh-face-registry
    (emacs-redisplay-test--with-fresh-world
      (emacs-redisplay-test--with-buffer b "hello"
        (emacs-redisplay-test--with-capture
          (let* ((bk (emacs-tui-backend-init))
                 (fr (emacs-tui-backend-frame-create bk "frm"))
                 (h  (emacs-redisplay-init (list :backend bk)))
                 (w  (emacs-window-selected-window)))
            (emacs-window-set-window-buffer w b)
            (emacs-redisplay-redisplay-window h w)
            (emacs-redisplay-flush-frame h fr)
            (emacs-buffer-put-text-property 2 3 'face '(:foreground "red") b)
            (emacs-redisplay-redisplay-window h w)
            (emacs-redisplay-flush-frame h fr)
            (let* ((canvas (emacs-tui-backend-frame-canvas fr))
                   (row (aref canvas 0))
                   (cell-1 (aref row 1)))
              ;; The cell at column 1 (= "e") carries SOME face information.
              (should (eq ?e (car cell-1)))
              (should (cdr cell-1)))))))))

(ert-deftest emacs-redisplay-test-pixel-warm-ascii-append-matches-cold-wrap ()
  "A cached ASCII prefix must not bypass the realized pixel row capacity."
  (let ((emacs-redisplay--pixel-cell-width 14)
        (emacs-redisplay--xcb-window-p t)
        (emacs-redisplay-truncate-lines nil))
    (cl-labels
        ((warm-value (prefix text advance)
           (let* ((glyph (emacs-redisplay--make-glyph
                          :char (aref prefix 0) :width 1
                          :pixel-advance advance :pixel-family "probe"))
                  (old-key (list prefix 2 nil nil 8 nil nil nil t (list 14)))
                  (key (cons text (cdr old-key)))
                  (row (list (vector glyph) 1 (1+ (length prefix)) nil))
                  (old (list (cons old-key (cons 1 (list row))))))
             (cons glyph
                   (emacs-redisplay--source-value key 1 (+ 1 (length text)) old nil))))
         (cold-rows (text)
           (emacs-redisplay--token-rows
            (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                       (lambda (char &optional _face)
                         (cons (if (= char ?W) 16 4) "probe"))))
              (emacs-redisplay--plain-ascii-tokens text 1))
            1 (+ 1 (length text)) 2)))
      (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                 (lambda (char &optional _face)
                   (cons (if (= char ?W) 16 4) "probe"))))
        (let* ((positive (warm-value "i" "ii" 4))
               (positive-rows (cddr positive))
               (positive-cold (cold-rows "ii"))
               (negative (warm-value "W" "WW" 16))
               (negative-rows (cddr negative))
               (negative-cold (cold-rows "WW")))
          ;; The fitting prefix keeps its original glyph object on the fast path.
          (should (= (length positive-rows) (length positive-cold)))
          (should (eq (car positive) (aref (caar positive-rows) 0)))
          ;; Two 16px glyphs exceed the 28px row; warm and cold both wrap.
          (should (= (length negative-rows) 2))
          (should (= (length negative-rows) (length negative-cold)))
          (should-not (eq (car negative) (aref (caar negative-rows) 0))))))))


(ert-deftest emacs-redisplay-test-folding-overlays-use-visible-token-walk ()
  "Visibility-only overlays can skip hidden physical lines in one token walk."
  (let ((buffer (generate-new-buffer " *redisplay-folded-token-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "heading\nbody\n")
          (setq-local buffer-invisibility-spec '((outline . t)))
          (let ((overlay (make-overlay 9 (point-max) buffer)))
            (overlay-put overlay 'invisible 'outline)
            (should (emacs-redisplay--visibility-only-overlays-p
                     buffer (list overlay)))
            (overlay-put overlay 'before-string "decor")
            (should-not (emacs-redisplay--visibility-only-overlays-p
                         buffer (list overlay)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-decorated-token-cache-reuses-unchanged-lines ()
  "Editing one decorated line retokenizes that line and reuses its peers."
  (emacs-redisplay-test--with-fresh-world
    (let ((buffer (generate-new-buffer " *redisplay-line-cache-test*"))
          (window (emacs-window-selected-window))
          (calls 0)
          (original (symbol-function 'emacs-redisplay--display-tokens)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "heading\nbody")
              (let ((ov (make-overlay 1 8 buffer)))
                (overlay-put ov 'before-string "◉ ")
                (overlay-put ov 'priority 10)))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-token-cache nil)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-source-cache nil)
            (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                       (lambda (&rest args)
                         (setq calls (1+ calls))
                         (apply original args))))
              (let* ((end (with-current-buffer buffer (point-max)))
                     (text (with-current-buffer buffer
                             (buffer-substring-no-properties 1 end)))
                     (overlays (with-current-buffer buffer (overlays-in 1 end))))
                (emacs-redisplay--cached-display-tokens
                 window text 1 end 80 buffer overlays)
                (should (= calls 2))
                (setq calls 0)
                (with-current-buffer buffer
                  (goto-char (point-max))
                  (insert "!"))
                (let* ((end (with-current-buffer buffer (point-max)))
                       (text (with-current-buffer buffer
                               (buffer-substring-no-properties 1 end)))
                       (overlays (with-current-buffer buffer (overlays-in 1 end))))
                  (emacs-redisplay--cached-display-tokens
                   window text 1 end 80 buffer overlays)
                  (should (= calls 1))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-token-overlay-sweep-matches-naive-at-boundaries ()
  "The cached interval sweep preserves overlap and before/after events."
  (with-temp-buffer
    (insert "aa\nbb\ncc")
    (let* ((overlays
            (list (make-overlay 2 3 (current-buffer))
                  (make-overlay 3 5 (current-buffer))
                  (make-overlay 7 7 (current-buffer))
                  (make-overlay 4 8 (current-buffer))))
           (ranges '((1 4 nil) (4 7 nil) (7 9 t)))
           (sweep nil))
      (overlay-put (nth 0 overlays) 'before-string "B")
      (overlay-put (nth 1 overlays) 'after-string "A")
      (overlay-put (nth 2 overlays) 'before-string "Z")
      (overlay-put (nth 3 overlays) 'face 'bold)
      (setq sweep (emacs-redisplay--token-cache-overlay-sweep overlays))
      (cl-loop for (start end include-end) in ranges do
               (let ((expected (emacs-redisplay--token-cache-overlays
                                overlays start end include-end))
                     (actual (emacs-redisplay--token-cache-overlay-sweep-line
                              sweep start end include-end)))
                 (should (= (length expected) (length actual)))
                 (dolist (overlay expected)
                   (should (memq overlay actual))))))))

(ert-deftest emacs-redisplay-test-token-overlay-sweep-does-not-rescan-bounds ()
  "Per-line filtering reads the rebuild index, not every overlay again."
  (with-temp-buffer
    (let (overlays)
      (dotimes (line 100)
        (let ((start (point)))
          (insert "abcdefgh\n")
          (dotimes (index 2)
            (let ((overlay (make-overlay (+ start index) (+ start index 2)
                                         (current-buffer))))
              (overlay-put overlay 'face 'bold)
              (push overlay overlays)))))
      (setq overlays (nreverse overlays))
      (let ((sweep (emacs-redisplay--token-cache-overlay-sweep overlays))
            (bounds-calls 0))
        (cl-letf (((symbol-function 'emacs-redisplay--ovly-bounds)
                   (lambda (overlay)
                     (setq bounds-calls (1+ bounds-calls))
                     (overlay-start overlay))))
          ;; This function reads precomputed bounds and must not ask for them
          ;; again; token-key construction remains linear in the line subset.
          (dotimes (line 100)
            (emacs-redisplay--token-cache-overlay-sweep-line
             sweep (1+ (* line 9)) (+ 1 (* (1+ line) 9)) nil))
          (should (= bounds-calls 0)))))))

(ert-deftest emacs-redisplay-test-folded-decorated-source-uses-bounded-line-cache ()
  "Folded decorations use per-line tokenization and omit hidden glyphs."
  (emacs-redisplay-test--with-fresh-world
    (let ((buffer (generate-new-buffer " *redisplay-folded-decorated-test*"))
          (window (emacs-window-selected-window))
          (display-calls 0) (cache-calls 0) (captured nil)
          (original-display (symbol-function 'emacs-redisplay--display-tokens))
          (original-cache (symbol-function 'emacs-redisplay--cached-display-tokens)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "heading\nhidden one\nhidden two\ntail\n")
              (setq-local buffer-invisibility-spec '(r23-hidden))
              (put-text-property 9 31 'invisible 'r23-hidden)
              (let ((overlay (make-overlay 1 8 buffer))
                    (fold (make-overlay 9 31 buffer))
                    (decoration (make-overlay 15 16 buffer)))
                (overlay-put overlay 'before-string ">")
                (overlay-put fold 'invisible 'r23-hidden)
                (overlay-put decoration 'before-string "!")
                (dotimes (_index 260)
                  (let ((extra (make-overlay 2 3 buffer)))
                    (overlay-put extra 'face 'shadow)))))
            (emacs-window-set-window-buffer window buffer)
            (let* ((end (with-current-buffer buffer (point-max)))
                   (text (with-current-buffer buffer
                           (buffer-substring-no-properties 1 end)))
                   (overlays (with-current-buffer buffer (overlays-in 1 end))))
              (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                         (lambda (_buffer) t))
                        ((symbol-function 'emacs-redisplay--display-tokens)
                         (lambda (&rest args)
                           (setq display-calls (1+ display-calls)
                                 captured (nconc captured (apply original-display args)))
                           captured))
                        ((symbol-function 'emacs-redisplay--cached-display-tokens)
                         (lambda (&rest args)
                           (setq cache-calls (1+ cache-calls))
                           (apply original-cache args))))
                (emacs-redisplay--source-entries
                 window text 1 end 80 buffer overlays))
              (should (> display-calls 0))
              (should (= cache-calls 1))
              (should
               (cl-every
                (lambda (token)
                  (or (not (emacs-redisplay-glyph-p token))
                      (let ((position (emacs-redisplay-glyph-buf-pos token)))
                        (or (eq (emacs-redisplay-glyph-char token) ?!)
                            (null position) (< position 9) (>= position 31)))))
                captured))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-small-folded-decoration-uses-bounded-token-walk ()
  "A small folded decorated range completes in one visible token walk."
  (emacs-redisplay-test--with-fresh-world
    (let ((buffer (generate-new-buffer " *redisplay-small-folded-decoration*"))
          (window (emacs-window-selected-window))
          (display-calls 0) (cache-calls 0)
          (original-display (symbol-function 'emacs-redisplay--display-tokens))
          (original-cache (symbol-function 'emacs-redisplay--cached-display-tokens)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "heading\nhidden one\nhidden two\ntail\n")
              (setq-local buffer-invisibility-spec '(r24-hidden))
              (put-text-property 9 31 'invisible 'r24-hidden)
              (let ((heading (make-overlay 1 8 buffer))
                    (fold (make-overlay 9 31 buffer))
                    (decoration (make-overlay 15 16 buffer)))
                (overlay-put heading 'before-string ">")
                (overlay-put fold 'invisible 'r24-hidden)
                (overlay-put decoration 'before-string "!")))
            (emacs-window-set-window-buffer window buffer)
            (let* ((end (with-current-buffer buffer (point-max)))
                   (text (with-current-buffer buffer
                           (buffer-substring-no-properties 1 end)))
                   (overlays (with-current-buffer buffer (overlays-in 1 end))))
              (should (emacs-redisplay--folded-overlay-sweep-p buffer overlays))
              (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                         (lambda (&rest args)
                           (setq display-calls (1+ display-calls))
                           (apply original-display args)))
                        ((symbol-function 'emacs-redisplay--cached-display-tokens)
                         (lambda (&rest args)
                           (setq cache-calls (1+ cache-calls))
                           (apply original-cache args))))
                (emacs-redisplay--source-entries
                 window text 1 end 80 buffer overlays))
              (should (= display-calls 1))
              (should (= cache-calls 0))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defvar emacs-redisplay-test--mode-line-eval-value nil)

(ert-deftest emacs-redisplay-test-mode-line-known-forms-skip-dynamic-compilation ()
  "Known default mode-line eval forms are evaluated by direct function calls."
  (let ((mode-line-modes-delimiters '("[" . "]"))
        ;; Start from an empty cache; earlier tests may have filled the
        ;; global one.
        (emacs-redisplay--ml-eval-cache (make-hash-table :test #'equal))
        (buffer (generate-new-buffer " *redisplay-mode-line-known-eval*")))
    (unwind-protect
        (progn
          (should (equal "["
                         (emacs-redisplay--ml-eval-form
                          '(car mode-line-modes-delimiters) buffer)))
          (should (equal "]"
                         (emacs-redisplay--ml-eval-form
                          '(cdr mode-line-modes-delimiters) buffer)))
          (should (= 0 (hash-table-count emacs-redisplay--ml-eval-cache))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-mode-line-eval-calls-simple-functions-directly ()
  "Simple zero-argument mode-line calls bypass the general eval cache."
  (let ((buffer (generate-new-buffer " *redisplay-mode-line-direct-call*"))
        (calls 0) (seen-buffer nil)
        (emacs-redisplay--ml-eval-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-redisplay-test--zero-arg-mode-line-call)
                   (lambda () (setq calls (1+ calls)
                                    seen-buffer (current-buffer))
                     "fast")))
          (should (equal "fast"
                         (emacs-redisplay--ml-eval-form
                          '(emacs-redisplay-test--zero-arg-mode-line-call)
                          buffer)))
          (should (= calls 1))
          (should (eq seen-buffer buffer))
          (should (= 0 (hash-table-count emacs-redisplay--ml-eval-cache))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-precompiles-first-edit-hot-path ()
  "Register hot redisplay functions before an interactive edit reaches them."
  (let (registered)
    (cl-letf (((symbol-function 'nelisp--fx-register)
               (lambda (function) (push function registered))))
      (emacs-redisplay--precompile-hot-path-functions))
    (should (memq 'emacs-redisplay--snapshot-line-spans registered))
    (should (memq 'emacs-redisplay--shift-row-positions registered))
    (should (memq 'emacs-redisplay--mode-line-point-codes registered))
    (should (memq 'emacs-redisplay--ml-update-line-index-after-change
                  registered))
    ;; Cursor-only numbered redisplay invokes this on the first line move.
    (should (memq 'emacs-redisplay--refresh-cursor-only-numbered-rows
                  registered))))

(ert-deftest emacs-redisplay-test-public-simple-eval-fast-path-preserves-properties-and-freshness ()
  "The public simple :eval path matches span formatting and runs once."
  (let* ((buffer (generate-new-buffer " *redisplay-public-fast-eval*"))
         (window (selected-window))
         (calls 0)
         (format '(:eval (emacs-redisplay-test--public-fast-eval-value)))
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
                  ((symbol-function 'emacs-redisplay-test--public-fast-eval-value)
                   (lambda ()
                     (setq calls (1+ calls))
                     (propertize "fast" 'face 'shadow 'help-echo "retained"))))
          (let ((fast (emacs-redisplay-format-mode-line format nil window buffer)))
            (should (= calls 1))
            (let ((emacs-redisplay--ml-fast-public-eval nil)
                  (slow (emacs-redisplay-format-mode-line format nil window buffer)))
              (should (= calls 2))
              (should (equal-including-properties fast slow))
              (should (equal "retained" (get-text-property 0 'help-echo fast)))
              (should (= 2 (get-text-property 0 'mode-line-elt-no fast))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-mode-line-eval-compiles-form-once ()
  "Cached mode-line :eval functions read current buffer-local state each time."
  (let ((buffer (generate-new-buffer " *redisplay-mode-line-eval-cache*"))
        (emacs-redisplay--ml-eval-cache (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq-local emacs-redisplay-test--mode-line-eval-value "first"))
          (should (equal "first"
                         (emacs-redisplay--ml-eval-form
                          'emacs-redisplay-test--mode-line-eval-value buffer)))
          (with-current-buffer buffer
            (setq-local emacs-redisplay-test--mode-line-eval-value "second"))
          (should (equal "second"
                         (emacs-redisplay--ml-eval-form
                          'emacs-redisplay-test--mode-line-eval-value buffer)))
          (should (= 1 (hash-table-count emacs-redisplay--ml-eval-cache)))
          (should (byte-code-function-p
                   (gethash 'emacs-redisplay-test--mode-line-eval-value
                            emacs-redisplay--ml-eval-cache))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-dynamic-mode-line-snapshots-cache-by-inputs ()
  "A custom :eval runs once per stable input set and refreshes on edits."
  (let ((buffer (generate-new-buffer " *redisplay-mode-line-snapshot-cache*"))
        (emacs-redisplay--mode-line-window nil)
        (calls 0))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "abc")
            (goto-char (point-min))
            (setq-local mode-line-format '(" " (:eval "dynamic"))
                        header-line-format nil))
          (cl-letf (((symbol-function 'emacs-redisplay--ml-eval-form)
                     (lambda (_form _buffer)
                       (setq calls (1+ calls))
                       "counted")))
            (let* ((first (emacs-redisplay--snapshot-line-spans nil buffer 80))
                   (same (emacs-redisplay--snapshot-line-spans nil buffer 80 first)))
              (should (eq first same))
              (should (= 1 calls))
              (with-current-buffer buffer (goto-char 2))
              (let ((moved (emacs-redisplay--snapshot-line-spans nil buffer 80 same)))
                (should (= 2 calls))
                (with-current-buffer buffer (goto-char (point-max)) (insert "x"))
                (emacs-redisplay--snapshot-line-spans nil buffer 80 moved)
                (should (= 3 calls))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-window-dirty-invalidates-dynamic-line-cache ()
  "A window dirty request changes the dynamic line cache generation."
  (emacs-redisplay-test--with-fresh-world
    (emacs-redisplay-test--with-buffer b "body"
      (let* ((h (emacs-redisplay-init))
             (w (emacs-window-selected-window))
             (format '(" " (:eval "opaque")))
             (emacs-redisplay--mode-line-window w))
        (emacs-window-set-window-buffer w b)
        (let ((before (emacs-redisplay--mode-line-dynamic-cache-key
                       format b 80 'mode-line)))
          (emacs-redisplay-mark-window-dirty h w)
          (let ((after (emacs-redisplay--mode-line-dynamic-cache-key
                        format b 80 'mode-line)))
            (should-not (equal before after))))))))

(ert-deftest emacs-redisplay-test-face-and-font-caches-are-rebuild-local ()
  "Face resolution and pixel measurements reuse one rebuild's results."
  (let ((emacs-redisplay--face-resolution-cache (make-hash-table :test #'equal))
        (emacs-redisplay--face-resolution-key '(face-generation font-config))
        (emacs-redisplay--rebuild-pixel-font-cache (make-hash-table :test #'equal))
        (emacs-redisplay--pixel-font-cache (make-hash-table :test #'equal))
        (emacs-redisplay--pixel-font-cache-key nil)
        (emacs-redisplay--pixel-cell-width 12)
        (face-calls 0) (font-calls 0))
    (cl-letf (((symbol-function 'emacs-redisplay--face-resolve-spec-uncached)
               (lambda (_spec _depth _seen)
                 (setq face-calls (1+ face-calls))
                 '(:family "monospace")))
              ((symbol-function 'emacs-redisplay--pixel-default-face-signature)
               (lambda () nil))
              ((symbol-function 'emacs-redisplay--measure-pixel-font-1)
               (lambda (_char &optional _face _buffer)
                 (setq font-calls (1+ font-calls))
                 '(12 . "monospace"))))
      (should (equal '(:family "monospace")
                     (emacs-redisplay--face-resolve-spec 'r23-face 0 nil)))
      (should (equal '(:family "monospace")
                     (emacs-redisplay--face-resolve-spec 'r23-face 0 nil)))
      (should (= face-calls 1))
      (should (equal '(12 . "monospace")
                     (emacs-redisplay--measure-pixel-font ?x 'r23-face)))
      (should (equal '(12 . "monospace")
                     (emacs-redisplay--measure-pixel-font ?x 'r23-face)))
      (should (= font-calls 1)))))

(ert-deftest emacs-redisplay-test-style-overlays-use-line-token-cache ()
  "Face-only overlays can use the per-line token cache."
  (with-temp-buffer
    (insert "heading\nbody\n")
    (let ((face-overlay (make-overlay 1 8 (current-buffer))))
      (overlay-put face-overlay 'face 'bold)
      (should (emacs-redisplay--plain-source-p
               (current-buffer) (point-min) (point-max)
               (overlays-in (point-min) (point-max))))
      (overlay-put face-overlay 'before-string "decor")
      (should-not (emacs-redisplay--plain-source-p
                   (current-buffer) (point-min) (point-max)
                   (overlays-in (point-min) (point-max)))))))

(ert-deftest emacs-redisplay-test-hidden-eob-tail-adjusts-point-and-target-rows ()
  "A hidden EOB tail is accounted on both sides of the recenter equation."
  (with-temp-buffer
    (insert "visible\nhidden\nhidden\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 9 (point-max) 'invisible 'outline)
    (let* ((point (point-max))
           (tail (emacs-redisplay--hidden-eob-tail-rows (current-buffer) point)))
      (should (> tail 0))
      (should (= (+ 14 tail 1)
                 (emacs-redisplay--recenter-target-row-for-point
                  (current-buffer) point 28 14)))
      (should (= 14
                 (emacs-redisplay--recenter-target-row-for-point
                  (current-buffer) 2 28 14)))))
  (with-temp-buffer
    (insert "visible\n")
    (should (= 13
               (emacs-redisplay--recenter-target-row-for-point
                (current-buffer) (point-max) 28 14)))))

(ert-deftest emacs-redisplay-test-recenter-allows-wide-folded-source-range ()
  "Visibility-only overlays permit row recentering across a large hidden span."
  (let ((buffer (generate-new-buffer " *redisplay-wide-fold-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert (make-string 100 ?x))
          (let ((entries '(([] 1 2 0 nil) ([] 3 101 0 nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (_buffer _position _count) 1))
                      ((symbol-function 'emacs-redisplay--overlays-in)
                       (lambda (&rest _args) '(folded-overlay)))
                      ((symbol-function 'emacs-redisplay--visibility-only-overlays-p)
                       (lambda (&rest _args) t))
                      ((symbol-function 'emacs-redisplay--buffer-substring)
                       (lambda (_buffer start end)
                         (make-string (- end start) ?x)))
                      ((symbol-function 'emacs-redisplay--source-entries)
                       (lambda (&rest _args) entries)))
              (should (= 3 (emacs-redisplay--recenter-start-from-rows
                            nil buffer (point-max) 1 2 0))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-recenter-plain-eob-uses-gnu-middle-row ()
  "A plain EOB start places point on GNU's half-height floor."
  (let ((buffer (generate-new-buffer " *redisplay-plain-eob-row-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert (make-string 400 ?x))
          (let ((entries (cl-loop for i below 35
                                  collect (list [] (1+ (* i 10))
                                                (+ 2 (* i 10)) 0 nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (_buffer _position _count) 1))
                      ((symbol-function 'emacs-redisplay--overlays-in)
                       (lambda (&rest _args) nil))
                      ((symbol-function 'emacs-redisplay--position-at-line-start-p)
                       (lambda (&rest _args) t))
                      ((symbol-function 'emacs-redisplay--buffer-substring)
                       (lambda (_buffer start end)
                         (make-string (- end start) ?x)))
                      ((symbol-function 'emacs-redisplay--source-entries)
                       (lambda (&rest _args) entries)))
              (should (= 201
                         (emacs-redisplay--recenter-start-from-rows
                          nil buffer (point-max) 80 28 14))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-recenter-wrapped-eob-uses-physical-line-start ()
  "A wrapped EOB target anchors at its physical line beginning."
  (let ((buffer (generate-new-buffer " *redisplay-wrapped-eob-row-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert (make-string 400 ?x))
          (let ((entries (cl-loop for i below 35
                                  collect (list [] (1+ (* i 10))
                                                (+ 2 (* i 10)) 0 nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (_buffer _position _count) 1))
                      ((symbol-function 'emacs-redisplay--overlays-in)
                       (lambda (&rest _args) nil))
                      ((symbol-function 'emacs-redisplay--position-at-line-start-p)
                       (lambda (_buffer position) (= position 1)))
                      ((symbol-function 'emacs-redisplay--buffer-substring)
                       (lambda (_buffer start end)
                         (make-string (- end start) ?x)))
                      ((symbol-function 'emacs-redisplay--source-entries)
                       (lambda (&rest _args) entries)))
              (should (= 1
                         (emacs-redisplay--recenter-start-from-rows
                          nil buffer (point-max) 80 28 14))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-major-mode-change-leaves-fx-registration-alone ()
  "Keep load-time registration for the redisplay paths used on first paint."
  (dolist (function '(emacs-redisplay--buffer-substring
                      emacs-redisplay--overlays-in
                      emacs-redisplay--plain-source-p
                      emacs-redisplay--ml-install-newline-tracking
                      emacs-redisplay--ml-line
                      emacs-redisplay--ml-column
                      emacs-redisplay--ml-spans
                      emacs-redisplay--ml-spans-walk))
    (should (memq function emacs-redisplay--hot-path-functions)))
  (cl-letf (((symbol-function 'emacs-redisplay--precompile-hot-path-functions)
             (lambda () (error "Unexpected FX registration on mode entry"))))
    (with-temp-buffer (emacs-lisp-mode))))

(ert-deftest emacs-redisplay-test-mode-line-eob-newline-count-tracks-edits ()
  "Mode-line EOB line numbers use the edit-maintained newline total."
  (let ((buffer (generate-new-buffer " *redisplay-line-index-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "one\ntwo\n")
          (goto-char (point-max))
          (should (= 3 (emacs-redisplay--ml-line buffer)))
          (should (= 2 emacs-redisplay--ml-newline-total))
          (goto-char 8)
          (cl-letf (((symbol-function 'line-number-at-pos)
                     (lambda (&rest _args)
                       (error "line-number-at-pos should not be called"))))
            (should (= 2 (emacs-redisplay--ml-line buffer))))
          (goto-char (point-max))
          (insert "last\n")
          (should (= 4 (emacs-redisplay--ml-line buffer)))
          (goto-char 4)
          (delete-char 1)
          (goto-char (point-max))
          (should (= 3 (emacs-redisplay--ml-line buffer)))
          (should (= 2 emacs-redisplay--ml-newline-total)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-mode-line-sparse-index-handles-distant-points ()
  "Large-buffer `%l' queries count from the nearest cached line checkpoint."
  (let ((buffer (generate-new-buffer " *redisplay-sparse-line-index-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (dotimes (_ 1200) (insert "abcdefgh\n"))
          (goto-char 8500)
          (should (= (line-number-at-pos) (emacs-redisplay--ml-line buffer)))
          (should (vectorp emacs-redisplay--ml-line-index))
          (goto-char 2000)
          (should (= (line-number-at-pos) (emacs-redisplay--ml-line buffer)))
          (goto-char 2)
          (insert "\n")
          (goto-char 8000)
          (let ((expected (line-number-at-pos)))
            (cl-letf (((symbol-function 'line-number-at-pos)
                       (lambda (&rest _args)
                         (error "sparse line index should handle this query"))))
              (should (= expected (emacs-redisplay--ml-line buffer)))))
          (should (= emacs-redisplay--ml-line-index-char-tick
                     (buffer-chars-modified-tick buffer))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-sparse-line-index-survives-incremental-edits ()
  "Distant %l queries reuse the sparse index after ordinary and newline edits."
  (let ((buffer (generate-new-buffer " *redisplay-sparse-index-edit-test*"))
        (emacs-redisplay--mode-line-window nil))
    (unwind-protect
        (with-current-buffer buffer
          (dotimes (_ 1200) (insert "abcdefgh\n"))
          (goto-char 8500)
          (should (= (line-number-at-pos) (emacs-redisplay--ml-line buffer)))
          (let ((builds 0)
                (builder (symbol-function 'emacs-redisplay--ml-build-line-index)))
            (cl-letf (((symbol-function 'emacs-redisplay--ml-build-line-index)
                       (lambda (&rest args)
                         (setq builds (1+ builds))
                         (apply builder args))))
              (goto-char 2)
              (insert "x")
              (goto-char 8000)
              (should (= (line-number-at-pos)
                         (emacs-redisplay--ml-line buffer)))
              (should (= 0 builds))
              (goto-char 2)
              (insert "\n")
              (goto-char 9000)
              (should (= (line-number-at-pos)
                         (emacs-redisplay--ml-line buffer)))
              (should (= 0 builds))
              (goto-char 2)
              (delete-char 1)
              (goto-char 8000)
              (should (= (line-number-at-pos)
                         (emacs-redisplay--ml-line buffer)))
              (should (= 0 builds))
              (should (= emacs-redisplay--ml-line-index-char-tick
                         (buffer-chars-modified-tick buffer))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-mode-line-newline-hooks-install-on-demand ()
  "Major-mode entry leaves tracking to the first redisplay query."
  (let ((buffer (generate-new-buffer " *redisplay-line-index-hooks-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (emacs-lisp-mode)
          (should-not emacs-redisplay--ml-newline-tracking-installed)
          (should-not (memq #'emacs-redisplay--ml-newline-before-change
                            before-change-functions))
          (should-not (memq #'emacs-redisplay--ml-newline-after-change
                            after-change-functions))
          (should (= 1 (emacs-redisplay--ml-line buffer)))
          (should emacs-redisplay--ml-newline-tracking-installed)
          (should (memq #'emacs-redisplay--ml-newline-before-change
                        before-change-functions))
          (should (memq #'emacs-redisplay--ml-newline-after-change
                        after-change-functions)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-recenter-folded-eob-uses-gnu-point-row ()
  "A hidden folded EOB uses GNU's displayed point row when recentering."
  (let ((buffer (generate-new-buffer " *redisplay-folded-eob-row-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert (make-string 400 ?x))
          (let ((entries (cl-loop for i below 35
                                  collect (list [] (1+ (* i 10))
                                                (+ 2 (* i 10)) 0 nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (_buffer _position _count) 1))
                      ((symbol-function 'emacs-redisplay--overlays-in)
                       (lambda (&rest _args) '(folded-overlay)))
                      ((symbol-function 'emacs-redisplay--visibility-only-overlays-p)
                       (lambda (&rest _args) t))
                      ((symbol-function 'emacs-redisplay--hidden-eob-tail-rows)
                       (lambda (&rest _args) 2))
                      ((symbol-function 'emacs-redisplay--point-hidden-p)
                       (lambda (&rest _args) t))
                      ((symbol-function 'emacs-redisplay--position-at-line-start-p)
                       (lambda (&rest _args) t))
                      ((symbol-function 'emacs-redisplay--buffer-substring)
                       (lambda (_buffer start end)
                         (make-string (- end start) ?x)))
                      ((symbol-function 'emacs-redisplay--source-entries)
                       (lambda (&rest _args) entries)))
              (let* ((base-target (emacs-redisplay--recenter-target-row 34))
                     (target (emacs-redisplay--recenter-target-row-for-point
                              buffer (point-max) 34 base-target))
                     (expected (nth 1 (nth (- 36 target) entries))))
                (should (= expected
                           (emacs-redisplay--recenter-start-from-rows
                            nil buffer (point-max) 1 34 base-target)))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-bidi-paragraph-start-searches-backward-by-regexp ()
  "Find a preceding boundary by regex while preserving line-start semantics."
  (skip-unless (fboundp 'emacs-cc-xdisp-1--bidi-paragraph-start))
  (with-temp-buffer
    (insert "first\n\nsecond\n")
    (should (= 7 (emacs-cc-xdisp-1--bidi-paragraph-start
                  (1- (point-max)) "^[ \t]*$")))
    (should (= (point-min)
               (emacs-cc-xdisp-1--bidi-paragraph-start
                (point-max) "not-present")))
    (erase-buffer)
    (insert "prefix-match\nend\n")
    ;; The old helper tested only at BOL; an unanchored match within a line
    ;; must not become a paragraph boundary after switching to reverse search.
    (should (= (point-min)
               (emacs-cc-xdisp-1--bidi-paragraph-start
                (point-max) "match")))))

(defun emacs-redisplay-test--insert-rd2-shaped-days (days &optional folded)
  "Insert DAYS of the synthetic Org journal shape used by the redisplay gate."
  (let ((long (apply #'concat (make-list 12 "長い本文の行です、some ASCII words too; "))))
    (when folded (setq-local buffer-invisibility-spec '((outline . t))))
    (dotimes (day days)
      (insert (format "* 2026-%02d-%02d-Thu\n"
                      (1+ (/ day 28)) (1+ (% day 28))))
      (let ((fold-start (point)))
        (dotimes (heading 3)
          (insert (format "** 日本語の見出し%d <2026-01-%02d Thu>\n"
                          heading (1+ (% day 28))))
          (dotimes (body 4)
            (insert (if (= body 2)
                        long
                      "日本語の本文テキストです some body text line")
                    "\n")))
        (when folded
          (let ((overlay (make-overlay fold-start (point))))
            (overlay-put overlay 'invisible 'outline)))))))

(ert-deftest emacs-redisplay-test-recenter-rd2-unfolded-wrapped-eob-at-34-rows ()
  "Unfolded rd2-shaped lines wrap and count the empty EOB row at 34 rows."
  (with-temp-buffer
    (emacs-redisplay-test--insert-rd2-shaped-days 5)
    (goto-char (point-max))
    (let* ((window (emacs-window-selected-window))
           (height 34)
           (point (point-max))
           (scan-start (emacs-redisplay--move-by-visible-lines
                        (current-buffer) point (- height)))
           (overlays (emacs-redisplay--overlays-in
                      scan-start point (current-buffer)))
           (entries (emacs-redisplay--source-entries
                     window (emacs-redisplay--buffer-substring
                             (current-buffer) scan-start point)
                     scan-start point 80 (current-buffer) overlays))
           (base-target (emacs-redisplay--recenter-target-row height))
           (target-row (emacs-redisplay--recenter-target-row-for-point
                        (current-buffer) point height base-target))
           (row-index (- (length entries) target-row))
           (entry (nth row-index entries))
           (expected (with-current-buffer (current-buffer)
                       (save-excursion
                         (goto-char (nth 1 entry))
                         (line-beginning-position))))
           (actual (emacs-redisplay--recenter-start-from-rows
                    window (current-buffer) point 80 height base-target)))
      (should (> (length entries) height))
      (should (= (char-before point) ?\n))
      (should (= expected actual)))))

(ert-deftest emacs-redisplay-test-recenter-rd2-folded-eob-at-34-rows ()
  "Folded rd2-shaped bodies count visible rows at a 34-row midpoint."
  (with-temp-buffer
    (emacs-redisplay-test--insert-rd2-shaped-days 40 t)
    (goto-char (point-max))
    (let* ((window (emacs-window-selected-window))
           (point (point-max))
           (height 34)
           (scan-start (emacs-redisplay--move-by-visible-lines
                        (current-buffer) point (- height)))
           (overlays (emacs-redisplay--overlays-in
                      scan-start point (current-buffer)))
           (entries (emacs-redisplay--source-entries
                     window (emacs-redisplay--buffer-substring
                             (current-buffer) scan-start point)
                     scan-start point 80 (current-buffer) overlays))
           (tail (emacs-redisplay--hidden-eob-tail-rows
                  (current-buffer) point))
           (point-row (+ (1- (length entries)) tail))
           (target-row (emacs-redisplay--recenter-target-row-for-point
                        (current-buffer) point height
                        (emacs-redisplay--recenter-target-row height)))
           (index (- point-row target-row))
           (entry (nth index entries))
           (entry-start (nth 1 entry))
           (expected
            (if (emacs-redisplay--position-at-line-start-p
                 (current-buffer) entry-start)
                entry-start
              (if (null overlays)
                  (save-excursion
                    (goto-char entry-start)
                    (line-beginning-position))
                (nth 1 (nth (1+ index) entries)))))
           (start (emacs-redisplay--recenter-start-from-rows
                   window (current-buffer) point 80 height
                    (emacs-redisplay--recenter-target-row height))))
      (should (emacs-redisplay--point-hidden-p (current-buffer) point))
      (should (>= (length entries) height))
      (should (= expected start))
      (should (= start (save-excursion
                         (goto-char start)
                         (line-beginning-position)))))))

(ert-deftest emacs-redisplay-test-short-folded-buffer-keeps-top-start ()
  "A folded buffer with fewer rows than the viewport must not be recentered."
  (let ((buffer (generate-new-buffer " *redisplay-short-fold-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert (make-string 40 ?x))
          (let ((entries '(([] 1 41 0 nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (_buffer _position _count) 1))
                      ((symbol-function 'emacs-redisplay--overlays-in)
                       (lambda (&rest _args) nil))
                      ((symbol-function 'emacs-redisplay--buffer-substring)
                       (lambda (_buffer start end)
                         (make-string (- end start) ?x)))
                      ((symbol-function 'emacs-redisplay--source-entries)
                       (lambda (&rest _args) entries)))
              (should-not
               (emacs-redisplay--recenter-start-from-rows
                nil buffer (point-max) 10 2 0)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-cursor-only-fingerprint-compares-point-fields ()
  "Cursor-only fingerprint comparison ignores point and dynamic spans."
  (let ((old (make-vector 24 nil))
        (new (make-vector 24 nil)))
    (aset old 2 10)
    (aset new 2 12)
    (aset old 7 10)
    (aset new 7 12)
    (aset old 23 'old-line-spans)
    (aset new 23 'new-line-spans)
    (should
     (cl-letf (((symbol-function 'copy-sequence)
                (lambda (&rest _args) (error "unexpected fingerprint copy"))))
       (emacs-redisplay--fingerprints-equal-except-indices
        old new '(2 7 23))))
    (should-not (emacs-redisplay--fingerprints-equal-except-indices
                 old new '(2 7)))
    (should (emacs-redisplay--cursor-only-inputs-equal-p old new))
    (aset new 5 'different-layout-input)
    (should-not (emacs-redisplay--cursor-only-inputs-equal-p old new))))

(ert-deftest emacs-redisplay-test-screen-row-starts-know-the-writing-direction ()
  "Row starts are found without a paragraph search unless there is RTL text."
  (emacs-redisplay-test--with-fresh-world
    (let ((buffer (generate-new-buffer " *redisplay-row-starts-rtl*"))
          (window (emacs-window-selected-window))
          (build (symbol-function 'emacs-redisplay--source-entries-build))
          (seen nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer (insert "one\ntwo\n\u05d0\u05d1\n"))
            (emacs-window-set-window-buffer window buffer)
            (cl-letf (((symbol-function 'emacs-redisplay--source-entries-build)
                       (lambda (&rest args)
                         (push (and (emacs-redisplay--visible-rtl-strong-value) t)
                               seen)
                         (apply build args))))
              (should (equal (emacs-redisplay--screen-row-starts window 1 9)
                             '(1 5)))
              (should (equal (emacs-redisplay--screen-row-starts window 1 12)
                             '(1 5 9))))
            (should (equal seen '(t nil))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-folded-edits-do-not-grow-the-token-cache ()
  "Typing beside a fold keeps one token cache entry for each line at most."
  (emacs-redisplay-test--with-fresh-world
    (let ((buffer (generate-new-buffer " *redisplay-folded-token-cache*"))
          (handle (emacs-redisplay-init))
          (window (emacs-window-selected-window))
          (rebuilds 0)
          (outside (symbol-function 'emacs-redisplay--token-cache-outside-edit)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (dotimes (index 12) (insert (format "line %02d of the text\n" index))))
            (setf (emacs-window-total-cols window) 80
                  (emacs-window-total-lines window) 16)
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-start window 1)
            (emacs-window-set-window-point window 1)
            ;; An unfolded paint fills the cache; the fold comes later.
            (emacs-redisplay-redisplay-window handle window)
            (with-current-buffer buffer
              (goto-char (point-min))
              (forward-line 4)
              (end-of-line)
              (overlay-put (make-overlay (point) (+ (point) 20) nil t)
                           'invisible t))
            (emacs-redisplay-redisplay-window handle window)
            (emacs-window-set-window-parameter
             window 'emacs-redisplay-token-cache
             (list (list (list 1 "line 00 of the text\n" nil nil nil))))
            (cl-letf (((symbol-function 'emacs-redisplay--token-cache-outside-edit)
                       (lambda (&rest args)
                         (setq rebuilds (1+ rebuilds))
                         (apply outside args))))
              (dotimes (_ 8)
                ;; One character would take the path that redraws one row.
                (with-current-buffer buffer (insert "xy"))
                (emacs-window-set-window-point
                 window (with-current-buffer buffer (point)))
                (emacs-redisplay-redisplay-window handle window)))
            (should (> rebuilds 4))
            (should (<= (length (emacs-window-window-parameter
                                 window 'emacs-redisplay-token-cache))
                        13)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacs-redisplay-test-invisibility-boundary-stops-at-the-overlay-edge ()
  "The property search goes no further than the nearest overlay edge."
  (with-temp-buffer
    (insert (make-string 100 ?a))
    (overlay-put (make-overlay 20 30) 'invisible t)
    (let ((limits nil)
          (next (symbol-function 'next-single-property-change))
          (previous (symbol-function 'previous-single-property-change)))
      (cl-letf (((symbol-function 'next-single-property-change)
                 (lambda (position property &optional object limit)
                   (push limit limits)
                   (funcall next position property object limit)))
                ((symbol-function 'previous-single-property-change)
                 (lambda (position property &optional object limit)
                   (push limit limits)
                   (funcall previous position property object limit))))
        (should (= 20 (emacs-redisplay--invisibility-boundary
                       5 (current-buffer) nil (point-max))))
        (should (= 30 (emacs-redisplay--invisibility-boundary
                       60 (current-buffer) t (point-min)))))
      (should (equal limits '(30 20))))))

(ert-deftest emacs-redisplay-test-invisibility-boundary-binary-searches-overlay-edges ()
  "Precomputed invisible-overlay edges work in both directions."
  (with-temp-buffer
    (insert "0123456789")
    (let ((invisible (make-overlay 3 7 (current-buffer)))
          (face-only (make-overlay 4 6 (current-buffer))))
      (overlay-put invisible 'invisible 'r23-hidden)
      (overlay-put face-only 'face 'bold)
      (let ((boundaries
             (emacs-redisplay--overlay-invisibility-boundaries
              (overlays-in (point-min) (point-max)))))
        (should (equal (append boundaries nil) '(3 7)))
        (should (= 3 (emacs-redisplay--invisibility-boundary
                      1 (current-buffer) nil (point-max) boundaries)))
        (should (= 7 (emacs-redisplay--invisibility-boundary
                      3 (current-buffer) nil (point-max) boundaries)))
        (should (= 7 (emacs-redisplay--invisibility-boundary
                      9 (current-buffer) t (point-min) boundaries)))
        (should (= 3 (emacs-redisplay--invisibility-boundary
                      7 (current-buffer) t (point-min) boundaries)))))))

(ert-deftest emacs-redisplay-test-fontify-visible-runs-skip-folds ()
  "Eager font lock formats visible ranges and leaves folded text untouched."
  (let ((buffer (generate-new-buffer " *redisplay-visible-fontify-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "abcHIDEwxyz")
          (setq-local buffer-invisibility-spec '((folded . t)))
          (setq-local font-lock-mode t)
          (setq-local jit-lock-mode nil)
          (put-text-property 4 8 'invisible 'folded)
          (dotimes (index 3)
            (let ((overlay (make-overlay (+ 4 index) (+ 5 index) buffer)))
              (overlay-put overlay 'face 'bold)))
          (let ((calls nil) (boundary-calls 0)
                (original-boundary
                 (symbol-function 'emacs-redisplay--invisibility-boundary)))
            (cl-letf (((symbol-function 'emacs-redisplay--invisibility-boundary)
                       (lambda (&rest args)
                         (setq boundary-calls (1+ boundary-calls))
                         (apply original-boundary args)))
                      ((symbol-function 'font-lock-ensure)
                       (lambda (beg end &optional _buffer)
                         (push (cons beg end) calls)
                         (with-silent-modifications
                           (put-text-property beg end 'fontified t))))
                      ((symbol-function 'jit-lock-fontify-now)
                       (lambda (&rest _args)
                         (ert-fail "jit-lock-fontify-now used with JIT disabled"))))
              (emacs-redisplay--fontify-visible-runs buffer (point-min) (point-max))
              (should (equal (nreverse calls) '((1 . 4) (8 . 12))))
              (should (= boundary-calls 3))
              (should-not (text-property-any 4 8 'fontified t)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-fontify-visible-runs-run-fontification-functions ()
  "A buffer with `fontification-functions' is fontified where it is visible."
  (let ((buffer (generate-new-buffer " *redisplay-jit-fontify-test*")) calls)
    (unwind-protect
        (with-current-buffer buffer
          (insert "visible " (make-string 5000 ?f) " after")
          (setq-local buffer-invisibility-spec '((folded . t)))
          (setq-local font-lock-mode t)
          (setq-local jit-lock-mode t)
          (put-text-property 9 5009 'invisible 'folded)
          (set-buffer-modified-p nil)
          (setq-local fontification-functions
                      (list (lambda (start)
                              (push start calls)
                              (with-silent-modifications
                                (put-text-property
                                 start (next-single-property-change
                                        start 'invisible nil (point-max))
                                 'fontified t)))))
          (cl-letf (((symbol-function 'font-lock-ensure)
                     (lambda (&rest _args)
                       (ert-fail "font-lock-ensure forced on a JIT buffer"))))
            (emacs-redisplay--fontify-visible-runs buffer (point-min) (point-max))
            (should (equal '(1 5009) (reverse calls)))
            (should-not (text-property-any 1 9 'fontified nil))
            (should-not (text-property-any 9 5009 'fontified t))
            (should-not (text-property-any 5009 (point-max) 'fontified nil))
            (should-not (buffer-modified-p))
            ;; Nothing is left to do, so nothing is called.
            (emacs-redisplay--fontify-visible-runs buffer (point-min) (point-max))
            (should (= 2 (length calls)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-fontification-keeps-undo-and-modified-state ()
  "Fontifying for display leaves the undo list and the modified flag alone."
  (let ((buffer (generate-new-buffer "redisplay-jit-undo-test"))
        (noninteractive nil))
    (unwind-protect
        (with-current-buffer buffer
          (insert "(defun a (x)\n  \"Doc.\"\n  x) ; end\n")
          (emacs-lisp-mode)
          (font-lock-mode 1)
          (buffer-enable-undo)
          (setq buffer-undo-list nil)
          (goto-char (point-max))
          (insert ";; typed")
          (set-buffer-modified-p nil)
          (let ((undo (copy-tree buffer-undo-list)))
            (should undo)
            (emacs-redisplay--fontify-visible-runs buffer (point-min) (point-max))
            (should (get-text-property 2 'face))
            (should-not (text-property-any (point-min) (point-max) 'fontified nil))
            (should (equal undo buffer-undo-list))
            (should-not (buffer-modified-p))))
      (with-current-buffer buffer (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-test-line-property-spans-are-never-stale ()
  "Kept line properties equal a new read after any change."
  (with-temp-buffer
    (dotimes (i 12) (insert (format "line %d of the text\n" i)))
    (setq-local char-property-alias-alist '((face font-lock-face)))
    (put 'emacs-redisplay-test-category 'face 'bold)
    (random "line-property-spans")
    (let ((steps 0) (same 0))
      (dotimes (_ 400)
        (let* ((a (1+ (random (1- (point-max)))))
               (b (min (point-max) (+ a 1 (random 30))))
               (value (nth (random 4) '(bold italic nil (:weight bold)))))
          (pcase (random 8)
            (0 (put-text-property a b 'face value))
            (1 (put-text-property a b 'font-lock-face value))
            (2 (put-text-property a b 'invisible value))
            (3 (remove-text-properties a b '(face nil invisible nil)))
            (4 (with-silent-modifications (put-text-property a b 'face value)))
            (5 (goto-char a) (insert "x\n"))
            (6 (delete-region a (min (point-max) (+ a 2))))
            (7 (put-text-property a b 'category 'emacs-redisplay-test-category)
               (put 'emacs-redisplay-test-category 'face value))))
        (goto-char (point-min))
        (while (not (eobp))
          (let ((from (point)))
            (forward-line 1)
            (setq steps (1+ steps))
            (let ((new (emacs-redisplay--source-property-spans
                        (current-buffer) from (point))))
              (dotimes (_ 2)
                (when (equal new (emacs-redisplay--line-property-spans
                                  (current-buffer) from (point)))
                  (setq same (1+ same))))))
          ;; The kept answer about layout properties follows every change too.
          (let ((kept (emacs-redisplay--layout-properties-in-p
                       (current-buffer) (point-min) (point-max))))
            (setq emacs-redisplay--layout-properties-answer nil)
            (should (eq kept (emacs-redisplay--layout-properties-in-p
                              (current-buffer) (point-min) (point-max)))))))
      (should (= same (* 2 steps))))))

(ert-deftest emacs-redisplay-test-fontification-function-cannot-stop-redisplay ()
  "A function that fails, or marks nothing, is called once and left."
  (let ((buffer (generate-new-buffer " *redisplay-jit-error-test*")) (calls 0))
    (unwind-protect
        (with-current-buffer buffer
          (insert "some text")
          (goto-char 4)
          (setq-local fontification-functions
                      (list (lambda (_start) (setq calls (1+ calls))
                              (goto-char (point-max)) (error "Broken"))
                            (lambda (_start) (setq calls (1+ calls)))))
          (emacs-redisplay--fontify-visible-runs buffer (point-min) (point-max))
          (should (= 2 calls))
          (should (= (point) 4))
          (should (= 2 (length fontification-functions))))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-test-point-hidden-p-detects-folded-overlay-bounds ()
  "Cursor-only redisplay may suppress a cursor inside an invisible overlay."
  (let ((buffer (generate-new-buffer " *redisplay-hidden-point-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "abcdef")
          (setq-local buffer-invisibility-spec '((folded . t)))
          (let ((overlay (make-overlay 2 5 buffer)))
            (overlay-put overlay 'invisible 'folded)
            (should (emacs-redisplay--point-hidden-p buffer 2))
            (should (emacs-redisplay--point-hidden-p buffer 4))
            (should-not (emacs-redisplay--point-hidden-p buffer 5))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-recenter-target-row-is-window-text-middle ()
  "The plain recenter target is the zero-based middle text row."
  (should (= 11 (emacs-redisplay--recenter-target-row 23)))
  (should (= 16 (emacs-redisplay--recenter-target-row 34)))
  (should (= 19 (emacs-redisplay--recenter-target-row 39))))

(ert-deftest emacs-redisplay-test-invisible-overlay-priority-matches-gnu ()
  "The effective invisible value comes from GNU's highest-priority overlay."
  (let ((buffer (generate-new-buffer " *redisplay-invisible-priority-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "abc")
          (setq-local buffer-invisibility-spec '((low) (high . t)))
          (let ((low (make-overlay 1 3 buffer))
                (high (make-overlay 1 3 buffer)))
            (overlay-put low 'priority 1)
            (overlay-put low 'invisible 'low)
            (overlay-put high 'priority 100)
            (overlay-put high 'invisible 'high)
            (should (= (emacs-redisplay--invisible-at-p
                        2 buffer (list low high))
                       (emacs-redisplay--invisibility-value
                        (get-char-property 2 'invisible buffer)
                        buffer-invisibility-spec)))
            (should (= 2 (emacs-redisplay--invisible-at-p
                          2 buffer (list low high))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun emacs-redisplay-test--cursor-up-trace-results ()
  "Run one hidden-point cursor-up with tracing off and on."
  (let ((process-environment (copy-sequence process-environment))
        (emacs-redisplay--trace-pending nil)
        (buffer (generate-new-buffer " *redisplay-trace-cursor-up*"))
        (trace-root (getenv "TMPDIR"))
        trace-path)
    (unless trace-root
      (error "TMPDIR must point to the task scratch directory"))
    (setq trace-path (make-temp-file (expand-file-name "redisplay-trace-" trace-root)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "heading\nhidden body line\n")
            (setq-local mode-line-format " %b " header-line-format nil
                        buffer-invisibility-spec '(r36-hidden))
            (put-text-property (save-excursion (goto-char (point-min))
                                               (forward-line 1) (point))
                               (point-max) 'invisible 'r36-hidden))
          (let* ((handle (emacs-redisplay-init))
                 (window (emacs-window-selected-window))
                 results)
            (setf (emacs-window-total-cols window) 80
                  (emacs-window-total-lines window) 8)
            (emacs-window-set-window-buffer window buffer)
            (dolist (trace (list nil trace-path))
              (setenv "NELISP_REDISPLAY_TRACE" trace)
              (with-current-buffer buffer (goto-char (point-max)))
              (emacs-window-set-window-point window (with-current-buffer buffer (point)))
              (emacs-window-set-window-start window 1)
              (emacs-window-set-window-parameter window 'emacs-redisplay-window-end nil)
              (emacs-window-set-window-parameter window 'emacs-redisplay-source-cache nil)
              (emacs-redisplay--put-matrix handle window nil)
              (emacs-redisplay-redisplay-window handle window)
              (with-current-buffer buffer (forward-line -1))
              (emacs-window-set-window-point window (with-current-buffer buffer (point)))
              (let ((rebuilt nil)
                    (original (symbol-function 'emacs-redisplay--redisplay-window-rebuild)))
                (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                           (lambda (&rest args)
                             (setq rebuilt t)
                             (apply original args))))
                  (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                         (fingerprint
                          (copy-sequence
                           (emacs-redisplay-glyph-matrix-fingerprint matrix))))
                    (push (list (if rebuilt 'rebuild 'cursor) fingerprint) results)))))
            (nreverse results)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (and trace-path (file-exists-p trace-path)) (delete-file trace-path)))))

(ert-deftest emacs-redisplay-test-trace-does-not-change-cursor-up-branch-or-fingerprint ()
  "Trace on and off must take the same cursor-only path with the same snapshot."
  (emacs-redisplay-test--with-fresh-world
    (let* ((results (emacs-redisplay-test--cursor-up-trace-results))
           (off (car results))
           (on (cadr results)))
      (should (eq (car off) 'cursor))
      (should (eq (car on) 'cursor))
      (should (eq (car off) (car on)))
      (should (equal (cadr off) (cadr on))))))

(defvar emacs-redisplay-test--folded-branch-eval-count 0)

(ert-deftest emacs-redisplay-test-folded-cursor-up-is-cursor-only-and-bounded ()
  "Folded gate-style cursor-up reuses rows without trace or excess face work."
  (emacs-redisplay-test--with-fresh-world
    (let* ((buffer (generate-new-buffer " *redisplay-folded-cursor-up*"))
           (handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (branches nil)
           (emacs-redisplay-window-branch-hook
            (list (lambda (_window branch) (push branch branches))))
           (emacs-redisplay-test--folded-branch-eval-count 0)
           (rebuild-count 0)
           (uncached-count 0)
           (face-attribute-count 0)
           matrix)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (setq-local buffer-invisibility-spec '(r38-hidden)
                          line-move-ignore-invisible nil
                          truncate-lines t)
              (dotimes (index 300)
                (insert (format "* Gate item %04d\n" index))
                (let ((hidden-start (point)))
                  (insert (format "Body line %04d, equipment maintenance record."
                                  index))
                  (put-text-property hidden-start (point)
                                     'invisible 'r38-hidden)
                  (insert "\n")))
              (setq-local mode-line-format
                          '(" " (:eval
                                 (progn
                                   (cl-incf
                                    emacs-redisplay-test--folded-branch-eval-count)
                                   "stable"))
                            " "))
              (goto-char (point-max)))
            (setf (emacs-window-total-cols window) 80
                  (emacs-window-total-lines window) 8)
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-start window 1)
            (emacs-window-set-window-point
             window (with-current-buffer buffer (point)))
            (setq matrix (emacs-redisplay-redisplay-window handle window)
                  branches nil)
            (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (row-items (append rows nil))
                   (eval-count-before
                    emacs-redisplay-test--folded-branch-eval-count)
                   (original-rebuild
                    (symbol-function 'emacs-redisplay--redisplay-window-rebuild))
                   (original-uncached
                    (symbol-function 'emacs-redisplay--face-resolve-spec-uncached))
                   (original-face-attribute
                    (and (fboundp 'face-attribute)
                         (symbol-function 'face-attribute))))
              (with-current-buffer buffer (previous-line 1))
              (should (emacs-redisplay--point-hidden-p
                       buffer (with-current-buffer buffer (point))))
              (emacs-window-set-window-point
               window (with-current-buffer buffer (point)))
              (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                         (lambda (&rest args)
                           (setq rebuild-count (1+ rebuild-count))
                           (apply original-rebuild args)))
                        ((symbol-function 'emacs-redisplay--face-resolve-spec-uncached)
                         (lambda (&rest args)
                           (setq uncached-count (1+ uncached-count))
                           (apply original-uncached args)))
                        ((symbol-function 'face-attribute)
                         (lambda (&rest args)
                           (setq face-attribute-count (1+ face-attribute-count))
                           (apply original-face-attribute args))))
                (should (eq matrix
                            (emacs-redisplay-redisplay-window handle window))))
              (should (equal branches '(cursor)))
              (should (= rebuild-count 0))
              (should (eq rows (emacs-redisplay-glyph-matrix-rows matrix)))
              (dotimes (index (length row-items))
                (should (eq (nth index row-items)
                            (aref (emacs-redisplay-glyph-matrix-rows matrix)
                                  index))))
              (should (< uncached-count 16))
              (should (< face-attribute-count 16))
              ;; A line-changing cursor move evaluates the dynamic line once.
              (should (= 1 (- emacs-redisplay-test--folded-branch-eval-count
                              eval-count-before)))
              ))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(defmacro emacs-redisplay-test--with-fold-and-paint (bindings &rest body)
  "Run BODY in a buffer with a folding overlay FOLD over 3..6 and BINDINGS.
Each binding is (NAME START END FACE) for a face-only overlay."
  (declare (indent 1))
  `(let ((buffer (generate-new-buffer " *redisplay-paint-split-test*")))
     (unwind-protect
         (with-current-buffer buffer
           (insert "abcdefghijkl")
           (setq-local buffer-invisibility-spec '((folded . t)))
           (let ((fold (make-overlay 3 6 buffer))
                 ,@(mapcar (lambda (b)
                             `(,(car b) (let ((o (make-overlay ,(nth 1 b) ,(nth 2 b) buffer)))
                                          (overlay-put o 'face ,(nth 3 b))
                                          o)))
                           bindings))
             (overlay-put fold 'invisible 'folded)
             (overlay-put fold 'isearch-open-invisible #'ignore)
             ,@body))
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacs-redisplay-test-split-keeps-paint-overlay-beside-fold ()
  "A face-only overlay outside folded text paints after layout."
  (emacs-redisplay-test--with-fold-and-paint ((_paren 9 10 '(:background "red")))
    (let ((split (emacs-redisplay--split-xcb-overlays 1 13 buffer)))
      (should (equal (car split) (list fold)))
      (should (equal (mapcar (lambda (span) (list (car span) (cadr span))) (cdr split))
                     '((9 10))))
      (should (emacs-redisplay--layout-overlays-hide-only-p
               (list (list 3 6 (overlay-properties fold))))))))

(ert-deftest emacs-redisplay-test-split-keeps-layout-when-paint-touches-fold ()
  "A face-only overlay over hidden text keeps every overlay in layout."
  (emacs-redisplay-test--with-fold-and-paint ((inside 5 8 '(:background "red")))
    (let ((split (emacs-redisplay--split-xcb-overlays 1 13 buffer)))
      (should (= (length (car split)) 2))
      (should (memq inside (car split)))
      (should-not (cdr split)))))

(ert-deftest emacs-redisplay-test-split-keeps-layout-for-face-on-hiding-overlay ()
  "An invisible overlay that also sets a face is not hide-only."
  (emacs-redisplay-test--with-fold-and-paint ((_paren 9 10 '(:background "red")))
    (overlay-put fold 'face '(:foreground "blue"))
    (let ((split (emacs-redisplay--split-xcb-overlays 1 13 buffer)))
      (should (= (length (car split)) 2))
      (should-not (cdr split))
      (should-not (emacs-redisplay--layout-overlays-hide-only-p
                   (list (list 3 6 (overlay-properties fold))))))))

(ert-deftest emacs-redisplay-test-active-overlays-omit-paint-overlays ()
  "Layout faces with a paint layer use only the layout overlay list."
  (emacs-redisplay-test--with-fold-and-paint ((paren 9 10 '(:background "red")))
    (let ((emacs-redisplay--xcb-paint-overlay-layer t))
      (should-not (emacs-redisplay--active-overlays-at 9 buffer (list fold))))
    (let ((emacs-redisplay--xcb-paint-overlay-layer nil))
      (should (equal (emacs-redisplay--active-overlays-at 9 buffer (list fold))
                     (list paren))))))

(provide 'emacs-redisplay-test)

;;; emacs-redisplay-test.el ends here
